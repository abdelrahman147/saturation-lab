PRED_FLOOR_MS <- 1

scenario_frame <- function(packet_rate, bandwidth, connections, cpu) {
  data.frame(Packet_Rate = packet_rate, Bandwidth = bandwidth,
             Active_Connections = connections, CPU_Usage = cpu)
}

range_check <- function(lab, x) {
  r <- lab$mahal$ranges
  vals <- unlist(x[1, PREDICTORS])
  outside <- PREDICTORS[vals < r[1, PREDICTORS] | vals > r[2, PREDICTORS]]
  d2 <- unname(stats::mahalanobis(vals, lab$mahal$center, lab$mahal$cov))
  list(outside = outside, d2 = d2, threshold = lab$mahal$threshold,
       unusual = d2 > lab$mahal$threshold,
       extrapolating = length(outside) > 0 || d2 > lab$mahal$threshold)
}

server_busy_pct <- function(cpu) 100 * min(1, max(0, (cpu - IDLE_CPU) / 100))

scenario_verdict <- function(cpu, pred, upr, sla) {
  if (cpu >= SATURATION_CPU) "saturated"
  else if (pred > sla) "breach"
  else if (upr > sla) "risk"
  else "ok"
}

VERDICT_MEANING <- c(
  ok = "Within SLA: even the 95% conformal upper bound is below the target.",
  risk = "At risk: the prediction is below the target, but the 95% conformal upper bound is above it.",
  breach = "SLA breached: the predicted mean response time is above the target.",
  saturated = "Saturated: CPU is pinned at 100%, so the server has no spare capacity; requests queue up and are dropped once the queue is full. No steady-state model is valid here."
)

assess_scenario <- function(lab, x, sla, model_id = lab$champion) {
  spec <- MONITOR_SPECS[[model_id]]
  study <- lab$studies[[model_id]]
  raw <- spec$predict(study$fit, x)
  iv <- three_intervals(spec, study, x)
  clip <- function(v) pmax(v, PRED_FLOOR_MS)
  pred <- clip(raw)
  ints <- lapply(iv, function(z) data.frame(lwr = clip(z$lwr), upr = clip(z$upr)))
  cov <- study$coverage[study$coverage$band == "All test runs", ]
  rc <- range_check(lab, x)
  list(model_id = model_id, model_label = spec$label, prediction = pred, raw_prediction = raw,
       below_floor = raw < PRED_FLOOR_MS, intervals = ints,
       coverage = stats::setNames(cov$coverage, cov$method),
       verdict = scenario_verdict(x$CPU_Usage, pred, ints$Conformal$upr, sla),
       sla = sla, busy_pct = server_busy_pct(x$CPU_Usage),
       saturated = x$CPU_Usage >= SATURATION_CPU, range = rc)
}

scenario_shapley <- function(lab, x, model_id = lab$champion) {
  spec <- MONITOR_SPECS[[model_id]]
  fit <- lab$studies[[model_id]]$fit
  shapley_exact(function(nd) spec$predict(fit, nd), x, lab$shap_bg)
}

scenario_headroom <- function(lab, x, sla, scales = seq(0.3, 1.6, by = 0.02)) {
  sla_headroom(FORECAST_SPECS[[lab$forecast_model]], lab$forecast_study, x, sla, scales)
}

scenario_at_scale <- function(lab, x, s) {
  if (s >= saturation_scale(x)) return(NULL)
  spec <- FORECAST_SPECS[[lab$forecast_model]]
  st <- lab$forecast_study
  nd <- scale_traffic(x, s)
  ci <- conformal_interval(spec, st$fit, st$conformal_q, nd)
  nd$Active_Connections <- x$Active_Connections
  list(scale = s, response = spec$predict(st$fit, nd), lower = ci$lwr, upper = ci$upr, nd = nd)
}

replay_times <- function(lab, attack_type, sla) {
  tr <- lab$live[lab$live$Attack_Type == attack_type, ]
  tr <- tr[order(tr$Time), ]
  model_warn <- tr$saturated | (is.finite(tr$conf_upr) & tr$conf_upr > sla)
  list(trace = tr,
       breach_time = tr$Time[which(tr$Response_Time > sla)[1]],
       model_warning_time = tr$Time[which(model_warn)[1]],
       first_saturated_time = tr$Time[which(tr$saturated)[1]])
}

headroom_text <- function(h) {
  hp <- h$headroom_upper_pct
  pct <- function(x) sprintf("%.0f%%", abs(x))
  if (isTRUE(h$unreachable)) {
    cut <- 100 * (1 - h$min_scale)
    list(value = sprintf("Cut > %s", pct(cut)), sub = "even that cut keeps the 95% upper bound above the SLA",
         sentence = sprintf("Even cutting traffic by %s leaves the 95%% upper bound above the SLA.", pct(cut)))
  } else if (h$limit == "saturated_now") {
    list(value = sprintf("Cut \u2265 %s", pct(hp)), sub = "CPU reads 100% (a capped reading), so the true cut may be larger",
         sentence = sprintf(paste("The server is saturated now. CPU readings stop at 100%%, so how far traffic exceeds capacity",
                                  "is unknown: cut it by at least %s to leave saturation and bring the 95%% upper bound under",
                                  "the SLA, and possibly by much more."), pct(hp)))
  } else if (h$limit == "sla" && hp >= 0) {
    list(value = sprintf("+%s traffic", pct(hp)), sub = "before the 95% upper bound reaches the SLA",
         sentence = sprintf("Traffic can grow by about %s before the 95%% upper bound reaches the SLA.", pct(hp)))
  } else if (h$limit == "sla") {
    list(value = sprintf("Cut %s", pct(hp)), sub = "rate limit needed to bring the 95% upper bound under the SLA",
         sentence = sprintf("Traffic must be cut by about %s to bring the 95%% upper bound under the SLA.", pct(hp)))
  } else if (h$limit == "saturation") {
    list(value = sprintf("+%s traffic", pct(h$saturation_headroom_pct)), sub = "until CPU saturates; the SLA holds until then",
         sentence = sprintf(paste("The SLA is not the binding limit: CPU saturates first, at about %s more traffic.",
                                  "Up to that point the 95%% upper bound stays below the SLA."), pct(h$saturation_headroom_pct)))
  } else {
    list(value = sprintf("> +%s traffic", pct(100 * (h$max_scale - 1))), sub = "the SLA holds across the whole range checked",
         sentence = sprintf("The 95%% upper bound stays below the SLA up to %.1f times current traffic, the largest scale checked.", h$max_scale))
  }
}

UPLOAD_MAX_ROWS <- 5000

read_indicator_csv <- function(path) {
  bytes <- tryCatch(readBin(path, "raw", n = file.size(path)), error = function(e) raw())
  if (!length(bytes)) stop("The file is empty or could not be read.")
  enc <- if (length(bytes) >= 2 && identical(bytes[1:2], as.raw(c(0xff, 0xfe)))) "UTF-16LE"
         else if (length(bytes) >= 2 && identical(bytes[1:2], as.raw(c(0xfe, 0xff)))) "UTF-16BE"
         else if (any(bytes == as.raw(0))) stop("this does not look like a text file. In Excel, use Save As > \"CSV UTF-8\".")
         else if (validUTF8(rawToChar(bytes))) "UTF-8-BOM" else "latin1"
  con <- file(path, encoding = enc)
  first <- tryCatch(readLines(con, n = 1, warn = FALSE), error = function(e) character(), finally = close(con))
  if (!length(first)) stop("The file is empty or could not be read.")
  counts <- c(comma = lengths(regmatches(first, gregexpr(",", first, fixed = TRUE))),
              semicolon = lengths(regmatches(first, gregexpr(";", first, fixed = TRUE))),
              tab = lengths(regmatches(first, gregexpr("\t", first, fixed = TRUE))))
  d <- switch(names(which.max(counts)),
              comma = utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE, fileEncoding = enc),
              semicolon = utils::read.csv2(path, check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE, fileEncoding = enc),
              tab = utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE, fileEncoding = enc))
  key <- function(x) gsub("[^a-z]", "", tolower(x))
  hit <- match(key(PREDICTORS), key(names(d)))
  names(d)[hit[!is.na(hit)]] <- PREDICTORS[!is.na(hit)]
  d
}

score_upload <- function(path, lab, sla, model_id = lab$champion) {
  d <- tryCatch(read_indicator_csv(path), error = function(e) e)
  if (inherits(d, "error")) return(list(error = paste("The file could not be read as a CSV:", conditionMessage(d))))
  missing <- setdiff(PREDICTORS, names(d))
  if (length(missing)) {
    return(list(error = sprintf("Missing column%s: %s. Expected Packet_Rate, Bandwidth, Active_Connections and CPU_Usage.",
                                if (length(missing) > 1) "s" else "", paste(missing, collapse = ", "))))
  }
  msgs <- character()
  n_read <- nrow(d)
  for (v in PREDICTORS) {
    x <- d[[v]]
    if (!is.numeric(x)) x <- suppressWarnings(as.numeric(gsub("[[:space:]]", "", as.character(x))))
    d[[v]] <- x
  }
  bad <- !stats::complete.cases(d[PREDICTORS]) |
    !Reduce(`&`, lapply(d[PREDICTORS], is.finite)) |
    Reduce(`|`, lapply(d[PREDICTORS], function(x) !is.na(x) & x < 0)) |
    (!is.na(d$CPU_Usage) & d$CPU_Usage > 100)
  bad[is.na(bad)] <- TRUE
  if (any(bad)) {
    msgs <- c(msgs, sprintf("%d row%s skipped: missing, non-numeric, infinite or impossible values (negative, or CPU above 100%%).",
                            sum(bad), if (sum(bad) == 1) "" else "s"))
  }
  d <- d[!bad, , drop = FALSE]
  if (!nrow(d)) return(list(error = "No rows with valid numbers in all four columns.", messages = msgs))
  if (nrow(d) > UPLOAD_MAX_ROWS) {
    msgs <- c(msgs, sprintf("The file has %s valid rows; only the first %s were scored.",
                            format(nrow(d), big.mark = ","), format(UPLOAD_MAX_ROWS, big.mark = ",")))
    d <- d[seq_len(UPLOAD_MAX_ROWS), , drop = FALSE]
  }
  nd <- d[PREDICTORS]
  rownames(nd) <- NULL
  spec <- MONITOR_SPECS[[model_id]]
  study <- lab$studies[[model_id]]
  raw <- spec$predict(study$fit, nd)
  ci <- conformal_interval(spec, study$fit, study$conformal_q, nd)
  pred <- pmax(raw, PRED_FLOOR_MS)
  upr <- pmax(ci$upr, PRED_FLOOR_MS)
  r <- lab$mahal$ranges
  outside <- Reduce(`|`, lapply(PREDICTORS, function(v) nd[[v]] < r[1, v] | nd[[v]] > r[2, v]))
  d2 <- stats::mahalanobis(nd, lab$mahal$center, lab$mahal$cov)
  verdict <- ifelse(nd$CPU_Usage >= SATURATION_CPU, "Saturated",
             ifelse(outside, "Outside the data",
             ifelse(pred > sla, "SLA breached", ifelse(upr > sla, "At risk", "Within SLA"))))
  out <- cbind(nd, Predicted_ms = round(pred, 2), Lower_95 = round(pmax(ci$lwr, PRED_FLOOR_MS), 2), Upper_95 = round(upr, 2))
  out$Verdict <- verdict
  out$Extrapolation <- ifelse(outside, "Outside training range", ifelse(d2 > lab$mahal$threshold, "Unusual combination", ""))
  if (any(outside)) {
    msgs <- c(msgs, sprintf(paste("%d %s outside the range of the training runs: %s no SLA verdict, because the",
                                  "model would be extrapolating."), sum(outside), if (sum(outside) == 1) "row lies" else "rows lie",
                            if (sum(outside) == 1) "it gets" else "they get"))
  }
  list(data = out, messages = msgs, n_read = n_read, model_label = spec$label)
}
