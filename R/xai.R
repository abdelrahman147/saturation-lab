shapley_exact <- function(predict_fn, x, bg, vars = PREDICTORS) {
  p <- length(vars)
  masks <- as.matrix(expand.grid(rep(list(0:1), p)))
  nb <- nrow(bg)
  big <- bg[rep(seq_len(nb), nrow(masks)), vars, drop = FALSE]
  for (j in seq_len(p)) {
    on <- rep(masks[, j] == 1, each = nb)
    big[[vars[j]]][on] <- x[[vars[j]]][1]
  }
  pr <- predict_fn(big)
  value <- as.numeric(tapply(pr, rep(seq_len(nrow(masks)), each = nb), mean))
  key <- apply(masks, 1, paste, collapse = "")
  names(value) <- key
  phi <- vapply(seq_len(p), function(j) {
    total <- 0
    for (m in which(masks[, j] == 0)) {
      s <- sum(masks[m, ])
      w <- factorial(s) * factorial(p - s - 1) / factorial(p)
      with_j <- masks[m, ]
      with_j[j] <- 1
      total <- total + w * (value[[paste(with_j, collapse = "")]] - value[[key[m]]])
    }
    total
  }, numeric(1))
  list(baseline = value[[paste(rep(0, p), collapse = "")]],
       contributions = stats::setNames(phi, vars),
       prediction = value[[paste(rep(1, p), collapse = "")]])
}

scale_traffic <- function(x, s) {
  data.frame(Packet_Rate = x$Packet_Rate[1] * s, Bandwidth = x$Bandwidth[1] * s,
             CPU_Usage = IDLE_CPU + (x$CPU_Usage[1] - IDLE_CPU) * s)
}

saturation_scale <- function(x) {
  busy <- x$CPU_Usage[1] - IDLE_CPU
  if (busy <= 0) Inf else (SATURATION_CPU - IDLE_CPU) / busy
}

load_scaling_curve <- function(spec, study, x, scales = seq(0.3, 1.6, by = 0.02)) {
  scales <- sort(unique(round(c(scales, 1), 10)))
  scales <- scales[scales < saturation_scale(x)]
  nd <- scale_traffic(x, scales)
  ci <- conformal_interval(spec, study$fit, study$conformal_q, nd)
  data.frame(scale = scales, response = spec$predict(study$fit, nd), lower = ci$lwr, upper = ci$upr,
             Packet_Rate = nd$Packet_Rate, Bandwidth = nd$Bandwidth, CPU_Usage = nd$CPU_Usage)
}

scale_at_sla <- function(curve, sla, column = "upper") {
  y <- curve[[column]]
  above <- which(y >= sla)
  if (!length(above)) return(NA_real_)
  i <- above[1]
  if (i == 1) return(NA_real_)
  s0 <- curve$scale[i - 1]; s1 <- curve$scale[i]
  y0 <- y[i - 1]; y1 <- y[i]
  s0 + (sla - y0) * (s1 - s0) / (y1 - y0)
}

sla_headroom <- function(spec, study, x, sla, scales = seq(0.3, 1.6, by = 0.02)) {
  curve <- load_scaling_curve(spec, study, x, scales)
  s_upper <- scale_at_sla(curve, sla, "upper")
  s_point <- scale_at_sla(curve, sla, "response")
  sat <- saturation_scale(x)
  max_scale <- max(curve$scale)
  now <- curve[curve$scale == 1, ]
  limit <- if (sat <= 1) "saturated_now" else if (!is.na(s_upper)) "sla" else if (sat <= max(scales)) "saturation" else "none"
  need <- if (limit == "saturated_now") min(c(sat, s_upper), na.rm = TRUE) else s_upper
  list(curve = curve, sla = sla, min_scale = min(curve$scale), model_label = spec$label,
       now_response = if (nrow(now)) now$response else NA_real_, now_upper = if (nrow(now)) now$upper else NA_real_,
       unreachable = curve$upper[1] >= sla,
       scale_upper = need, scale_point = s_point,
       headroom_upper_pct = if (is.na(need)) NA_real_ else 100 * (need - 1),
       headroom_point_pct = if (is.na(s_point)) NA_real_ else 100 * (s_point - 1),
       saturation_scale = sat, saturation_headroom_pct = if (is.finite(sat)) 100 * (sat - 1) else NA_real_,
       limit = limit, beyond_curve = is.na(s_upper), max_scale = max_scale)
}
