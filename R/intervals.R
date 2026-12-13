to_resid_scale <- function(spec, y) if (spec$scale == "log") log(y) else y
from_resid_scale <- function(spec, x) if (spec$scale == "log") exp(x) else x

refit <- function(spec, fit, d) {
  if (!is.null(fit$degree)) spec$fit(d, degree = fit$degree) else spec$fit(d)
}

bootstrap_coefs <- function(spec, fit, d, B = 500, seed = 11) {
  if (!is.null(spec$simulate_coefs)) return(spec$simulate_coefs(fit, B, seed))
  with_seed(seed, {
    out <- vector("list", B)
    for (b in seq_len(B)) {
      db <- d[sample.int(nrow(d), replace = TRUE), ]
      fb <- tryCatch(refit(spec, fit, db), error = function(e) NULL)
      if (!is.null(fb)) {
        cf <- spec$coefs(fb)
        if (all(is.finite(cf))) out[[b]] <- cf
      }
    }
    do.call(rbind, out[!vapply(out, is.null, logical(1))])
  })
}

bootstrap_interval <- function(spec, fit, boot_coefs, nd, level = 0.95, seed = 3) {
  res <- spec$residuals(fit)
  p <- if (!is.null(spec$n_params)) spec$n_params(fit) else length(spec$coefs(fit))
  res <- res * sqrt(length(res) / (length(res) - p))
  centers <- if (!is.null(spec$design)) {
    spec$design(fit, nd) %*% t(boot_coefs)
  } else {
    matrix(vapply(seq_len(nrow(boot_coefs)),
                  function(b) spec$center_coef(fit, boot_coefs[b, ], nd),
                  numeric(nrow(nd))), nrow = nrow(nd))
  }
  a <- (1 - level) / 2
  with_seed(seed, t(apply(centers, 1, function(cb) {
    sims <- cb + sample(res, length(cb), replace = TRUE)
    from_resid_scale(spec, stats::quantile(sims, c(a, 1 - a), names = FALSE))
  }))) |>
    as.data.frame() |>
    stats::setNames(c("lwr", "upr"))
}

conformal_quantile <- function(spec, fit, cal, level = 0.95) {
  s <- abs(to_resid_scale(spec, cal$Response_Time) - spec$center(fit, cal))
  n <- length(s)
  k <- ceiling((n + 1) * level)
  if (k > n) Inf else sort(s)[k]
}

conformal_interval <- function(spec, fit, q, nd) {
  c0 <- spec$center(fit, nd)
  data.frame(lwr = from_resid_scale(spec, c0 - q), upr = from_resid_scale(spec, c0 + q))
}

LOAD_BANDS <- c("Low load (CPU < 50%)", "Medium load (50-80%)", "High load (CPU > 80%)")
load_band <- function(cpu) {
  cut(cpu, c(-Inf, 50, 80, Inf), labels = LOAD_BANDS)
}

interval_study <- function(spec, train, cal, test, level = 0.95, B = 500) {
  fit <- spec$fit(train)
  bc <- bootstrap_coefs(spec, fit, train, B = B)
  q <- conformal_quantile(spec, fit, cal, level)
  y <- test$Response_Time
  ints <- list(
    Classical = spec$classical(fit, test, level),
    Bootstrap = bootstrap_interval(spec, fit, bc, test, level),
    Conformal = conformal_interval(spec, fit, q, test)
  )
  band <- load_band(test$CPU_Usage)
  coverage <- do.call(rbind, lapply(names(ints), function(m) {
    iv <- ints[[m]]
    hit <- y >= iv$lwr & y <= iv$upr
    width <- iv$upr - pmax(iv$lwr, 0)
    overall <- data.frame(method = m, band = "All test runs", n = length(y),
                          coverage = mean(hit), median_width = stats::median(width))
    by_band <- do.call(rbind, lapply(levels(band), function(b) {
      i <- band == b
      data.frame(method = m, band = b, n = sum(i),
                 coverage = if (any(i)) mean(hit[i]) else NA_real_,
                 median_width = if (any(i)) stats::median(width[i]) else NA_real_)
    }))
    rbind(overall, by_band)
  }))
  points <- data.frame(CPU_Usage = test$CPU_Usage, Response_Time = y,
                       prediction = spec$predict(fit, test))
  for (m in names(ints)) {
    points[[paste0(m, "_lwr")]] <- ints[[m]]$lwr
    points[[paste0(m, "_upr")]] <- ints[[m]]$upr
  }
  list(model_id = spec$id, fit = fit, boot_coefs = bc, conformal_q = q,
       level = level, coverage = coverage, points = points)
}

three_intervals <- function(spec, study, nd) {
  fit <- study$fit
  list(
    Classical = spec$classical(fit, nd, study$level),
    Bootstrap = bootstrap_interval(spec, fit, study$boot_coefs, nd, study$level),
    Conformal = conformal_interval(spec, fit, study$conformal_q, nd)
  )
}

stratified_split <- function(d, seed) {
  band <- load_band(d$CPU_Usage)
  with_seed(seed, {
    split_id <- character(nrow(d))
    for (b in levels(band)) {
      i <- which(band == b)
      i <- i[sample.int(length(i))]
      n <- length(i)
      split_id[i] <- rep(c("train", "cal", "test"),
                         times = c(round(0.6 * n), round(0.2 * n), n - round(0.6 * n) - round(0.2 * n)))
    }
    split_id
  })
}

coverage_over_splits <- function(d, model_ids, seeds, B = 200) {
  rows <- lapply(seeds, function(sd) {
    split_id <- stratified_split(d, sd)
    tr <- d[split_id == "train", ]
    ca <- d[split_id == "cal", ]
    te <- d[split_id == "test", ]
    do.call(rbind, lapply(model_ids, function(id) {
      st <- interval_study(MONITOR_SPECS[[id]], tr, ca, te, B = B)
      cbind(model = id, seed = sd, st$coverage)
    }))
  })
  do.call(rbind, rows)
}

summarise_coverage_splits <- function(cov) {
  keys <- unique(cov[c("model", "method", "band")])
  out <- do.call(rbind, lapply(seq_len(nrow(keys)), function(i) {
    k <- keys[i, ]
    x <- cov[cov$model == k$model & cov$method == k$method & cov$band == k$band, ]
    data.frame(k, splits = nrow(x), mean_coverage = mean(x$coverage, na.rm = TRUE),
               p10_coverage = unname(stats::quantile(x$coverage, 0.1, na.rm = TRUE)),
               worst_coverage = min(x$coverage, na.rm = TRUE),
               mean_n = mean(x$n), median_width = stats::median(x$median_width, na.rm = TRUE),
               row.names = NULL)
  }))
  out
}
