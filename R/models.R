PREDICTORS <- c("Packet_Rate", "Bandwidth", "Active_Connections", "CPU_Usage")
FORECAST_PREDICTORS <- c("Packet_Rate", "Bandwidth", "CPU_Usage")

PRETTY <- c(Packet_Rate = "Packet rate", Bandwidth = "Bandwidth",
            Active_Connections = "Active connections", CPU_Usage = "CPU usage",
            Request_Rate = "Request rate")

IDLE_CPU <- 3

SATURATION_CPU <- 99.5

stable_runs <- function(d, max_failure = 1) {
  d[!is.na(d$Response_Time) & d$Legit_Failure_Pct < max_failure, ]
}

with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  })
  set.seed(seed)
  expr
}

smearing <- function(log_resid) mean(exp(log_resid))

contrib <- function(component, value, kind) {
  data.frame(component = component, value = value, kind = kind)
}

typical_point <- function(d, preds) as.data.frame(lapply(d[preds], mean))

lin_formula <- function(preds, lhs = "Response_Time") {
  stats::as.formula(paste(lhs, "~", paste(preds, collapse = " + ")))
}

design_matrix <- function(fit, nd) {
  stats::model.matrix(stats::delete.response(stats::terms(fit$model)), nd)
}

design_center <- function(fit, b, nd) drop(design_matrix(fit, nd) %*% b)

make_mlr <- function(preds, id = "mlr", label = "Multiple linear regression", rung = 1) {
  list(
    id = id, label = label, rung = rung, scale = "additive", preds = preds,
    note = "Baseline required by the brief.",
    fit = function(d) {
      list(model = stats::lm(lin_formula(preds), data = d), typical = typical_point(d, preds))
    },
    predict = function(fit, nd) unname(stats::predict(fit$model, nd)),
    center = function(fit, nd) unname(stats::predict(fit$model, nd)),
    residuals = function(fit) unname(stats::residuals(fit$model)),
    coefs = function(fit) stats::coef(fit$model),
    center_coef = design_center,
    design = design_matrix,
    classical = function(fit, nd, level = 0.95) {
      p <- stats::predict(fit$model, nd, interval = "prediction", level = level)
      data.frame(lwr = p[, "lwr"], upr = p[, "upr"])
    },
    explain = function(fit, nd) {
      b <- stats::coef(fit$model)[preds]
      base <- unname(stats::predict(fit$model, fit$typical))
      v <- b * (unlist(nd[1, preds]) - unlist(fit$typical[preds]))
      rbind(contrib("Typical run", base, "base"), contrib(PRETTY[preds], unname(v), "additive"))
    }
  )
}

poly_formula <- function(preds, deg) {
  terms <- vapply(preds, function(p) {
    if (p == "CPU_Usage") sprintf("poly(I(CPU_Usage / 100), %d, raw = TRUE)", deg)
    else if (p == "Packet_Rate") sprintf("poly(I(Packet_Rate / 1e4), %d, raw = TRUE)", deg)
    else p
  }, character(1))
  stats::as.formula(paste("Response_Time ~", paste(terms, collapse = " + ")))
}

choose_poly_degree <- function(d, preds, degrees = 2:5, k = 5, seed = 1) {
  folds <- with_seed(seed, sample(rep_len(seq_len(k), nrow(d))))
  rmse <- sapply(degrees, function(deg) {
    sqrt(mean(unlist(lapply(seq_len(k), function(f) {
      m <- stats::lm(poly_formula(preds, deg), data = d[folds != f, ])
      (stats::predict(m, d[folds == f, ]) - d$Response_Time[folds == f])^2
    }))))
  })
  degrees[which.min(rmse)]
}

poly_term_group <- function(term) {
  if (grepl("CPU_Usage", term)) "CPU_Usage"
  else if (grepl("Packet_Rate", term)) "Packet_Rate"
  else term
}

make_poly <- function(preds, id = "poly", label = "Polynomial regression", rung = 2) {
  list(
    id = id, label = label, rung = rung, scale = "additive", preds = preds,
    note = "Required by the brief; degree picked by inner cross-validation.",
    fit = function(d, degree = NULL) {
      deg <- if (is.null(degree)) choose_poly_degree(d, preds) else degree
      list(model = stats::lm(poly_formula(preds, deg), data = d), degree = deg,
           typical = typical_point(d, preds))
    },
    predict = function(fit, nd) unname(stats::predict(fit$model, nd)),
    center = function(fit, nd) unname(stats::predict(fit$model, nd)),
    residuals = function(fit) unname(stats::residuals(fit$model)),
    coefs = function(fit) stats::coef(fit$model),
    center_coef = design_center,
    design = design_matrix,
    classical = function(fit, nd, level = 0.95) {
      p <- stats::predict(fit$model, nd, interval = "prediction", level = level)
      data.frame(lwr = p[, "lwr"], upr = p[, "upr"])
    },
    explain = function(fit, nd) {
      tt <- stats::delete.response(stats::terms(fit$model))
      X1 <- stats::model.matrix(tt, nd[1, , drop = FALSE])
      X0 <- stats::model.matrix(tt, fit$typical)
      b <- stats::coef(fit$model)
      labs <- c(NA, attr(tt, "term.labels"))[attr(X1, "assign") + 1]
      keep <- !is.na(labs)
      groups <- vapply(labs[keep], poly_term_group, character(1))
      v <- tapply(((X1 - X0) * b)[keep], groups, sum)
      base <- unname(stats::predict(fit$model, fit$typical))
      rbind(contrib("Typical run", base, "base"), contrib(PRETTY[names(v)], unname(v), "additive"))
    }
  )
}

make_gamma <- function(preds, id = "gamma", label = "Gamma GLM (log link)", rung = 3) {
  list(
    id = id, label = label, rung = rung, scale = "log", preds = preds,
    note = "Handles skew and variance that grows with the mean.",
    fit = function(d) {
      m <- stats::glm(lin_formula(preds), data = d, family = stats::Gamma(link = "log"),
                      control = stats::glm.control(maxit = 100))
      list(model = m, typical = typical_point(d, preds),
           log_resid = unname(log(d$Response_Time) - stats::predict(m, type = "link")))
    },
    predict = function(fit, nd) unname(stats::predict(fit$model, nd, type = "response")),
    center = function(fit, nd) unname(stats::predict(fit$model, nd, type = "link")),
    residuals = function(fit) fit$log_resid,
    coefs = function(fit) stats::coef(fit$model),
    center_coef = design_center,
    design = design_matrix,
    classical = function(fit, nd, level = 0.95) {
      mu <- stats::predict(fit$model, nd, type = "response")
      phi <- summary(fit$model)$dispersion
      a <- (1 - level) / 2
      data.frame(lwr = stats::qgamma(a, shape = 1 / phi, rate = 1 / (phi * mu)),
                 upr = stats::qgamma(1 - a, shape = 1 / phi, rate = 1 / (phi * mu)))
    },
    explain = function(fit, nd) {
      b <- stats::coef(fit$model)[preds]
      base <- unname(stats::predict(fit$model, fit$typical, type = "response"))
      v <- b * (unlist(nd[1, preds]) - unlist(fit$typical[preds]))
      rbind(contrib("Typical run", base, "base"), contrib(PRETTY[preds], unname(v), "log"))
    }
  )
}

gam_formula <- function(preds) {
  k <- c(CPU_Usage = 10, Packet_Rate = 8, Bandwidth = 8, Active_Connections = 8)
  stats::as.formula(paste("Response_Time ~",
                          paste(sprintf("s(%s, k = %d)", preds, k[preds]), collapse = " + ")))
}

make_gam <- function(preds, id = "gam", label = "GAM (smooth curves, Gamma)", rung = 6) {
  list(
    id = id, label = label, rung = rung, scale = "log", preds = preds,
    note = "Flexible benchmark: the data choose each curve's shape.",
    fit = function(d) {
      m <- mgcv::gam(gam_formula(preds), family = stats::Gamma(link = "log"),
                     method = "REML", data = d)
      list(model = m, typical = typical_point(d, preds),
           log_resid = unname(log(d$Response_Time) - as.numeric(mgcv::predict.gam(m, type = "link"))))
    },
    predict = function(fit, nd) unname(as.numeric(mgcv::predict.gam(fit$model, nd, type = "response"))),
    center = function(fit, nd) unname(as.numeric(mgcv::predict.gam(fit$model, nd, type = "link"))),
    residuals = function(fit) fit$log_resid,
    coefs = function(fit) stats::coef(fit$model),
    center_coef = function(fit, b, nd) {
      drop(mgcv::predict.gam(fit$model, nd, type = "lpmatrix") %*% b)
    },
    design = function(fit, nd) mgcv::predict.gam(fit$model, nd, type = "lpmatrix"),
    simulate_coefs = function(fit, B, seed = 11) {
      with_seed(seed, MASS::mvrnorm(B, stats::coef(fit$model), fit$model$Vp))
    },
    n_params = function(fit) sum(fit$model$edf),
    classical = function(fit, nd, level = 0.95) {
      mu <- as.numeric(mgcv::predict.gam(fit$model, nd, type = "response"))
      phi <- fit$model$scale
      a <- (1 - level) / 2
      data.frame(lwr = stats::qgamma(a, shape = 1 / phi, rate = 1 / (phi * mu)),
                 upr = stats::qgamma(1 - a, shape = 1 / phi, rate = 1 / (phi * mu)))
    },
    explain = function(fit, nd) {
      t1 <- mgcv::predict.gam(fit$model, nd[1, , drop = FALSE], type = "terms")
      t0 <- mgcv::predict.gam(fit$model, fit$typical, type = "terms")
      v <- (t1 - t0)[1, ]
      names(v) <- sub("^s\\(([^,)]*).*$", "\\1", names(v))
      base <- unname(as.numeric(mgcv::predict.gam(fit$model, fit$typical, type = "response")))
      rbind(contrib("Typical run", base, "base"), contrib(PRETTY[names(v)], unname(v), "log"))
    }
  )
}

make_ridge <- function(preds, id = "ridge", label = "Ridge regression (log scale)", rung = 7) {
  list(
    id = id, label = label, rung = rung, scale = "log", preds = preds,
    note = "Shrinks coefficients to cope with multicollinearity.",
    fit = function(d, seed = 7) {
      x <- as.matrix(d[preds])
      cv <- with_seed(seed, glmnet::cv.glmnet(x, log(d$Response_Time), alpha = 0, nfolds = 10))
      r <- log(d$Response_Time) - drop(stats::predict(cv, x, s = "lambda.min"))
      list(model = cv, smear = smearing(r), typical = typical_point(d, preds))
    },
    predict = function(fit, nd) {
      exp(drop(stats::predict(fit$model, as.matrix(nd[preds]), s = "lambda.min"))) * fit$smear
    },
    explain = function(fit, nd) {
      b <- as.matrix(stats::coef(fit$model, s = "lambda.min"))[preds, 1]
      v <- b * (unlist(nd[1, preds]) - unlist(fit$typical[preds]))
      base <- exp(drop(stats::predict(fit$model, as.matrix(fit$typical[preds]), s = "lambda.min"))) * fit$smear
      rbind(contrib("Typical run", base, "base"), contrib(PRETTY[preds], unname(v), "log"))
    }
  )
}

QUEUE_MARGIN <- 0.5

nls_fit <- function(formula, data, start, lower, upper) {
  minpack.lm::nlsLM(formula, data = data, start = start, lower = lower, upper = upper,
                    control = minpack.lm::nls.lm.control(maxiter = 1000))
}

queue_g <- function(theta, cpu) log(theta[["b0"]] + theta[["S"]] / (1 - cpu / theta[["U"]]))

spec_queue <- list(
  id = "queue", label = "Queueing law, CPU only (naive M/M/1)", rung = 4, scale = "log",
  preds = "CPU_Usage",
  note = "R = b0 + S / (1 - CPU/U). Knows how busy the server is, not how costly each request is.",
  fit = function(d) {
    u_low <- max(d$CPU_Usage) + QUEUE_MARGIN
    m <- nls_fit(log(Response_Time) ~ log(b0 + S / (1 - CPU_Usage / U)), d,
                 start = list(b0 = 2, S = 8, U = u_low + 2),
                 lower = c(b0 = 0, S = 0.1, U = u_low), upper = c(b0 = 100, S = 500, U = 250))
    r <- unname(stats::residuals(m))
    list(model = m, theta = stats::coef(m), smear = smearing(r), log_resid = r)
  },
  predict = function(fit, nd) {
    cpu <- pmin(nd$CPU_Usage, fit$theta[["U"]] - QUEUE_MARGIN)
    exp(queue_g(fit$theta, cpu)) * fit$smear
  },
  explain = function(fit, nd) {
    th <- fit$theta
    cpu <- min(nd$CPU_Usage[1], th[["U"]] - QUEUE_MARGIN)
    q <- 1 / (1 - cpu / th[["U"]])
    contrib(c("Fixed overhead", "Processing time", "Waiting in queue"),
            unname(c(th[["b0"]], th[["S"]], th[["S"]] * (q - 1)) * fit$smear), "stack")
  }
)

rung_label <- function(r) ifelse(r == 4.1, "4b", ifelse(r == 4.2, "4c", as.character(r)))

oplaw_rho <- function(cpu, U) pmin((cpu - IDLE_CPU) / (U - IDLE_CPU), 1 - QUEUE_MARGIN / 100)

make_oplaw <- function(fixed_capacity, id, label, rung) {
  list(
    id = id, label = label, rung = rung, scale = "log", preds = c("CPU_Usage", "Request_Rate"),
    note = if (fixed_capacity) {
      "Utilisation law + queueing; capacity fixed at 100% busy (system knowledge). Uses the request rate from the access log."
    } else {
      "Utilisation law + queueing; capacity estimated from the data. Uses the request rate from the access log."
    },
    fit = function(d) {
      if (fixed_capacity) {
        m <- nls_fit(log(Response_Time) ~ log(a + k * oplaw_rho(CPU_Usage, 100 + IDLE_CPU)^2 /
                                                (Request_Rate * (1 - oplaw_rho(CPU_Usage, 100 + IDLE_CPU)))),
                     d, start = list(a = 10, k = 10), lower = c(a = 0, k = 1e-3), upper = c(a = 100, k = 1e5))
        theta <- c(stats::coef(m), U = 100 + IDLE_CPU)
      } else {
        u_low <- max(d$CPU_Usage) + QUEUE_MARGIN
        m <- nls_fit(log(Response_Time) ~ log(a + k * oplaw_rho(CPU_Usage, U)^2 /
                                                (Request_Rate * (1 - oplaw_rho(CPU_Usage, U)))),
                     d, start = list(a = 10, k = 10, U = u_low + 2),
                     lower = c(a = 0, k = 1e-3, U = u_low), upper = c(a = 100, k = 1e5, U = 250))
        theta <- stats::coef(m)
      }
      r <- unname(stats::residuals(m))
      list(model = m, theta = theta, smear = smearing(r), log_resid = r)
    },
    predict = function(fit, nd) {
      th <- fit$theta
      rho <- oplaw_rho(nd$CPU_Usage, th[["U"]])
      (th[["a"]] + th[["k"]] * rho^2 / (nd$Request_Rate * (1 - rho))) * fit$smear
    },
    explain = function(fit, nd) {
      th <- fit$theta
      rho <- oplaw_rho(nd$CPU_Usage[1], th[["U"]])
      contrib(c("Processing + overhead", "Waiting in queue"),
              c(th[["a"]], th[["k"]] * rho^2 / (nd$Request_Rate[1] * (1 - rho))) * fit$smear, "stack")
    }
  )
}

fit_packet_nls <- function(d) {
  is_get <- as.numeric(d$Attack_Type == "get_flood")
  mx_get <- max(d$Packet_Rate[is_get == 1])
  mx_q <- max(d$Packet_Rate[is_get == 0])
  dd <- data.frame(y = log(d$Response_Time), pr = d$Packet_Rate, g = is_get)
  nls_fit(y ~ log(S) - log(1 - pr / (mu_get * g + mu_query * (1 - g))), dd,
          start = list(S = 10, mu_get = mx_get * 1.2, mu_query = mx_q * 1.2),
          lower = c(S = 0.1, mu_get = mx_get + 1, mu_query = mx_q + 1),
          upper = c(S = 500, mu_get = mx_get * 20, mu_query = mx_q * 20))
}

packet_center <- function(theta, pr, attack_type) {
  mu <- ifelse(attack_type == "get_flood", theta[["mu_get"]], theta[["mu_query"]])
  log(theta[["S"]]) - log(1 - pmin(pr, mu * 0.995) / mu)
}

spec_packet <- list(
  id = "packet", label = "Queueing law, packet rate per attack type", rung = 5, scale = "log",
  preds = c("Packet_Rate", "Attack_Type"),
  note = "R = S / (1 - PacketRate / mu_type). Each attack type gets its own breaking point.",
  fit = function(d) {
    m <- fit_packet_nls(d)
    r <- unname(stats::residuals(m))
    list(model = m, theta = stats::coef(m), smear = smearing(r), log_resid = r)
  },
  predict = function(fit, nd) exp(packet_center(fit$theta, nd$Packet_Rate, nd$Attack_Type)) * fit$smear
)

breaking_point <- function(theta, smear, sla_ms) {
  frac <- max(0, 1 - theta[["S"]] * smear / sla_ms)
  c(get_flood = theta[["mu_get"]] * frac, query_flood = theta[["mu_query"]] * frac)
}

F_LITTLE <- log(Response_Time) ~ log(Active_Connections) + log(Packet_Rate) + log(Bandwidth)

spec_little <- list(
  id = "little", label = "Little's-law form (log-log)", rung = 8, scale = "log",
  preds = PREDICTORS[1:3],
  note = "Monitoring model: uses connections, which are a symptom of slowness.",
  fit = function(d) {
    m <- stats::lm(F_LITTLE, data = d)
    list(model = m, smear = smearing(stats::residuals(m)))
  },
  predict = function(fit, nd) unname(exp(stats::predict(fit$model, nd)) * fit$smear)
)

spec_quantile <- list(
  id = "quantile", label = "Quantile regression (median, log-log)", rung = 9, scale = "log",
  preds = PREDICTORS[1:3],
  note = "Models the median and the slow tail directly; robust to outliers.",
  fit = function(d, taus = c(0.5, 0.9, 0.95)) {
    list(model = quantreg::rq(F_LITTLE, tau = taus, data = d), taus = taus)
  },
  predict = function(fit, nd, tau = 0.5) {
    p <- stats::predict(fit$model, nd)
    p <- if (is.matrix(p)) p[, which(fit$taus == tau)] else p
    unname(exp(p))
  }
)

MONITOR_SPECS <- list(
  mlr = make_mlr(PREDICTORS),
  poly = make_poly(PREDICTORS),
  gamma = make_gamma(PREDICTORS),
  queue = spec_queue,
  packet = spec_packet,
  gam = make_gam(PREDICTORS),
  ridge = make_ridge(PREDICTORS),
  little = spec_little,
  quantile = spec_quantile,
  rf = make_rf(PREDICTORS)
)

FORECAST_SPECS <- list(
  mlr_f = make_mlr(FORECAST_PREDICTORS, "mlr_f", "Multiple linear regression", 1),
  poly_f = make_poly(FORECAST_PREDICTORS, "poly_f", "Polynomial regression", 2),
  gamma_f = make_gamma(FORECAST_PREDICTORS, "gamma_f", "Gamma GLM (log link)", 3),
  queue = spec_queue,
  oplaw_est = make_oplaw(FALSE, "oplaw_est", "Operational-law queueing, capacity estimated", 4.1),
  oplaw_fixed = make_oplaw(TRUE, "oplaw_fixed", "Operational-law queueing, capacity fixed", 4.2),
  gam_f = make_gam(FORECAST_PREDICTORS, "gam_f", "GAM (smooth curves, Gamma)", 6),
  ridge_f = make_ridge(FORECAST_PREDICTORS, "ridge_f", "Ridge regression (log scale)", 7),
  rf_f = make_rf(FORECAST_PREDICTORS, "rf_f", "Random forest (machine learning)", 10)
)

ALL_SPECS <- c(MONITOR_SPECS, FORECAST_SPECS[setdiff(names(FORECAST_SPECS), names(MONITOR_SPECS))])

INTERVAL_MODELS <- c("gam", "gamma", "poly")
