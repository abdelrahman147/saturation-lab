cv_ladder <- function(d, specs, k = 10, repeats = 5, seed = 42) {
  fold_sets <- with_seed(seed, replicate(repeats, sample(rep_len(seq_len(k), nrow(d))), simplify = FALSE))
  rows <- list()
  for (r in seq_len(repeats)) {
    folds <- fold_sets[[r]]
    for (f in seq_len(k)) {
      tr <- d[folds != f, ]
      te <- d[folds == f, ]
      for (s in specs) {
        pred <- tryCatch(s$predict(s$fit(tr), te), error = function(e) rep(NA_real_, nrow(te)))
        err <- pred - te$Response_Time
        rows[[length(rows) + 1]] <- data.frame(
          model = s$id, repeat_id = r, fold = f,
          rmse = sqrt(mean(err^2)), mae = mean(abs(err)),
          mape = 100 * mean(abs(err) / te$Response_Time))
      }
    }
  }
  do.call(rbind, rows)
}

summarise_cv <- function(cv, specs) {
  out <- do.call(rbind, lapply(split(cv, cv$model), function(x) {
    se_by_repeat <- tapply(x$rmse, x$repeat_id, function(r) stats::sd(r) / sqrt(length(r)))
    data.frame(model = x$model[1], rmse = mean(x$rmse), rmse_se = mean(se_by_repeat),
               mae = mean(x$mae), mape = mean(x$mape), failed_folds = sum(is.na(x$rmse)))
  }))
  out$label <- vapply(out$model, function(m) specs[[m]]$label, character(1))
  out$rung <- vapply(out$model, function(m) specs[[m]]$rung, numeric(1))
  out <- out[order(out$rmse), ]
  best <- out[1, ]
  out$within_1se <- out$rmse <= best$rmse + best$rmse_se
  out
}

extrapolation_test <- function(d, specs, cpu_cut) {
  tr <- d[d$CPU_Usage < cpu_cut, ]
  te <- d[d$CPU_Usage >= cpu_cut, ]
  res <- lapply(specs, function(s) {
    pred <- tryCatch(s$predict(s$fit(tr), te), error = function(e) rep(NA_real_, nrow(te)))
    err <- pred - te$Response_Time
    list(metrics = data.frame(model = s$id, label = s$label, rmse = sqrt(mean(err^2)),
                              mae = mean(abs(err)), mape = 100 * mean(abs(err) / te$Response_Time),
                              bias = mean(err)),
         points = data.frame(model = s$id, CPU_Usage = te$CPU_Usage,
                             Response_Time = te$Response_Time, prediction = pred))
  })
  list(cpu_cut = cpu_cut, n_train = nrow(tr), n_test = nrow(te),
       metrics = do.call(rbind, lapply(res, `[[`, "metrics")),
       points = do.call(rbind, lapply(res, `[[`, "points")))
}

lm_diagnostics <- function(m, label) {
  infl <- data.frame(
    fitted = stats::fitted(m), resid = stats::residuals(m),
    std_resid = stats::rstandard(m), leverage = stats::hatvalues(m),
    cooks = stats::cooks.distance(m))
  infl$sqrt_abs_std <- sqrt(abs(infl$std_resid))
  qq <- stats::qqnorm(infl$std_resid, plot.it = FALSE)
  infl$theoretical <- qq$x
  bp <- lmtest::bptest(m)
  sw <- stats::shapiro.test(if (length(infl$resid) > 5000) sample(infl$resid, 5000) else infl$resid)
  reset <- lmtest::resettest(m, power = 2:3)
  vif <- tryCatch({
    v <- car::vif(m)
    if (is.matrix(v)) v[, ncol(v)]^2 else v
  }, error = function(e) NULL)
  hc3 <- lmtest::coeftest(m, vcov. = sandwich::vcovHC(m, type = "HC3"))
  ols <- summary(m)$coefficients
  coefs <- data.frame(term = rownames(ols), estimate = ols[, 1], se_ols = ols[, 2],
                      se_hc3 = hc3[, 2], p_ols = ols[, 4], p_hc3 = hc3[, 4], row.names = NULL)
  tests <- data.frame(
    test = c("Breusch-Pagan (constant variance)", "Shapiro-Wilk (normal residuals)",
             "Ramsey RESET (correct functional form)"),
    statistic = c(unname(bp$statistic), unname(sw$statistic), unname(reset$statistic)),
    p_value = c(bp$p.value, sw$p.value, reset$p.value),
    meaning_if_small = c("Residual spread changes with load: OLS standard errors are unreliable; use HC3.",
                         "Residuals are not normal: classical prediction intervals are unreliable.",
                         "The straight-line form misses curvature: the model is misspecified."))
  list(label = label, points = infl, tests = tests, vif = vif, coefs = coefs,
       r2 = summary(m)$r.squared, adj_r2 = summary(m)$adj.r.squared)
}

relative_importance <- function(d, B = 200, seed = 5) {
  m <- stats::lm(log(Response_Time) ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, data = d)
  ri <- relaimpo::calc.relimp(m, type = "lmg", rela = TRUE)
  bt <- with_seed(seed, relaimpo::boot.relimp(m, b = B, type = "lmg", rela = TRUE))
  ev <- relaimpo::booteval.relimp(bt, level = 0.95)
  data.frame(predictor = names(ri@lmg), share = unname(ri@lmg),
             lower = unname(ev@lmg.lower[1, ]), upper = unname(ev@lmg.upper[1, ]),
             r2_total = ri@R2)
}

littles_law_test <- function(d) {
  run <- function(y, label) {
    dd <- data.frame(logW = log(y / 1000), logL = log(d$Active_Connections), logLambda = log(d$Request_Rate))
    m <- stats::lm(logW ~ logL + logLambda, data = dd)
    ci <- stats::confint(m)
    lh <- car::linearHypothesis(m, c("logL = 1", "logLambda = -1"))
    list(label = label, coefs = data.frame(term = c("Intercept", "log(Active connections)", "log(Request rate)"),
                                          estimate = unname(stats::coef(m)), lower = ci[, 1], upper = ci[, 2],
                                          theory = c(0, 1, -1), row.names = NULL),
         r2 = summary(m)$r.squared, joint_p = lh[2, "Pr(>F)"],
         points = data.frame(x = dd$logL - dd$logLambda, y = dd$logW))
  }
  list(all = run(d$Response_Time_All, "All requests (Little's law applies to the whole system)"),
       legit = run(d$Response_Time, "Legitimate users only"))
}
