poly_formula2 <- function(cpu_deg, pr_deg, extra = c("Bandwidth", "Active_Connections")) {
  term <- function(v, scale, deg) {
    if (deg == 1) v else sprintf("poly(I(%s / %s), %d, raw = TRUE)", v, scale, deg)
  }
  stats::as.formula(paste("Response_Time ~", paste(c(term("CPU_Usage", "100", cpu_deg),
                                                      term("Packet_Rate", "1e4", pr_deg), extra),
                                                    collapse = " + ")))
}

nested_f <- function(small, big, question, plain_yes, plain_no) {
  a <- stats::anova(small, big)
  p <- a[2, "Pr(>F)"]
  data.frame(question = question, F = a[2, "F"], df1 = a[2, "Df"], df2 = a[2, "Res.Df"],
             p_value = p, verdict = if (p < 0.05) plain_yes else plain_no)
}

loo_rmse_lm <- function(m) {
  e <- stats::residuals(m) / (1 - stats::hatvalues(m))
  sqrt(mean(e^2))
}
loo_rmse_refit <- function(d, fit_fn, predict_fn) {
  pred <- vapply(seq_len(nrow(d)), function(i) predict_fn(fit_fn(d[-i, ]), d[i, , drop = FALSE]), numeric(1))
  sqrt(mean((pred - d$Response_Time)^2))
}

classical_toolkit <- function(d, poly_degree) {
  d$Attack_Type <- factor(d$Attack_Type, levels = c("get_flood", "query_flood"))
  y <- d$Response_Time
  n <- nrow(d)
  f_mlr <- lin_formula(PREDICTORS)
  m_mlr <- stats::lm(f_mlr, data = d)
  m_poly <- stats::lm(poly_formula2(poly_degree, poly_degree), data = d)
  m_cpu_lin <- stats::lm(poly_formula2(1, poly_degree), data = d)
  m_pr_lin <- stats::lm(poly_formula2(poly_degree, 1), data = d)
  m_no_bw <- stats::lm(poly_formula2(poly_degree, poly_degree, extra = "Active_Connections"), data = d)
  m_poly_log <- stats::lm(stats::update(poly_formula2(poly_degree, poly_degree), log(Response_Time) ~ .), data = d)
  m_no_bw_log <- stats::lm(stats::update(poly_formula2(poly_degree, poly_degree, extra = "Active_Connections"),
                                         log(Response_Time) ~ .), data = d)
  m_attack <- stats::lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage + Attack_Type, data = d)
  m_inter <- stats::lm(Response_Time ~ (Packet_Rate + Bandwidth + Active_Connections + CPU_Usage) * Attack_Type, data = d)
  m_log <- stats::lm(log(Response_Time) ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, data = d)
  m_gamma <- stats::glm(f_mlr, family = stats::Gamma(link = "log"), data = d)

  ftests <- rbind(
    nested_f(m_mlr, m_poly, sprintf("Is curvature needed? (linear vs degree-%d polynomial)", poly_degree),
             "Yes: the straight-line model misses real curvature.", "No: the straight line is enough."),
    nested_f(m_cpu_lin, m_poly, "Is the curvature in CPU usage real?",
             "Yes: response time bends with CPU (the queueing hockey stick).", "No: CPU acts linearly."),
    nested_f(m_pr_lin, m_poly, "Is the curvature in packet rate real?",
             "Yes: packet rate also needs curved terms.", "No: packet rate acts linearly once CPU is curved."),
    nested_f(m_no_bw, m_poly, "Does bandwidth add anything, given the rest? (millisecond scale)",
             "Yes: bandwidth carries information the others do not.",
             "No, not on the millisecond scale: given the polynomial's other terms, bandwidth adds nothing."),
    nested_f(m_no_bw_log, m_poly_log, "Does bandwidth add anything? (log scale)",
             "Yes on the log scale, where the Gamma GLM and GAM work, so whether bandwidth is redundant depends on the model.",
             "No: bandwidth adds nothing on the log scale either."),
    nested_f(m_mlr, m_attack, "Does the attack type shift response time?",
             "Yes: the two attacks differ at the same indicator values.", "No: the attack type adds nothing."),
    nested_f(m_attack, m_inter, "Does the attack type change the slopes?",
             "Yes: the slopes differ, mainly for active connections (see the slopes table); one pooled model is misspecified.",
             "No: the slopes are shared.")
  )

  jac <- 2 * sum(log(y))
  smear_log <- smearing(stats::residuals(m_log))
  crit <- function(label, m, k, r2, adj, aic, bic, loo, scale_note) {
    data.frame(model = label, parameters = k, r2 = r2, adj_r2 = adj, aic = aic, bic = bic,
               loo_rmse = loo, note = scale_note)
  }
  s <- function(m) summary(m)
  criteria <- rbind(
    crit("Multiple linear regression", m_mlr, length(stats::coef(m_mlr)), s(m_mlr)$r.squared, s(m_mlr)$adj.r.squared,
         stats::AIC(m_mlr), stats::BIC(m_mlr), loo_rmse_lm(m_mlr), ""),
    crit(sprintf("Polynomial (degree %d)", poly_degree), m_poly, length(stats::coef(m_poly)), s(m_poly)$r.squared,
         s(m_poly)$adj.r.squared, stats::AIC(m_poly), stats::BIC(m_poly), loo_rmse_lm(m_poly), ""),
    crit("Linear + attack type", m_attack, length(stats::coef(m_attack)), s(m_attack)$r.squared, s(m_attack)$adj.r.squared,
         stats::AIC(m_attack), stats::BIC(m_attack), loo_rmse_lm(m_attack), ""),
    crit("Linear x attack type (interactions)", m_inter, length(stats::coef(m_inter)), s(m_inter)$r.squared,
         s(m_inter)$adj.r.squared, stats::AIC(m_inter), stats::BIC(m_inter), loo_rmse_lm(m_inter), ""),
    crit("Log-linear regression", m_log, length(stats::coef(m_log)), s(m_log)$r.squared, s(m_log)$adj.r.squared,
         stats::AIC(m_log) + jac, stats::BIC(m_log) + jac,
         loo_rmse_refit(d, function(dd) stats::lm(stats::formula(m_log), data = dd),
                        function(m, nd) exp(stats::predict(m, nd)) * smear_log),
         "R-squared on the log scale; AIC/BIC Jacobian-adjusted to the ms scale"),
    crit("Gamma GLM (log link)", m_gamma, length(stats::coef(m_gamma)), NA_real_, NA_real_,
         stats::AIC(m_gamma), stats::BIC(m_gamma),
         loo_rmse_refit(d, function(dd) stats::glm(f_mlr, family = stats::Gamma(link = "log"), data = dd),
                        function(m, nd) unname(stats::predict(m, nd, type = "response"))),
         "No R-squared for a GLM; deviance explained is reported in the notes")
  )
  gamma_dev_explained <- 1 - m_gamma$deviance / m_gamma$null.deviance

  boxcox_profile <- function(formula) {
    bc <- MASS::boxcox(formula, data = d, lambda = seq(-1.5, 1.5, by = 0.01), plotit = FALSE)
    best <- bc$x[which.max(bc$y)]
    keep <- bc$y >= max(bc$y) - stats::qchisq(0.95, 1) / 2
    list(profile = data.frame(lambda = bc$x, loglik = bc$y), lambda_hat = best,
         ci = range(bc$x[keep]), cutoff = max(bc$y) - stats::qchisq(0.95, 1) / 2)
  }
  boxcox <- list(mlr = boxcox_profile(f_mlr), poly = boxcox_profile(poly_formula2(poly_degree, poly_degree)))

  p <- length(stats::coef(m_mlr))
  dfb <- stats::dfbetas(m_mlr)
  infl <- data.frame(Run_ID = d$Run_ID, Attack_Type = as.character(d$Attack_Type),
                     Response_Time = y, fitted = stats::fitted(m_mlr),
                     leverage = stats::hatvalues(m_mlr), cooks = stats::cooks.distance(m_mlr),
                     dffits = stats::dffits(m_mlr), rstudent = stats::rstudent(m_mlr),
                     max_dfbetas = apply(abs(dfb), 1, max))
  cut <- c(cooks = 4 / n, dffits = 2 * sqrt(p / n), dfbetas = 2 / sqrt(n), leverage = 2 * p / n)
  ot <- car::outlierTest(m_mlr, cutoff = 0.05, n.max = 10)
  outliers <- data.frame(Run_ID = d[names(ot$rstudent), "Run_ID"],
                         rstudent = unname(ot$rstudent), bonferroni_p = unname(ot$bonf.p))
  flagged <- infl$cooks > cut[["cooks"]]
  m_drop <- stats::lm(f_mlr, data = d[!flagged, ])

  hc3 <- lmtest::coeftest(m_mlr, vcov. = sandwich::vcovHC(m_mlr, type = "HC3"))
  m_rlm <- MASS::rlm(f_mlr, data = d, method = "M", maxit = 100)
  ols <- summary(m_mlr)$coefficients
  rob <- summary(m_rlm)$coefficients
  robust <- data.frame(term = rownames(ols), ols = ols[, 1], se_ols = ols[, 2], se_hc3 = hc3[, 2],
                       huber = rob[, 1], se_huber = rob[, 2],
                       without_influential = unname(stats::coef(m_drop)[rownames(ols)]),
                       row.names = NULL)

  b <- stats::coef(m_mlr)
  partial <- do.call(rbind, lapply(PREDICTORS, function(v) {
    data.frame(predictor = v, x = d[[v]], partial = stats::residuals(m_mlr) + b[[v]] * d[[v]],
               line = b[[v]] * d[[v]], Attack_Type = as.character(d$Attack_Type))
  }))

  ci <- stats::coef(m_inter)
  pv <- summary(m_inter)$coefficients[, 4]
  slopes <- data.frame(
    predictor = PREDICTORS,
    slope_get = unname(ci[PREDICTORS]),
    slope_query = unname(ci[PREDICTORS] + ci[paste0(PREDICTORS, ":Attack_Typequery_flood")]),
    p_difference = unname(pv[paste0(PREDICTORS, ":Attack_Typequery_flood")]))

  list(n = n, poly_degree = poly_degree, ftests = ftests, criteria = criteria,
       gamma_dev_explained = gamma_dev_explained, boxcox = boxcox,
       influence = infl, cutoffs = cut, outliers = outliers,
       flag_counts = c(cooks = sum(infl$cooks > cut[["cooks"]]), dffits = sum(abs(infl$dffits) > cut[["dffits"]]),
                       dfbetas = sum(infl$max_dfbetas > cut[["dfbetas"]]), leverage = sum(infl$leverage > cut[["leverage"]])),
       robust = robust, partial = partial, slopes = slopes,
       rss = c(mlr = sum(stats::residuals(m_mlr)^2), attack = sum(stats::residuals(m_attack)^2),
               inter = sum(stats::residuals(m_inter)^2)))
}
