BASICS_UNIT <- c(Packet_Rate = "packet per second", Bandwidth = "unit of bandwidth",
                 Active_Connections = "open connection", CPU_Usage = "percentage point of CPU")

basics_formula <- function(response = "Response_Time", predictors = PREDICTORS) {
  stats::reformulate(predictors, response = response)
}

course_coef_table <- function(d, level = 0.95) {
  m <- stats::lm(basics_formula(), data = d)
  cf <- summary(m)$coefficients
  ci <- stats::confint(m, level = level)
  tab <- data.frame(term = rownames(cf), estimate = cf[, 1], se = cf[, 2], t = cf[, 3], p = cf[, 4],
                    lower = ci[, 1], upper = ci[, 2], row.names = NULL, stringsAsFactors = FALSE)
  tab$t_crit <- stats::qt(1 - (1 - level) / 2, stats::df.residual(m))
  tab$reject <- abs(tab$t) > tab$t_crit
  slopes <- tab[tab$term != "(Intercept)", ]
  top <- slopes[which.max(abs(slopes$t)), ]
  unit <- BASICS_UNIT[[top$term]]
  sentence <- sprintf("%s is the strongest predictor (t = %.1f): each extra %s changes response time by %.3g ms (95%% CI %.3g to %.3g), holding the other three fixed.",
                      PRETTY[[top$term]], top$t, unit, top$estimate, top$lower, top$upper)
  sentences <- vapply(seq_len(nrow(slopes)), function(i) {
    s <- slopes[i, ]
    sprintf("Each extra %s %s %.3g ms in response time (95%% CI %.3g to %.3g; %s), holding the other three fixed.",
            BASICS_UNIT[[s$term]], if (s$estimate >= 0) "adds" else "removes", abs(s$estimate), s$lower, s$upper,
            if (s$reject) "significant" else "not significant")
  }, character(1))
  names(sentences) <- slopes$term
  list(table = tab, strongest = top$term, sentence = sentence, sentences = sentences, df = stats::df.residual(m), n = stats::nobs(m))
}

course_anova <- function(d) {
  m <- stats::lm(basics_formula(), data = d)
  y <- m$model[[1]]
  n <- length(y)
  k <- length(m$coefficients) - 1
  sst <- sum((y - mean(y))^2)
  sse <- sum(stats::residuals(m)^2)
  ssr <- sst - sse
  msr <- ssr / k
  mse <- sse / (n - k - 1)
  f <- msr / mse
  tab <- data.frame(source = c("Regression", "Error", "Total"),
                    ss = c(ssr, sse, sst), df = c(k, n - k - 1, n - 1),
                    ms = c(msr, mse, NA_real_), stringsAsFactors = FALSE)
  list(table = tab, ssr = ssr, sse = sse, sst = sst, msr = msr, mse = mse, F = f,
       df1 = k, df2 = n - k - 1, p = stats::pf(f, k, n - k - 1, lower.tail = FALSE),
       F_crit = stats::qf(0.95, k, n - k - 1), reject = f > stats::qf(0.95, k, n - k - 1),
       r2 = ssr / sst, adj_r2 = 1 - (sse / (n - k - 1)) / (sst / (n - 1)), sigma = sqrt(mse), n = n)
}

course_matrix <- function(d) {
  X <- cbind("(Intercept)" = 1, as.matrix(d[PREDICTORS]))
  Y <- as.matrix(d$Response_Time)
  XtX <- t(X) %*% X
  XtY <- t(X) %*% Y
  b <- solve(XtX, XtY)
  b_lm <- stats::coef(stats::lm(basics_formula(), data = d))
  list(XtX = XtX, XtY = XtY, b = b, XtX_inv = solve(XtX), n = nrow(X), p = ncol(X) - 1,
       max_diff = max(abs(drop(b) - b_lm[rownames(b)])))
}

course_bands <- function(d, along = "CPU_Usage", n_grid = 80, level = 0.95) {
  m <- stats::lm(basics_formula(), data = d)
  g <- as.data.frame(lapply(d[PREDICTORS], mean))[rep(1, n_grid), , drop = FALSE]
  g[[along]] <- seq(min(d[[along]]), max(d[[along]]), length.out = n_grid)
  ci <- stats::predict(m, g, interval = "confidence", level = level)
  pi <- stats::predict(m, g, interval = "prediction", level = level)
  grid <- data.frame(x = g[[along]], fit = ci[, "fit"], ci_lwr = ci[, "lwr"], ci_upr = ci[, "upr"],
                     pi_lwr = pi[, "lwr"], pi_upr = pi[, "upr"])
  mid <- grid[which.min(abs(grid$x - mean(d[[along]]))), ]
  list(grid = grid, along = along, level = level,
       ci_width_mid = mid$ci_upr - mid$ci_lwr, pi_width_mid = mid$pi_upr - mid$pi_lwr)
}

course_simple <- function(d, x = "Packet_Rate", y = "Response_Time") {
  m <- stats::lm(stats::reformulate(x, response = y), data = d)
  cf <- summary(m)$coefficients[x, ]
  ci <- stats::confint(m)[x, ]
  r <- stats::cor(d[[x]], d[[y]])
  r2 <- summary(m)$r.squared
  verdict <- if (cf[4] >= 0.05) "not significant" else if (r2 < 0.1) "significant but not useful" else "significant and useful"
  list(x = x, y = y, intercept = unname(stats::coef(m)[1]), slope = unname(cf[1]), se = unname(cf[2]),
       t = unname(cf[3]), p = unname(cf[4]), lower = unname(ci[1]), upper = unname(ci[2]),
       r = r, r2 = r2, sigma = summary(m)$sigma, df = stats::df.residual(m), verdict = verdict,
       fit = data.frame(x = range(d[[x]]), y = stats::predict(m, stats::setNames(data.frame(range(d[[x]])), x))))
}

course_diagnostics <- function(d) {
  m <- stats::lm(basics_formula(), data = d)
  dw <- lmtest::dwtest(m)
  sq <- paste0("I(", PREDICTORS, "^2)", collapse = " + ")
  white_f <- stats::as.formula(paste("~ (", paste(PREDICTORS, collapse = " + "), ")^2 +", sq))
  white <- lmtest::bptest(m, white_f, data = d)
  bp <- lmtest::bptest(m)
  X <- scale(as.matrix(d[PREDICTORS]))
  ev <- eigen(stats::cor(d[PREDICTORS]), symmetric = TRUE, only.values = TRUE)$values
  list(dw = unname(dw$statistic), dw_p = dw$p.value,
       white = unname(white$statistic), white_df = unname(white$parameter), white_p = white$p.value,
       bp = unname(bp$statistic), bp_df = unname(bp$parameter), bp_p = bp$p.value,
       condition_number = kappa(X, exact = TRUE), eigenvalues = ev,
       condition_indices = sqrt(max(ev) / ev))
}

course_wls <- function(d) {
  m <- stats::lm(basics_formula(), data = d)
  aux <- stats::lm(abs(stats::residuals(m)) ~ stats::fitted(m))
  sd_hat <- pmax(stats::fitted(aux), 1e-3 * max(stats::fitted(aux)))
  d$.w <- 1 / sd_hat^2
  w <- stats::lm(basics_formula(), data = d, weights = .w)
  bp_before <- lmtest::bptest(m)
  bp_after <- lmtest::bptest(w)
  wres <- stats::residuals(w) * sqrt(d$.w)
  s_o <- summary(m)$coefficients
  s_w <- summary(w)$coefficients
  tab <- data.frame(term = rownames(s_o), ols = s_o[, 1], se_ols = s_o[, 2], p_ols = s_o[, 4],
                    wls = s_w[, 1], se_wls = s_w[, 2], p_wls = s_w[, 4], row.names = NULL,
                    stringsAsFactors = FALSE)
  tab$se_ratio <- tab$se_wls / tab$se_ols
  list(table = tab,
       bp_before = unname(bp_before$statistic), bp_before_p = bp_before$p.value,
       bp_after = unname(bp_after$statistic), bp_after_p = unname(bp_after$p.value),
       resid_before = data.frame(fitted = stats::fitted(m), r = stats::residuals(m)),
       resid_after = data.frame(fitted = stats::fitted(w), r = wres),
       weight_ratio = max(d$.w) / min(d$.w))
}

course_inference <- function(d) {
  list(n = nrow(d), coef = course_coef_table(d), anova = course_anova(d), matrix = course_matrix(d), bands = course_bands(d),
       simple = course_simple(d), diag = course_diagnostics(d), wls = course_wls(d))
}

course_effect_sizes <- function(d, level = 0.95) {
  m <- stats::lm(basics_formula(), data = d)
  cf <- summary(m)$coefficients
  ci <- stats::confint(m, level = level)
  df <- stats::df.residual(m)
  tc <- stats::qt(1 - (1 - level) / 2, df)
  x <- PREDICTORS
  t <- unname(cf[x, 3])
  out <- data.frame(term = x, estimate = unname(cf[x, 1]), lower = unname(ci[x, 1]), upper = unname(ci[x, 2]),
                    beta = unname(cf[x, 1]) * vapply(x, function(v) stats::sd(d[[v]]), 0) / stats::sd(d$Response_Time),
                    partial_r2 = t^2 / (t^2 + df), t = t, t_crit = tc, reject = abs(t) > tc,
                    p = unname(cf[x, 4]), df = df, row.names = NULL, stringsAsFactors = FALSE)
  out$unit <- unname(BASICS_UNIT[out$term])
  out$biggest <- seq_len(nrow(out)) == which.max(abs(out$beta))
  out$direction <- ifelse(out$estimate >= 0, "adds", "removes")
  out
}

course_assumptions <- function(d) {
  m <- stats::lm(basics_formula(), data = d)
  n <- stats::nobs(m)
  st_p <- function(p) if (p < 0.001) "fail" else if (p < 0.05) "watch" else "ok"
  rs <- lmtest::resettest(m, power = 2:3, type = "fitted")
  bp <- lmtest::bptest(m)
  dg <- course_diagnostics(d)
  r <- stats::residuals(m)
  r5 <- if (length(r) > 5000) r[seq_len(5000)] else r
  sw <- stats::shapiro.test(r5)
  skew <- mean((r - mean(r))^3) / stats::sd(r)^3
  kurt <- mean((r - mean(r))^4) / stats::sd(r)^4 - 3
  v <- car::vif(m)
  cd <- stats::cooks.distance(m)
  infl <- cd > 4 / n
  n_infl <- sum(infl)
  heavy <- if (n_infl) mean(d$Active_Connections[infl] >= stats::median(d$Active_Connections)) else NA_real_
  w <- course_wls(d)
  dwst <- if (dg$dw_p < 0.001) "fail" else if (dg$dw_p < 0.05) "watch" else "ok"
  vmax <- max(v)
  vst <- if (vmax > 10) "fail" else if (vmax > 5) "watch" else "ok"
  ist <- if (n_infl == 0) "ok" else if (n_infl / n <= 0.10) "watch" else "fail"
  fx <- function(...) paste0(...)
  rows <- list(
    list(assumption = "Linearity", test = "RESET (fitted², fitted³)", statistic = unname(rs$statistic), p = rs$p.value,
         status = st_p(rs$p.value),
         meaning = if (rs$p.value < 0.05) "The straight-line model misses some curvature." else "No sign that a curve is missing.",
         fix = if (rs$p.value < 0.05) "Polynomial terms or a GAM, in the Model lab." else "None needed."),
    list(assumption = "Constant variance", test = "Breusch–Pagan (White: see Regression basics)", statistic = unname(bp$statistic), p = bp$p.value,
         status = st_p(bp$p.value),
         meaning = if (bp$p.value < 0.05) "The error spread changes with the predictors, so plain OLS standard errors are off." else "The error spread looks constant.",
         fix = if (bp$p.value < 0.05) sprintf("Weighted least squares (Breusch–Pagan falls to %.1f) and HC3 robust errors.", w$bp_after) else "None needed.",
         extra = list(white = dg$white, white_p = dg$white_p, bp_after = w$bp_after, bp_after_p = w$bp_after_p)),
    list(assumption = "Normal residuals", test = "Shapiro–Wilk", statistic = unname(sw$statistic), p = sw$p.value,
         status = st_p(sw$p.value),
         meaning = if (sw$p.value < 0.05) sprintf("The residuals are not exactly normal (skew %.2f, excess kurtosis %.2f); check the Q-Q plot.", skew, kurt) else "The residuals look normal; the Q-Q plot should hug its line.",
         fix = if (sw$p.value < 0.05) "Large samples tolerate this; HC3 errors and bootstrap intervals do not need normality." else "None needed.",
         extra = list(skew = skew, kurtosis = kurt, n_tested = length(r5))),
    list(assumption = "Independence", test = "Durbin–Watson", statistic = dg$dw, p = dg$dw_p, status = dwst,
         meaning = if (dg$dw_p < 0.05) "Neighbouring runs have correlated errors." else "No sign that neighbouring runs share errors (2 means none).",
         fix = if (dg$dw_p < 0.05) "Add a time term or use autocorrelation-robust errors." else "None needed; the runs are independent simulations."),
    list(assumption = "Multicollinearity", test = "Largest VIF (cut-offs 5 and 10)", statistic = vmax, p = NA_real_, status = vst,
         meaning = if (vmax > 5) sprintf("%s is largely explained by the other predictors.", PRETTY[[names(v)[which.max(v)]]]) else "No predictor is explained by the others.",
         fix = if (vmax > 5) "Kept both predictors on purpose and read them together; ridge or a combined index would split the credit." else "None needed.",
         extra = list(vif = v)),
    list(assumption = "Influential points", test = "Cook's D above 4/n (count)", statistic = n_infl, p = NA_real_, status = ist,
         meaning = if (n_infl == 0) "No run pulls the fit." else sprintf("%d of %d runs have Cook's D above 4/n.", n_infl, n),
         fix = if (n_infl == 0) "None needed." else sprintf("Checked: %.0f%% of them are heavy-load runs (connections at or above the median), not data errors.", 100 * heavy),
         extra = list(n = n, max_cooks = max(cd), share_heavy = heavy)))
  out <- data.frame(
    assumption = vapply(rows, `[[`, "", "assumption"), test = vapply(rows, `[[`, "", "test"),
    statistic = vapply(rows, `[[`, 0, "statistic"), p = vapply(rows, `[[`, 0, "p"),
    status = vapply(rows, `[[`, "", "status"), meaning = vapply(rows, `[[`, "", "meaning"),
    fix = vapply(rows, `[[`, "", "fix"), stringsAsFactors = FALSE)
  attr(out, "extra") <- stats::setNames(lapply(rows, function(z) z$extra), out$assumption)
  out
}

course_equation <- function(d) {
  b <- stats::coef(stats::lm(basics_formula(), data = d))
  g <- function(v) formatC(abs(v), format = "g", digits = 3)
  terms <- vapply(PREDICTORS, function(p) sprintf(" %s %s\u00b7%s", if (b[[p]] < 0) "\u2212" else "+", g(b[[p]]), p), "")
  paste0("\u0177 = ", formatC(b[["(Intercept)"]], format = "g", digits = 3), paste(terms, collapse = ""))
}

course_r2_line <- function(d) {
  r2 <- course_anova(d)$r2
  sprintf("R\u00b2 = %.3f: the four indicators explain %.1f%% of the variation in response time.", r2, 100 * r2)
}

course_model_compare <- function(d) {
  m <- stats::lm(basics_formula(), data = d)
  sq <- stats::reformulate(c(PREDICTORS, paste0("I(", PREDICTORS, "^2)")), response = "Response_Time")
  p <- stats::lm(sq, data = d)
  aux <- stats::lm(abs(stats::residuals(m)) ~ stats::fitted(m))
  sd_hat <- pmax(stats::fitted(aux), 1e-3 * max(stats::fitted(aux)))
  d$.w <- 1 / sd_hat^2
  w <- stats::lm(basics_formula(), data = d, weights = .w)
  y <- d$Response_Time
  r2_w <- summary(w)$r.squared
  se_w <- sqrt(sum((y - stats::fitted(w))^2) / stats::df.residual(w))
  data.frame(model = c("Multiple regression (OLS)", "Quadratic polynomial", "Weighted least squares"),
             se = c(summary(m)$sigma, summary(p)$sigma, se_w),
             r2 = c(summary(m)$r.squared, summary(p)$r.squared, r2_w),
             adj_r2 = c(summary(m)$adj.r.squared, summary(p)$adj.r.squared, summary(w)$adj.r.squared),
             stringsAsFactors = FALSE)
}

