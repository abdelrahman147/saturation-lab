study_quests <- function() {
  data.frame(
    id = c("s1", "s2", "s3", "s4", "s5", "s6", "revision", "beyond"),
    title = c("Line by hand", "S.E and R²", "Residuals, t and CI", "Matrix OLS",
              "t against t_critical", "The overall F-test", "Two models", "Beyond the course"),
    section = c("Section 1", "Section 2", "Section 3", "Section 4", "Section 5", "Section 6",
                "Revision", "Extras"),
    blurb = c("Slope, intercept and R² on four or five points.",
              "Sum of squares, S.E and the stability of a slope.",
              "t-test, t_critical, residuals and a 95% CI.",
              "b = (X'X)⁻¹ X'Y with two predictors.",
              "Coefficient t-tests when n is tiny.",
              "SSR, SSE, F and F_critical.",
              "R² up, S.E down, and anova().",
              "VIF, polynomial, GAM, conformal, logistic, lasso."),
    stringsAsFactors = FALSE)
}

STUDY_NOTES <- c(
  s1 = "b1 = S(xy) / S(xx), where S(xy) = sum (x - xbar)(y - ybar) and S(xx) = sum (x - xbar)^2. b0 = ybar - b1 xbar. R^2 = SSR / SST.",
  s2 = "SSE = sum (y - yhat)^2. S.E = sqrt(SSE / (n - 2)). S.E(b1) = S.E / sqrt(S(xx)). S.E(b0) = S.E sqrt(1/n + xbar^2 / S(xx)). A small S.E(b1) means a stable slope.",
  s3 = "t = b1 / S.E(b1). t_critical = qt(0.975, n - 2). |t| > t_critical: reject H0 (beta = 0). CI = b +/- t_critical S.E(b). A CI that contains 0 means not significant. Residual e = y - yhat.",
  s4 = "b = (X'X)^-1 X'Y, where X has a column of ones for the intercept. X'X is (k+1) by (k+1). b_j is the change in Y for one unit of X_j, holding the others constant.",
  s5 = "RSS = sum e^2. sigma^2 = RSS / (n - p - 1). S.E(b_j) = sqrt(sigma^2 [(X'X)^-1]_jj). t_j = b_j / S.E(b_j). Reject H0 when |t_j| > t_critical, df = n - p - 1.",
  s6 = "SSR = sum (yhat - ybar)^2, SSE = RSS, SST = SSR + SSE. F = (SSR / k) / (SSE / (n - k - 1)). F > F_critical = qf(0.95, k, n - k - 1): reject H0, the model is significant.",
  revision = "Lower S.E means predictions are closer to the actual values, so higher R^2 with higher S.E is not clearly better. anova(model1, model2) tests whether a new variable helps: F > F_critical, reject H0.",
  beyond = "VIF above 5 or 10 flags multicollinearity. A polynomial term is tested with its t. A GAM bends with load. Conformal intervals use a quantile of calibration residuals. Logistic: odds ratio = exp(b). Lasso shrinks weak inputs towards 0.")

study_notes <- function(quest) unname(STUDY_NOTES[quest])

.sn <- function(v, d = 2) formatC(round(v, d), format = "f", digits = d, drop0trailing = TRUE, big.mark = ",")
.tol <- function(ans, abs = 0.01, rel = 0) max(abs, rel * abs(ans))
.mat <- function(m, d = 2) {
  paste0("[", paste(apply(m, 1, function(r) paste(vapply(r, .sn, "", d = d), collapse = " ")), collapse = "; "), "]")
}

study_slr <- function(x, y) {
  n <- length(x); xbar <- mean(x); ybar <- mean(y)
  sxx <- sum((x - xbar)^2); sxy <- sum((x - xbar) * (y - ybar)); sst <- sum((y - ybar)^2)
  b1 <- sxy / sxx; b0 <- ybar - b1 * xbar
  fit <- b0 + b1 * x; e <- y - fit
  sse <- sum(e^2); ssr <- sum((fit - ybar)^2)
  df <- n - 2; se <- sqrt(sse / df)
  se_b1 <- se / sqrt(sxx); se_b0 <- se * sqrt(1 / n + xbar^2 / sxx)
  tcrit <- stats::qt(0.975, df)
  list(n = n, xbar = xbar, ybar = ybar, sxx = sxx, sxy = sxy, sst = sst, b1 = b1, b0 = b0,
       fit = fit, e = e, sse = sse, ssr = ssr, df = df, se = se, se_b1 = se_b1, se_b0 = se_b0,
       t1 = b1 / se_b1, t0 = b0 / se_b0, tcrit = tcrit,
       ci1 = b1 + c(-1, 1) * tcrit * se_b1, ci0 = b0 + c(-1, 1) * tcrit * se_b0,
       r2 = ssr / sst, F = ssr / (sse / df))
}

study_line_stats <- function(x, y, b0, b1) {
  fit <- b0 + b1 * x; ybar <- mean(y); n <- length(x)
  sse <- sum((y - fit)^2); ssr <- sum((fit - ybar)^2); sst <- sum((y - ybar)^2)
  list(fit = fit, sse = sse, ssr = ssr, sst = sst, r2 = ssr / sst, se = sqrt(sse / (n - 2)))
}

study_mlr <- function(Xp, y) {
  Xp <- as.matrix(Xp); n <- length(y); k <- ncol(Xp)
  X <- cbind(1, Xp); XtX <- crossprod(X); Xty <- drop(crossprod(X, y))
  inv <- solve(XtX); b <- drop(inv %*% Xty)
  fit <- drop(X %*% b); e <- y - fit
  rss <- sum(e^2); df <- n - k - 1; s2 <- rss / df
  se <- sqrt(s2 * diag(inv)); ybar <- mean(y)
  ssr <- sum((fit - ybar)^2); sst <- sum((y - ybar)^2)
  list(n = n, k = k, X = X, XtX = XtX, Xty = Xty, inv = inv, b = b, fit = fit, e = e,
       rss = rss, df = df, s2 = s2, se = se, t = b / se, tcrit = stats::qt(0.975, df),
       ybar = ybar, ssr = ssr, sst = sst, F = (ssr / k) / (rss / df), fcrit = stats::qf(0.95, k, df))
}

study_tiny_xy <- function(n = 5, x = NULL, slopes = c(1, 2, 3), noise = -2:2, step = 1,
                          accept = function(h) TRUE, tries = 600) {
  h <- NULL
  for (i in seq_len(tries)) {
    xx <- if (!is.null(x)) x else if (sample(c(TRUE, FALSE), 1)) seq_len(n) else 2 * seq_len(n)
    b1 <- sample(slopes, 1); b0 <- sample(6:15, 1)
    y <- b0 + b1 * xx + step * sample(noise, n, replace = TRUE)
    h <- study_slr(xx, y)
    if (h$sse > 0.3 && h$sst > 0 && accept(h)) break
  }
  list(x = xx, y = y, h = h)
}

study_tiny_mlr <- function(n = 4, noise = 0.5, accept = function(m) TRUE, tries = 800) {
  m <- NULL
  for (i in seq_len(tries)) {
    x1 <- if (n == 4) 1:4 else sample(1:6, n)
    x2 <- sample(1:5, n, replace = TRUE)
    X <- cbind(x1, x2)
    if (qr(cbind(1, X))$rank < 3 || kappa(cbind(1, X), exact = TRUE) > 25) next
    b <- c(sample(2:6, 1), sample(c(0.5, 1, 1.5, 2, 3), 1), sample(c(0.5, 1, 1.5, 2), 1))
    y <- round(b[1] + b[2] * x1 + b[3] * x2 + noise * sample(c(-1, -0.5, 0.5, 1), n, TRUE), 1)
    m <- study_mlr(X, y)
    if (m$rss > 0.02 && accept(m)) break
  }
  list(X = X, y = y, m = m)
}

.q <- function(type, prompt, answer, explain, tol = 0, choices = NULL, table = NULL, given = NULL,
               hint = NULL, unit = "") {
  list(type = type, prompt = prompt, answer = if (is.numeric(answer)) unname(answer) else answer, explain = explain, tol = tol, choices = choices,
       table = table, given = given, hint = hint, unit = unit)
}
.num <- function(prompt, answer, explain, tol, ...) .q("numeric", prompt, answer, explain, tol = tol, ...)
.rk <- function(prompt, stat, crit, explain, ...) {
  .q("reject_keep", prompt, if (abs(stat) > crit) "reject" else "keep", explain, ...)
}
.mc <- function(prompt, correct, wrong, explain, ...) {
  labs <- unique(c(correct, wrong))
  labs <- labs[sample.int(length(labs))]
  keys <- letters[seq_along(labs)]
  .q("mc", prompt, keys[match(correct, labs)], explain, choices = stats::setNames(keys, labs), ...)
}
.dec <- function(stat, crit) if (abs(stat) > crit) "reject H0" else "keep H0"

bank_s1 <- function(lab) {
  d <- study_tiny_xy(5); h <- d$h
  tb <- data.frame(x = d$x, y = d$y)
  x0 <- sample(seq(min(d$x), max(d$x)), 1)
  r2s <- vapply(PREDICTORS, function(p)
    summary(stats::lm(stats::reformulate(p, "Response_Time"), lab$stable))$r.squared, numeric(1))
  best <- names(which.max(r2s))
  list(
    .num("Find S(xy) = Σ(x − x̄)(y − ȳ).", h$sxy,
         sprintf("x̄ = %s, ȳ = %s, so S(xy) = %s.", .sn(h$xbar), .sn(h$ybar), .sn(h$sxy)), 0.01, table = tb),
    .num("Find the slope β̂1 = S(xy) / S(xx).", h$b1,
         sprintf("S(xx) = %s, so β̂1 = %s / %s = %s.", .sn(h$sxx), .sn(h$sxy), .sn(h$sxx), .sn(h$b1, 3)),
         0.02, table = tb, given = sprintf("S(xx) = %s", .sn(h$sxx)), hint = "Two decimals."),
    .num("Find the intercept β̂0 = ȳ − β̂1 x̄.", h$b0,
         sprintf("β̂0 = %s − %s × %s = %s.", .sn(h$ybar), .sn(h$b1, 3), .sn(h$xbar), .sn(h$b0, 3)),
         0.03, table = tb, given = sprintf("β̂1 = %s", .sn(h$b1, 4))),
    .num(sprintf("Predict ŷ at x = %s.", .sn(x0)), h$b0 + h$b1 * x0,
         sprintf("ŷ = %s + %s × %s = %s.", .sn(h$b0, 3), .sn(h$b1, 3), .sn(x0), .sn(h$b0 + h$b1 * x0)),
         0.05, given = c(sprintf("β̂0 = %s", .sn(h$b0, 4)), sprintf("β̂1 = %s", .sn(h$b1, 4)))),
    .num("Find R² = SSR / SST.", h$r2,
         sprintf("%s / %s = %s. Near 1 is a near-perfect fit.", .sn(h$ssr, 3), .sn(h$sst, 3), .sn(h$r2, 3)),
         0.005, given = c(sprintf("SSR = %s", .sn(h$ssr, 4)), sprintf("SST = %s", .sn(h$sst, 4)))),
    .mc(sprintf("On the lab's %d stable runs, which single predictor explains the most of Response_Time (highest R²)?", nrow(lab$stable)),
        best, setdiff(PREDICTORS, best),
        sprintf("R² alone: %s.", paste(sprintf("%s %s", names(r2s), .sn(r2s, 3)), collapse = ", ")))
  )
}

bank_s2 <- function(lab) {
  d <- study_tiny_xy(5); h <- d$h
  tb <- data.frame(x = d$x, y = d$y)
  A <- study_tiny_xy(5, x = 1:5, noise = -1:1)
  B <- study_tiny_xy(5, x = 1:5, noise = -3:3, accept = function(hh) hh$se_b1 > A$h$se_b1 + 0.02 || hh$se_b1 < A$h$se_b1 - 0.02)
  two <- data.frame(x = 1:5, `y, data A` = A$y, `y, data B` = B$y, check.names = FALSE)
  stable_A <- A$h$se_b1 < B$h$se_b1
  m1 <- stats::lm(Response_Time ~ Packet_Rate, lab$stable)
  sse_lab <- sum(stats::resid(m1)^2); n_lab <- nrow(lab$stable)
  list(
    .num("Find SSE = Σ(y − ŷ)² for the least-squares line.", h$sse,
         sprintf("Residuals %s, so SSE = %s.", paste(.sn(h$e), collapse = ", "), .sn(h$sse, 3)),
         0.05, table = tb, given = sprintf("ŷ = %s + %s x", .sn(h$b0, 4), .sn(h$b1, 4))),
    .num("Find the standard error of the regression, S.E = √(SSE / (n − 2)).", h$se,
         sprintf("√(%s / %d) = %s. Predictions are about that far from the actual values.", .sn(h$sse, 3), h$n - 2, .sn(h$se, 3)),
         0.02, given = c(sprintf("SSE = %s", .sn(h$sse, 4)), sprintf("n = %d", h$n))),
    .num("Find S.E(β̂1) = S.E / √S(xx).", h$se_b1,
         sprintf("%s / √%s = %s.", .sn(h$se, 3), .sn(h$sxx), .sn(h$se_b1, 4)),
         0.01, given = c(sprintf("S.E = %s", .sn(h$se, 4)), sprintf("S(xx) = %s", .sn(h$sxx)))),
    .num("Find S.E(β̂0) = S.E × √(1/n + x̄² / S(xx)).", h$se_b0,
         sprintf("%s × √(1/%d + %s²/%s) = %s.", .sn(h$se, 3), h$n, .sn(h$xbar), .sn(h$sxx), .sn(h$se_b0, 4)),
         0.03, given = c(sprintf("S.E = %s", .sn(h$se, 4)), sprintf("n = %d, x̄ = %s, S(xx) = %s", h$n, .sn(h$xbar), .sn(h$sxx)))),
    .mc("Same x, two samples of y. Which one gives the more stable slope (smaller S.E(β̂1))?",
        if (stable_A) "Data A" else "Data B", if (stable_A) "Data B" else "Data A",
        sprintf("S.E(β̂1) is %s for A and %s for B. Smaller means the slope is stable.", .sn(A$h$se_b1, 3), .sn(B$h$se_b1, 3)),
        table = two),
    .num(sprintf("Lab check: regress Response_Time on Packet_Rate over n = %s runs. Find S.E = √(SSE / (n − 2)), in ms.", .sn(n_lab, 0)),
         sqrt(sse_lab / (n_lab - 2)),
         sprintf("√(%s / %d) = %s ms.", .sn(sse_lab, 1), n_lab - 2, .sn(sqrt(sse_lab / (n_lab - 2)), 2)),
         0.1, given = sprintf("SSE = %s ms²", .sn(sse_lab, 1)), unit = "ms")
  )
}

bank_s3 <- function(lab) {
  target <- sample(c("reject", "keep"), 1)
  ok <- function(h) {
    r <- abs(h$t1) / h$tcrit
    (r > 1.35 || r < 0.65) && ((abs(h$t1) > h$tcrit) == (target == "reject"))
  }
  d <- if (target == "reject") study_tiny_xy(5, x = 1:5, slopes = c(1, 2), noise = -2:2, step = 0.5, accept = ok)
       else study_tiny_xy(5, x = 1:5, slopes = c(0, 0.5), noise = -3:3, step = 1, accept = ok)
  h <- d$h
  tb <- data.frame(x = d$x, y = d$y)
  j <- sample(5, 1)
  center <- sample(c(-1.4, -0.6, 0.3, 0.9, 1.8), 1); hw <- sample(c(0.4, 0.8, 1.2, 1.6), 1)
  ci <- c(center - hw, center + hw); has0 <- ci[1] < 0 && ci[2] > 0
  list(
    .num("Find t = β̂1 / S.E(β̂1).", h$t1,
         sprintf("S.E = %s, S.E(β̂1) = %s, t = %s / %s = %s.", .sn(h$se, 3), .sn(h$se_b1, 4), .sn(h$b1, 3), .sn(h$se_b1, 4), .sn(h$t1, 2)),
         max(0.05, 0.01 * abs(h$t1)), table = tb,
         given = c(sprintf("β̂1 = %s", .sn(h$b1, 4)), sprintf("SSE = %s", .sn(h$sse, 4)), sprintf("S(xx) = %s", .sn(h$sxx)))),
    .num(sprintf("Find t_critical for α = 0.05, two-sided, df = n − 2 = %d.", h$df), h$tcrit,
         sprintf("t(0.975, %d) = %s.", h$df, .sn(h$tcrit, 3)), 0.01, hint = "R: qt(0.975, df)"),
    .rk(sprintf("H0: β1 = 0. You have t = %s and t_critical = %s. Reject or keep H0?", .sn(h$t1, 2), .sn(h$tcrit, 3)),
        h$t1, h$tcrit,
        sprintf("|t| = %s %s t_critical = %s, so %s.", .sn(abs(h$t1), 2), if (abs(h$t1) > h$tcrit) ">" else "<", .sn(h$tcrit, 3), .dec(h$t1, h$tcrit))),
    .num("Find the upper end of the 95% CI for β1: β̂1 + t_critical × S.E(β̂1).", h$ci1[2],
         sprintf("%s + %s × %s = %s. The CI is (%s, %s).", .sn(h$b1, 3), .sn(h$tcrit, 3), .sn(h$se_b1, 4), .sn(h$ci1[2], 3), .sn(h$ci1[1], 3), .sn(h$ci1[2], 3)),
         0.03, given = c(sprintf("β̂1 = %s", .sn(h$b1, 4)), sprintf("S.E(β̂1) = %s", .sn(h$se_b1, 4)), sprintf("t_critical = %s", .sn(h$tcrit, 3)))),
    .num(sprintf("Find the residual e = y − ŷ at x = %s.", .sn(d$x[j])), h$e[j],
         sprintf("ŷ = %s, y = %s, e = %s.", .sn(h$fit[j], 3), .sn(d$y[j]), .sn(h$e[j], 3)),
         0.03, table = tb, given = sprintf("ŷ = %s + %s x", .sn(h$b0, 4), .sn(h$b1, 4))),
    .mc(sprintf("A 95%% CI for a coefficient is (%s, %s). What do you conclude?", .sn(ci[1], 1), .sn(ci[2], 1)),
        if (has0) "Not significantly different from 0" else "Significantly different from 0",
        if (has0) "Significantly different from 0" else "Not significantly different from 0",
        sprintf("The interval %s 0, so the coefficient is %s.", if (has0) "contains" else "excludes", if (has0) "not significant" else "significant"))
  )
}

bank_s4 <- function(lab) {
  d <- study_tiny_mlr(4, noise = 0.5); m <- d$m
  tb <- data.frame(X1 = d$X[, 1], X2 = d$X[, 2], Y = d$y)
  x0 <- sample(1:4, 1); z0 <- sample(1:4, 1)
  p <- m$k + 1
  list(
    .num("Find the entry of X'X for Σ X1·X2.", m$XtX[2, 3],
         sprintf("X'X = %s. The off-diagonal Σ X1 X2 is %s.", .mat(m$XtX, 0), .sn(m$XtX[2, 3], 0)), 0, table = tb,
         hint = "X has a column of ones, then X1, then X2."),
    .num("Find the entry of X'Y for X1: Σ X1·Y.", m$Xty[2],
         sprintf("X'Y = %s, so Σ X1 Y = %s.", .mat(matrix(m$Xty, nrow = 1), 1), .sn(m$Xty[2], 1)), 0.01, table = tb),
    .num("Find b1, the second entry of b = (X'X)⁻¹ X'Y.", m$b[2],
         sprintf("b = %s. Each unit of X1 adds %s to Y, holding X2 fixed.", .mat(matrix(m$b, nrow = 1), 3), .sn(m$b[2], 3)),
         max(0.03, 0.015 * abs(m$b[2])), table = tb,
         given = c(paste("(X'X)⁻¹ =", .mat(m$inv, 4)), paste("X'Y =", .mat(matrix(m$Xty, nrow = 1), 1)))),
    .num("Find b2, the third entry of b.", m$b[3],
         sprintf("b2 = %s.", .sn(m$b[3], 3)), max(0.03, 0.015 * abs(m$b[3])), table = tb,
         given = c(paste("(X'X)⁻¹ =", .mat(m$inv, 4)), paste("X'Y =", .mat(matrix(m$Xty, nrow = 1), 1)))),
    .num(sprintf("With b = (%s), predict Y at X1 = %d and X2 = %d.", paste(.sn(m$b, 3), collapse = ", "), x0, z0),
         m$b[1] + m$b[2] * x0 + m$b[3] * z0,
         sprintf("%s + %s×%d + %s×%d = %s.", .sn(m$b[1], 3), .sn(m$b[2], 3), x0, .sn(m$b[3], 3), z0,
                 .sn(m$b[1] + m$b[2] * x0 + m$b[3] * z0, 3)), 0.05),
    .mc("Here n = 4 with two predictors and an intercept. What size is X'X?",
        sprintf("%d × %d", p, p), c("4 × 4", "2 × 2", "4 × 3"),
        sprintf("X is 4 × %d, so X'X is %d × %d, one row and column per coefficient.", p, p, p))
  )
}

bank_s5 <- function(lab) {
  n <- sample(4:5, 1)
  target <- sample(c("reject", "keep"), 1)
  ok <- function(m) {
    r <- abs(m$t[2]) / m$tcrit
    (r > 1.4 || r < 0.6) && ((abs(m$t[2]) > m$tcrit) == (target == "reject"))
  }
  d <- study_tiny_mlr(n, noise = if (target == "reject") 0.1 else 0.8, accept = ok); m <- d$m
  tb <- data.frame(X1 = d$X[, 1], X2 = d$X[, 2], Y = d$y)
  pred <- sample(PREDICTORS, 1)
  fm <- stats::lm(stats::reformulate(PREDICTORS, "Response_Time"), lab$stable)
  co <- summary(fm)$coefficients[pred, ]
  tc_lab <- stats::qt(0.975, fm$df.residual)
  list(
    .num("Find RSS = Σ(Y − Ŷ)².", m$rss,
         sprintf("Residuals %s, so RSS = %s. σ̂² = RSS / (n − p − 1) = %s / %d.",
                 paste(.sn(m$e, 3), collapse = ", "), .sn(m$rss, 4), .sn(m$rss, 4), m$df),
         max(0.004, 0.05 * m$rss), table = tb, given = paste("Ŷ =", paste(.sn(m$fit, 4), collapse = ", "))),
    .num("Find S.E(b1) = √(σ̂² [(X'X)⁻¹]₁₁).", m$se[2],
         sprintf("√(%s × %s) = %s.", .sn(m$s2, 4), .sn(m$inv[2, 2], 4), .sn(m$se[2], 4)),
         max(0.005, 0.03 * m$se[2]),
         given = c(sprintf("σ̂² = %s (df = %d)", .sn(m$s2, 4), m$df), sprintf("[(X'X)⁻¹]₁₁ = %s", .sn(m$inv[2, 2], 4)))),
    .num("Find t = b1 / S.E(b1).", m$t[2],
         sprintf("%s / %s = %s.", .sn(m$b[2], 4), .sn(m$se[2], 4), .sn(m$t[2], 2)),
         max(0.05, 0.015 * abs(m$t[2])), given = c(sprintf("b1 = %s", .sn(m$b[2], 4)), sprintf("S.E(b1) = %s", .sn(m$se[2], 4)))),
    .num(sprintf("Find t_critical for α = 0.05, two-sided, df = n − p − 1 = %d.", m$df), m$tcrit,
         sprintf("t(0.975, %d) = %s. A tiny df makes the critical value large.", m$df, .sn(m$tcrit, 3)), 0.01, hint = "R: qt(0.975, df)"),
    .rk(sprintf("H0: β1 = 0. t = %s and t_critical = %s. Reject or keep H0?", .sn(m$t[2], 2), .sn(m$tcrit, 3)),
        m$t[2], m$tcrit,
        sprintf("|t| = %s %s %s, so %s.", .sn(abs(m$t[2]), 2), if (abs(m$t[2]) > m$tcrit) ">" else "<", .sn(m$tcrit, 3), .dec(m$t[2], m$tcrit))),
    .rk(sprintf("Lab, %d runs, all four predictors. For %s: t = %s and t_critical = %s (df = %d). Reject or keep H0: β = 0?",
                nrow(lab$stable), pred, .sn(co[["t value"]], 2), .sn(tc_lab, 3), fm$df.residual),
        co[["t value"]], tc_lab,
        sprintf("|t| = %s %s %s, so %s. With many runs the critical value is near 1.96.", .sn(abs(co[["t value"]]), 2),
                if (abs(co[["t value"]]) > tc_lab) ">" else "<", .sn(tc_lab, 3), .dec(co[["t value"]], tc_lab)))
  )
}

bank_s6 <- function(lab) {
  n <- sample(4:5, 1)
  target <- sample(c("reject", "keep"), 1)
  ok <- function(m) {
    r <- m$F / m$fcrit
    (r > 1.5 || r < 0.6) && ((m$F > m$fcrit) == (target == "reject"))
  }
  d <- study_tiny_mlr(n, noise = if (target == "reject") 0.15 else 0.8, accept = ok); m <- d$m
  tb <- data.frame(X1 = d$X[, 1], X2 = d$X[, 2], Y = d$y)
  list(
    .num("Find SSR = Σ(Ŷ − Ȳ)².", m$ssr,
         sprintf("Ȳ = %s, so SSR = %s.", .sn(m$ybar, 3), .sn(m$ssr, 3)),
         max(0.05, 0.02 * m$ssr), table = tb, given = paste("Ŷ =", paste(.sn(m$fit, 4), collapse = ", "))),
    .num("Find SSE (also called RSS) = Σ(Y − Ŷ)².", m$rss,
         sprintf("SSE = %s. SST = SSR + SSE = %s.", .sn(m$rss, 4), .sn(m$sst, 3)),
         max(0.004, 0.05 * m$rss), table = tb, given = paste("Ŷ =", paste(.sn(m$fit, 4), collapse = ", "))),
    .num(sprintf("Find F = (SSR / k) / (SSE / (n − k − 1)), with k = 2 and n = %d.", n), m$F,
         sprintf("(%s / 2) / (%s / %d) = %s.", .sn(m$ssr, 3), .sn(m$rss, 4), m$df, .sn(m$F, 2)),
         max(0.1, 0.02 * m$F), given = c(sprintf("SSR = %s", .sn(m$ssr, 4)), sprintf("SSE = %s", .sn(m$rss, 4)))),
    .num(sprintf("What are the residual degrees of freedom, n − k − 1, for n = %d and k = 2?", n), m$df,
         sprintf("%d − 2 − 1 = %d.", n, m$df), 0),
    .num(sprintf("Find F_critical for α = 0.05 with (k, n − k − 1) = (2, %d) degrees of freedom.", m$df), m$fcrit,
         sprintf("F(0.95; 2, %d) = %s.", m$df, .sn(m$fcrit, 2)), max(0.02, 0.005 * m$fcrit), hint = "R: qf(0.95, k, df)"),
    .rk(sprintf("H0: all slopes are 0. F = %s and F_critical = %s. Reject or keep H0?", .sn(m$F, 2), .sn(m$fcrit, 2)),
        m$F, m$fcrit,
        sprintf("F = %s %s F_critical = %s, so %s. The model is %s at 5%%.", .sn(m$F, 2), if (m$F > m$fcrit) ">" else "<", .sn(m$fcrit, 2),
                .dec(m$F, m$fcrit), if (m$F > m$fcrit) "significant" else "not significant"))
  )
}

bank_revision <- function(lab) {
  d <- study_tiny_xy(5, x = 1:5, noise = -1:1); h <- d$h
  tb <- data.frame(x = d$x, y = d$y)
  b0v <- h$b0 + sample(c(1, 1.4, -1), 1); b1v <- h$b1 - sample(c(0.2, 0.3), 1)
  v <- study_line_stats(d$x, d$y, b0v, b1v)
  r2a <- round(stats::runif(1, 0.6, 0.85), 2); r2b <- round(r2a + stats::runif(1, 0.03, 0.08), 2)
  sea <- round(stats::runif(1, 2, 4), 1); seb <- round(sea * sample(c(0.8, 1.2, 1.25), 1), 1)
  better <- if (seb < sea) "Model 2" else "Model 1"
  tgt <- sample(c("reject", "keep"), 1)
  an <- NULL
  for (i in 1:600) {
    x1 <- 1:5; x2 <- cumsum(sample(1:3, 5, TRUE)) + sample(0:1, 1)
    c2 <- if (tgt == "reject") sample(c(1, 1.5, 2), 1) else sample(c(0, 0.2), 1)
    y <- round(3 + 1.5 * x1 + c2 * x2 + sample(c(-1, -0.5, 0, 0.5, 1), 5, TRUE), 1)
    m1 <- stats::lm(y ~ x1); m2 <- stats::lm(y ~ x1 + x2)
    a <- stats::anova(m1, m2); Fv <- a$F[2]; fc <- stats::qf(0.95, 1, 2)
    if (is.finite(Fv) && sum(stats::resid(m2)^2) > 0.05 && (Fv > fc) == (tgt == "reject") && (Fv / fc > 1.4 || Fv / fc < 0.6)) {
      an <- list(x1 = x1, x2 = x2, y = y, F = Fv, fc = fc, sse1 = sum(stats::resid(m1)^2), sse2 = sum(stats::resid(m2)^2)); break
    }
  }
  if (is.null(an)) { an <- list(x1 = x1, x2 = x2, y = y, F = Fv, fc = fc, sse1 = sum(stats::resid(m1)^2), sse2 = sum(stats::resid(m2)^2)) }
  list(
    .num("Model 2 is the line ŷ = " |> paste0(.sn(b0v), " + ", .sn(b1v), "x. Find its R² = SSR / SST."), v$r2,
         sprintf("SSR = %s, SST = %s, R² = %s. The least-squares line has R² = %s.", .sn(v$ssr, 3), .sn(v$sst, 3), .sn(v$r2, 3), .sn(h$r2, 3)),
         0.01, table = tb, given = c(sprintf("Model 1: ŷ = %s + %s x", .sn(h$b0, 3), .sn(h$b1, 3)), sprintf("Model 2: ŷ = %s + %s x", .sn(b0v), .sn(b1v)))),
    .num("Find S.E for Model 1 (the least-squares line), √(SSE / (n − 2)).", h$se,
         sprintf("SSE = %s, S.E = %s.", .sn(h$sse, 3), .sn(h$se, 3)), 0.02, table = tb,
         given = sprintf("Model 1: ŷ = %s + %s x", .sn(h$b0, 4), .sn(h$b1, 4))),
    .num("Find S.E for Model 2.", v$se,
         sprintf("SSE = %s, S.E = %s. Smaller S.E means closer predictions.", .sn(v$sse, 3), .sn(v$se, 3)), 0.03, table = tb,
         given = sprintf("Model 2: ŷ = %s + %s x", .sn(b0v, 3), .sn(b1v, 3))),
    .mc("Which line fits the points more accurately?", "Model 1", "Model 2",
        sprintf("Model 1 has R² %s and S.E %s. Model 2 has R² %s and S.E %s.", .sn(h$r2, 3), .sn(h$se, 3), .sn(v$r2, 3), .sn(v$se, 3)),
        table = tb),
    .mc(sprintf("Model 1 has R² = %s and S.E = %s. Model 2 has R² = %s and S.E = %s. Which is better?", .sn(r2a), .sn(sea, 1), .sn(r2b), .sn(seb, 1)),
        better, setdiff(c("Model 1", "Model 2"), better),
        sprintf("The rule is lower S.E: predictions are closer to the actual values. Here %s has S.E %s.", better, .sn(min(sea, seb), 1))),
    .rk(sprintf("anova(model1, model2) tests x2. SSE falls from %s to %s and F = %s on (1, 2) df. F_critical = %s. Reject or keep H0 (x2 adds nothing)?",
                .sn(an$sse1, 3), .sn(an$sse2, 3), .sn(an$F, 2), .sn(an$fc, 2)),
        an$F, an$fc,
        sprintf("F = %s %s %s, so %s: x2 %s.", .sn(an$F, 2), if (an$F > an$fc) ">" else "<", .sn(an$fc, 2), .dec(an$F, an$fc),
                if (an$F > an$fc) "improves the model" else "does not improve the model"),
        table = data.frame(x1 = an$x1, x2 = an$x2, y = an$y))
  )
}

.beyond_cache <- new.env(parent = emptyenv())
bank_beyond <- function(lab) {
  d <- lab$stable
  vif <- lab$diagnostics$mlr$vif
  hi <- names(which.max(vif))
  p <- sample(PREDICTORS, 1)
  pm <- stats::lm(stats::reformulate(c(p, sprintf("I(%s^2)", p)), "Response_Time"), d)
  pc <- summary(pm)$coefficients[3, ]; tcp <- stats::qt(0.975, pm$df.residual)
  mt <- lab$extrap$monitor$metrics
  mt <- mt[is.finite(mt$mape), ]
  pair <- mt[sample(nrow(mt), 2), ]
  while (abs(diff(pair$mape)) < 1) pair <- mt[sample(nrow(mt), 2), ]
  win <- pair$label[which.min(pair$mape)]
  nres <- 9; res <- sort(round(stats::runif(nres, 0.5, 9), 1))
  al <- sample(c(0.1, 0.2, 0.3), 1); kk <- ceiling((nres + 1) * (1 - al))
  res_shuf <- sample(res)
  g <- stats::glm(Saturated ~ I(Packet_Rate / 1000), stats::binomial, lab$runs)
  g0 <- round(stats::coef(g)[[1]], 2); g1 <- round(stats::coef(g)[[2]], 3)
  pr <- sample(c(10, 15, 20, 25), 1)
  psat <- 1 / (1 + exp(-(g0 + g1 * pr)))
  sp <- .study_lasso(lab)
  cf <- sp$fits$lasso$coef_min
  want_big <- sample(c(TRUE, FALSE), 1)
  pick <- names(cf)[if (want_big) which.max(abs(cf)) else which.min(abs(cf))]
  list(
    .mc("Which predictor has the highest VIF (strongest multicollinearity)?", hi, setdiff(PREDICTORS, hi),
        sprintf("VIFs: %s. Above 5 or 10 is a warning.", paste(sprintf("%s %s", names(vif), .sn(vif, 1)), collapse = ", "))),
    .rk(sprintf("Add a squared term for %s. Its t = %s and t_critical = %s (df = %d). Reject or keep H0: the squared term is 0?",
                p, .sn(pc[["t value"]], 2), .sn(tcp, 3), pm$df.residual),
        pc[["t value"]], tcp,
        sprintf("|t| = %s %s %s, so %s: the curve %s.", .sn(abs(pc[["t value"]]), 2), if (abs(pc[["t value"]]) > tcp) ">" else "<", .sn(tcp, 3),
                .dec(pc[["t value"]], tcp), if (abs(pc[["t value"]]) > tcp) "is real" else "is not supported")),
    .mc(sprintf("Stress test: train below CPU %s%%, test on heavier load. Which has the lower MAPE?", .sn(lab$extrap$monitor$cpu_cut, 0)),
        win, setdiff(pair$label, win),
        sprintf("MAPE: %s.", paste(sprintf("%s %s%%", pair$label, .sn(pair$mape, 1)), collapse = "; "))),
    .num(sprintf("Split conformal. Absolute calibration residuals: %s. For a %d%% interval, find q, the k-th smallest with k = ⌈(n + 1)(1 − α)⌉.",
                 paste(res_shuf, collapse = ", "), round(100 * (1 - al))), res[kk],
         sprintf("n = %d, α = %s, so k = %d and q = %s. The interval is prediction ± q.", nres, al, kk, res[kk]), 0.01),
    .num(sprintf("Logistic: logit P(saturated) = %s + %s × (packet rate in thousands). Find P(saturated) at %d thousand pkt/s.", g0, g1, pr), psat,
         sprintf("logit = %s, P = 1 / (1 + e^(−logit)) = %s. Odds ratio per 1000 pkt/s = e^%s = %s.", .sn(g0 + g1 * pr, 3), .sn(psat, 3), g1, .sn(exp(g1), 3)),
         0.01, hint = "Three decimals."),
    .mc(sprintf("Lasso on standardised predictors (lambda.min). Which input has the %s coefficient in size?", if (want_big) "largest" else "smallest"),
        pick, setdiff(PREDICTORS, pick),
        sprintf("Lasso coefficients: %s. Lasso shrinks weak inputs towards 0.", paste(sprintf("%s %s", names(cf), .sn(cf, 3)), collapse = ", ")))
  )
}

.study_lasso <- function(lab) {
  key <- paste(nrow(lab$stable), sum(lab$stable$Response_Time))
  if (!identical(.beyond_cache$key, key)) {
    .beyond_cache$value <- shrinkage_paths(lab$stable)
    .beyond_cache$key <- key
  }
  .beyond_cache$value
}

study_lab <- function() {
  if (!is.null(.beyond_cache$lab)) return(.beyond_cache$lab)
  g <- get0("lab", envir = globalenv(), inherits = FALSE)
  if (is.null(g)) {
    for (p in c("artifacts/lab.rds", "../../artifacts/lab.rds")) if (file.exists(p)) { g <- readRDS(p); break }
  }
  .beyond_cache$lab <- g
  g
}

study_make <- function(quest, lab = study_lab(), seed = 1) {
  quest <- match.arg(quest, study_quests()$id)
  qs <- with_seed(seed, switch(quest, s1 = bank_s1(lab), s2 = bank_s2(lab), s3 = bank_s3(lab), s4 = bank_s4(lab),
                               s5 = bank_s5(lab), s6 = bank_s6(lab), revision = bank_revision(lab), beyond = bank_beyond(lab)))
  for (i in seq_along(qs)) {
    qs[[i]]$id <- sprintf("%s-%d-%d", quest, seed, i)
    qs[[i]]$quest <- quest; qs[[i]]$seed <- seed; qs[[i]]$index <- i
  }
  qs
}

study_question <- function(quest, seed = 1, type = NULL, lab = NULL) {
  qs <- study_make(quest, if (is.null(lab)) study_lab() else lab, seed)
  if (!is.null(type)) {
    type <- match.arg(type, c("mc", "numeric", "reject_keep"))
    qs <- Filter(function(q) q$type == type, qs)
    if (!length(qs)) stop(sprintf("Quest %s has no %s question.", quest, type))
  }
  qs[[(as.integer(seed) %% length(qs)) + 1L]]
}

study_rebuild <- function(quest, seed, index, lab = study_lab()) {
  qs <- study_make(quest, lab, seed)
  if (index <= length(qs)) qs[[index]] else NULL
}

study_answer_text <- function(q) {
  switch(q$type,
         numeric = paste(.sn(q$answer, 3), q$unit) |> trimws(),
         reject_keep = if (q$answer == "reject") "Reject H0" else "Keep H0",
         mc = names(q$choices)[match(q$answer, q$choices)])
}

study_check <- function(q, response) {
  if (q$type == "numeric") {
    r <- suppressWarnings(as.numeric(response))
    if (length(r) != 1 || !is.finite(r)) return(list(valid = FALSE, correct = FALSE, answer_text = study_answer_text(q)))
    return(list(valid = TRUE, correct = abs(r - q$answer) <= q$tol + 1e-9, answer_text = study_answer_text(q)))
  }
  ok <- length(response) == 1 && !is.na(response) && nzchar(response)
  list(valid = ok, correct = ok && identical(as.character(response), q$answer), answer_text = study_answer_text(q))
}

study_speed_card <- function() {
  if (sample(c(TRUE, FALSE), 1)) {
    df <- sample(c(1:10, 15, 20, 30, 60, 120), 1); crit <- round(stats::qt(0.975, df), 3)
    ratio <- if (stats::runif(1) < 0.5) stats::runif(1, 0.25, 0.8) else stats::runif(1, 1.25, 3)
    stat <- round(crit * ratio * sample(c(-1, 1), 1), 2)
    list(kind = "t", stat = stat, crit = crit, df = df, label = "t", crit_label = "t_critical",
         detail = sprintf("df = %d", df), answer = if (abs(stat) > crit) "reject" else "keep")
  } else {
    k <- sample(1:4, 1); df <- sample(c(1:10, 15, 20, 30, 60), 1); crit <- round(stats::qf(0.95, k, df), 2)
    ratio <- if (stats::runif(1) < 0.5) stats::runif(1, 0.25, 0.8) else stats::runif(1, 1.25, 3)
    stat <- round(crit * ratio, 2)
    list(kind = "F", stat = stat, crit = crit, df = df, label = "F", crit_label = "F_critical",
         detail = sprintf("k = %d, df = %d", k, df), answer = if (stat > crit) "reject" else "keep")
  }
}

study_model_round <- function(lab, k = 4) {
  mt <- lab$extrap$monitor$metrics
  mt <- mt[is.finite(mt$mape), ]
  repeat {
    s <- mt[sample(nrow(mt), min(k, nrow(mt))), ]
    if (length(unique(round(s$mape, 1))) == nrow(s)) break
  }
  list(label = s$label, mape = s$mape, winner = which.min(s$mape))
}

study_knee_score <- function(guess, knee, ci) {
  inside <- guess >= ci[1] && guess <= ci[2]
  d <- if (inside) 0 else min(abs(guess - ci))
  list(inside = inside, dist = abs(guess - knee), score = if (inside) 100 else max(0, round(100 - 10 * d)))
}

study_streak_mult <- function(streak) {
  if (streak >= 8) 2.5 else if (streak >= 5) 2 else if (streak >= 3) 1.5 else 1
}
study_streak_bonus <- function(streak) round(10 * (study_streak_mult(streak) - 1))

study_xp_award <- function(correct, streak) {
  if (!isTRUE(correct)) return(list(base = 0, bonus = 0, total = 0, mult = 1))
  m <- study_streak_mult(streak)
  list(base = 10, bonus = study_streak_bonus(streak), total = round(10 * m), mult = m)
}

STUDY_LEVELS <- data.frame(name = c("Cold", "Warm", "Simmer", "Boil", "Full steam"), at = c(0, 80, 200, 380, 600),
                           stringsAsFactors = FALSE)
study_level <- function(xp) {
  i <- max(which(STUDY_LEVELS$at <= xp))
  last <- i == nrow(STUDY_LEVELS)
  nxt <- if (last) NA_real_ else STUDY_LEVELS$at[i + 1]
  list(index = i, name = STUDY_LEVELS$name[i], at = STUDY_LEVELS$at[i], next_at = nxt,
       next_name = if (last) NA_character_ else STUDY_LEVELS$name[i + 1],
       pct = if (last) 100 else 100 * (xp - STUDY_LEVELS$at[i]) / (nxt - STUDY_LEVELS$at[i]),
       to_go = if (last) 0 else nxt - xp)
}

study_stars <- function(best, total) {
  if (!is.finite(total) || total <= 0) return(0L)
  p <- best / total
  if (p >= 1) 3L else if (p >= 0.8) 2L else if (p >= 0.5) 1L else 0L
}

DAILY_GOAL <- 10L

study_state_new <- function() {
  list(v = 2, xp = 0, best_streak = 0, correct = 0, wrong = 0, h0_correct = 0,
       quests = list(), games = list(knee_best = NA_real_, knee_hits = 0, speed_best = 0, model_wins = 0, model_plays = 0),
       daily = list(date = "", correct = 0), days = 0, last_day = "", cards = list(), sim = 0, review = list(), badges = character())
}

.num1 <- function(x, d = 0) if (is.null(x) || length(x) != 1 || !is.finite(suppressWarnings(as.numeric(x)))) d else as.numeric(x)

study_state_normalize <- function(x) {
  s <- study_state_new()
  if (!is.list(x)) return(s)
  for (k in c("xp", "best_streak", "correct", "wrong", "h0_correct")) s[[k]] <- .num1(x[[k]], 0)
  g <- x$games %||% list()
  s$games <- list(knee_best = .num1(g$knee_best, NA_real_), knee_hits = .num1(g$knee_hits), speed_best = .num1(g$speed_best),
                  model_wins = .num1(g$model_wins), model_plays = .num1(g$model_plays))
  s$daily <- list(date = as.character(x$daily$date %||% ""), correct = .num1(x$daily$correct))
  s$sim <- max(0, .num1(x$sim))
  if (is.list(x$cards) && length(names(x$cards))) {
    for (k in names(x$cards)) {
      cd <- x$cards[[k]]
      if (grepl("^[a-z0-9]+#[0-9]+$", k) && is.list(cd))
        s$cards[[k]] <- list(box = min(5, max(1, .num1(cd$box, 1))), due = as.character(cd$due %||% ""))
    }
  }
  s$days <- .num1(x$days); s$last_day <- as.character(x$last_day %||% "")
  qs <- x$quests
  if (is.list(qs) && length(names(qs))) {
    for (id in intersect(names(qs), study_quests()$id)) {
      q <- qs[[id]]
      s$quests[[id]] <- list(best = .num1(q$best), total = .num1(q$total), runs = .num1(q$runs), completed = isTRUE(q$completed))
    }
  }
  rv <- x$review
  if (is.list(rv)) {
    for (r in rv) {
      if (is.list(r) && !is.null(r$quest) && r$quest %in% study_quests()$id)
        s$review[[length(s$review) + 1]] <- list(quest = as.character(r$quest), seed = .num1(r$seed), index = .num1(r$index, 1))
    }
    s$review <- utils::head(s$review, 30)
  }
  s$badges <- as.character(unlist(x$badges))
  s
}

study_state_json <- function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
study_state_parse <- function(json) {
  x <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) NULL)
  study_state_normalize(x)
}

study_today <- function() format(Sys.Date(), "%Y-%m-%d")

STUDY_BOX_DAYS <- c(0, 1, 3, 7, 14)
study_card_key <- function(q) paste0(q$quest, "#", q$index)
study_today_eff <- function(s, today = study_today()) format(as.Date(today) + s$sim, "%Y-%m-%d")
study_card_update <- function(s, q, correct, today = study_today()) {
  k <- study_card_key(q)
  box <- s$cards[[k]]$box %||% 1
  box <- if (correct) min(5, box + 1) else 1
  s$cards[[k]] <- list(box = box, due = format(as.Date(today) + STUDY_BOX_DAYS[box], "%Y-%m-%d"))
  s
}
study_due_cards <- function(s, today = study_today()) {
  if (!length(s$cards)) return(character())
  d <- data.frame(key = names(s$cards), due = vapply(s$cards, function(c) c$due, ""),
                  box = vapply(s$cards, function(c) c$box, 0), stringsAsFactors = FALSE)
  d <- d[nzchar(d$due) & d$due <= today, , drop = FALSE]
  d$key[order(d$due, d$box)]
}
study_card_boxes <- function(s) {
  b <- vapply(s$cards, function(c) c$box, 0)
  vapply(1:5, function(i) sum(b == i), 0)
}

study_record_answer <- function(s, q, correct, streak, today = study_today()) {
  aw <- study_xp_award(correct, streak)
  s$xp <- s$xp + aw$total
  s <- study_card_update(s, q, correct, study_today_eff(s, today))
  if (s$daily$date != today) s$daily <- list(date = today, correct = 0)
  s <- study_touch_day(s, today)
  key <- function(r) paste(r$quest, r$seed, r$index)
  qk <- paste(q$quest, q$seed, q$index)
  if (correct) {
    s$correct <- s$correct + 1; s$daily$correct <- s$daily$correct + 1
    if (q$type == "reject_keep") s$h0_correct <- s$h0_correct + 1
    s$best_streak <- max(s$best_streak, streak)
    s$review <- Filter(function(r) key(r) != qk, s$review)
  } else {
    s$wrong <- s$wrong + 1
    if (!any(vapply(s$review, function(r) key(r) == qk, logical(1))))
      s$review <- utils::head(c(list(list(quest = q$quest, seed = q$seed, index = q$index)), s$review), 30)
  }
  list(state = s, award = aw)
}

study_touch_day <- function(s, today = study_today()) {
  if (identical(s$last_day, today)) return(s)
  gap <- if (nzchar(s$last_day)) as.numeric(as.Date(today) - as.Date(s$last_day)) else Inf
  s$days <- if (gap <= 2) s$days + 1 else 1
  s$last_day <- today
  s
}

study_finish_quest <- function(s, quest, n_correct, n_total) {
  q <- s$quests[[quest]] %||% list(best = 0, total = 0, runs = 0, completed = FALSE)
  if (q$total == 0 || n_correct / n_total >= q$best / q$total) { q$best <- n_correct; q$total <- n_total }
  q$runs <- q$runs + 1; q$completed <- TRUE
  s$quests[[quest]] <- q
  s
}

study_quest_stars <- function(s, quest) {
  q <- s$quests[[quest]]
  if (is.null(q)) 0L else study_stars(q$best, q$total)
}

study_badge_defs <- function() {
  data.frame(
    id = c("first_sip", "matrix_maker", "reject_h0", "knee_hunter", "perfect_quest", "on_a_roll", "quick_draw",
           "model_whisperer", "whole_course", "full_steam"),
    name = c("First sip", "Matrix maker", "Reject H0", "Knee hunter", "Perfect quest", "On a roll", "Quick draw",
             "Model whisperer", "Whole course", "Full steam"),
    how = c("Answer one question correctly.", "Finish Matrix OLS with at least 80%.", "Get 5 reject or keep calls right.",
            "Land a guess inside the knee's 95% CI.", "Get every question in a quest right.", "Reach a streak of 5.",
            "Score 100 in the speed round.", "Pick the winning model 3 times.", "Finish all eight quests.",
            "Reach the top level."),
    stringsAsFactors = FALSE)
}

study_earned <- function(s) {
  qs <- s$quests
  pct <- function(id) { q <- qs[[id]]; if (is.null(q) || q$total == 0) 0 else 100 * q$best / q$total }
  ids <- study_quests()$id
  c(if (s$correct >= 1) "first_sip",
    if (pct("s4") >= 80) "matrix_maker",
    if (s$h0_correct >= 5) "reject_h0",
    if (s$games$knee_hits >= 1) "knee_hunter",
    if (any(vapply(ids, function(i) pct(i) >= 100, logical(1)))) "perfect_quest",
    if (s$best_streak >= 5) "on_a_roll",
    if (s$games$speed_best >= 100) "quick_draw",
    if (s$games$model_wins >= 3) "model_whisperer",
    if (all(vapply(ids, function(i) isTRUE(qs[[i]]$completed), logical(1)))) "whole_course",
    if (study_level(s$xp)$index >= nrow(STUDY_LEVELS)) "full_steam")
}

study_award_badges <- function(s) {
  e <- study_earned(s)
  new <- setdiff(e, s$badges)
  s$badges <- union(s$badges, e)
  list(state = s, new = new)
}

if (!exists("%||%", mode = "function")) `%||%` <- function(a, b) if (is.null(a)) b else a
