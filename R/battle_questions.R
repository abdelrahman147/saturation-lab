bq_fmt <- function(x, d = 2) {
  s <- format(round(x, d), nsmall = d, trim = TRUE, scientific = FALSE)
  sub("^-0(\\.0+)?$", "0\\1", s)
}

bq_pack <- function(key, topic, text, right, wrong, explain = "", value = NA_real_, args = list()) {
  wrong <- unique(wrong[!is.na(wrong) & wrong != right])
  if (length(wrong) < 3) stop("bq_pack: fewer than 3 distinct distractors for ", key)
  ch <- sample(c(right, wrong[1:3]))
  list(key = key, topic = topic, text = text, choices = ch, correct = match(right, ch),
       explain = explain, value = value, args = args)
}

bq_num <- function(key, topic, text, value, wrong = numeric(), digits = 2, explain = "", args = list()) {
  right <- bq_fmt(value, digits)
  step <- 10^-digits
  pool <- c(wrong, value * c(0.5, 2, 1.5, 0.75, 1.25, 3), value + step * c(1, -1, 2, -2, 3, 5, 10))
  wr <- vapply(pool, bq_fmt, "", d = digits)
  bq_pack(key, topic, text, right, wr, explain, value, args)
}

bq_decision <- function(key, topic, text, stat, crit, label, explain = "", args = list()) {
  rej <- stat > crit
  mk <- function(r, big) sprintf("%s H0: %s is %s than %s", if (r) "Reject" else "Keep", label,
                                 if (big) "bigger" else "smaller", if (label == "F") "F_critical" else "t_critical")
  bq_pack(key, topic, text, mk(rej, rej), c(mk(!rej, !rej), mk(rej, !rej), mk(!rej, rej)),
          explain, as.numeric(rej), args)
}

bq_fit <- function(x, y) {
  n <- length(x); xb <- mean(x); yb <- mean(y)
  sxx <- sum((x - xb)^2); sxy <- sum((x - xb) * (y - yb))
  b1 <- sxy / sxx; b0 <- yb - b1 * xb
  sse <- sum((y - (b0 + b1 * x))^2); sst <- sum((y - yb)^2)
  se <- sqrt(sse / (n - 2)); seb1 <- se / sqrt(sxx)
  list(x = x, y = y, n = n, xb = xb, yb = yb, sxx = sxx, sxy = sxy, b0 = b0, b1 = b1,
       sse = sse, sst = sst, ssr = sst - sse, r2 = 1 - sse / sst, se = se, seb1 = seb1, t = b1 / seb1)
}

bq_xy <- function() {
  repeat {
    n <- sample(5:6, 1); x <- sort(sample(1:9, n))
    y <- sample(0:3, 1) + sample(c(-2, -1, 1, 2, 3), 1) * x + sample(-2:2, n, TRUE)
    y <- y - min(y) + sample(1:3, 1)
    d <- bq_fit(x, y)
    if (d$sse >= 0.5 && d$r2 >= 0.6 && d$b1 != 0) return(d)
  }
}
bq_data <- function(d) sprintf("x = %s\ny = %s", paste(d$x, collapse = ", "), paste(d$y, collapse = ", "))
bq_args <- function(d) list(x = d$x, y = d$y)
bq_ctx <- function() {
  ctx <- list(list(x = "open connections (hundreds)", y = "response time (ms)"),
              list(x = "packet rate (kpps)", y = "server load (%)"),
              list(x = "attacker bots (tens)", y = "failed logins per hour"),
              list(x = "firewall rules checked", y = "latency (ms)"))
  ctx[[sample(length(ctx), 1)]]
}
bq_head <- function(d, extra = "") {
  c0 <- bq_ctx()
  sprintf("A security monitor records x = %s and y = %s.\n%s%s", c0$x, c0$y, bq_data(d), extra)
}

bq_slope <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("slope", "Coefficients", paste0(bq_head(d), "\nWhat is the slope b1?"), d$b1,
         c(d$b0, d$sxx / d$sxy, d$sxy / d$n, d$sxy), 2,
         "b1 = sum[(x - xbar)(y - ybar)] / sum[(x - xbar)^2].", bq_args(d))
}
bq_intercept <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("intercept", "Coefficients", paste0(bq_head(d), "\nWhat is the intercept b0?"), d$b0,
         c(d$b1, d$yb, -d$b0, d$xb - d$b1 * d$yb), 2,
         "b0 = ybar - b1 * xbar.", bq_args(d))
}
bq_predict <- function(lab = NULL) {
  d <- bq_xy(); x0 <- max(d$x) + sample(1:3, 1)
  bq_num("predict", "Coefficients", paste0(bq_head(d), sprintf("\nPredict y at x = %d.", x0)), d$b0 + d$b1 * x0,
         c(d$b1 * x0, d$b0 + d$b1, d$yb + d$b1, d$b0 - d$b1 * x0), 2,
         "y-hat = b0 + b1 * x.", c(bq_args(d), list(x0 = x0)))
}
bq_sse <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("sse", "Sums of squares", paste0(bq_head(d), "\nFit the line. What is SSE, the sum of squared errors?"), d$sse,
         c(d$ssr, d$sst, d$sse / (d$n - 2), sqrt(d$sse)), 2, "SSE = sum(y - y-hat)^2, the unexplained variation.", bq_args(d))
}
bq_sst <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("sst", "Sums of squares", paste0(bq_head(d), "\nWhat is SST, the total variation around the mean?"), d$sst,
         c(d$ssr, d$sse, d$sst / d$n, d$sst / (d$n - 1)), 2, "SST = sum(y - ybar)^2 = SSR + SSE.", bq_args(d))
}
bq_ssr <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("ssr", "Sums of squares", paste0(bq_head(d), "\nWhat is SSR, the variation the line explains?"), d$ssr,
         c(d$sse, d$sst, d$ssr / d$n, d$sst + d$sse), 2, "SSR = SST - SSE = sum(y-hat - ybar)^2.", bq_args(d))
}
bq_r2 <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("r2", "Sums of squares", paste0(bq_head(d), "\nWhat is R squared?"), d$r2,
         c(1 - d$r2, d$ssr / d$sse, sqrt(d$r2), d$sse / d$sst), 3, "R^2 = SSR / SST.", bq_args(d))
}
bq_se <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("se", "Standard errors", paste0(bq_head(d), "\nWhat is the standard error of the regression, SE?"), d$se,
         c(d$sse / (d$n - 2), sqrt(d$sse / d$n), sqrt(d$sse / (d$n - 1)), sqrt(d$sse)), 3,
         "SE = sqrt(SSE / (n - 2)): two parameters are estimated.", bq_args(d))
}
bq_seb1 <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("seb1", "Standard errors", paste0(bq_head(d), "\nWhat is SE(b1)?"), d$seb1,
         c(d$se, d$se / d$sxx, d$se * sqrt(d$sxx), d$se / sqrt(d$n)), 3, "SE(b1) = SE / sqrt(sum[(x - xbar)^2]).", bq_args(d))
}
bq_tstat <- function(lab = NULL) {
  d <- bq_xy()
  bq_num("tstat", "Hypothesis tests", paste0(bq_head(d), "\nTest H0: beta1 = 0. What is the t statistic?"), d$t,
         c(d$b1 * d$seb1, d$seb1 / d$b1, d$b1 / d$se, d$t^2), 2, "t = b1 / SE(b1).", bq_args(d))
}
bq_interpret <- function(lab = NULL) {
  d <- bq_xy(); c0 <- bq_ctx(); b <- bq_fmt(d$b1, 2)
  dir <- if (d$b1 > 0) "rises" else "falls"
  bq_pack("interpret", "Coefficients",
          sprintf("A line is fitted: y-hat = %s %s %s x.\nx = %s, y = %s.\nWhat does the slope say?",
                  bq_fmt(d$b0, 2), if (d$b1 >= 0) "+" else "-", bq_fmt(abs(d$b1), 2), c0$x, c0$y),
          sprintf("Each one-unit increase in x goes with y %s by %s on average", dir, bq_fmt(abs(d$b1), 2)),
          c(sprintf("y equals %s when x is zero", b),
            sprintf("%s%% of the variation in y is explained by x", bq_fmt(abs(d$b1) * 100, 0)),
            sprintf("Each one-unit increase in y goes with x %s by %s", dir, bq_fmt(abs(d$b1), 2))),
          "The slope is the average change in y per unit of x. The intercept is the value at x = 0.", d$b1, bq_args(d))
}

bq_tcrit <- function(lab = NULL) {
  n <- sample(6:30, 1); a <- sample(c(0.05, 0.01), 1)
  v <- qt(1 - a / 2, n - 2)
  bq_num("tcrit", "Hypothesis tests",
         sprintf("Simple regression, n = %d, two-sided test at alpha = %s.\nWhat is t_critical (df = n - 2)?", n, a), v,
         c(qt(1 - a / 2, n), qt(1 - a, n - 2), qt(1 - a / 2, n - 1), qnorm(1 - a / 2)), 3,
         "t_critical = qt(1 - alpha/2, n - 2).", list(n = n, alpha = a))
}
bq_tdecision <- function(lab = NULL) {
  n <- sample(6:25, 1); tc <- qt(0.975, n - 2)
  tv <- round(tc * sample(c(0.35, 0.6, 0.8, 1.25, 1.6, 2.3), 1), 2) * sample(c(-1, 1), 1)
  bq_decision("tdecision", "Hypothesis tests",
              sprintf("H0: beta1 = 0 vs H1: beta1 != 0, alpha = 0.05, n = %d.\nt = %s and t_critical = %s.\nDecision?",
                      n, bq_fmt(tv, 2), bq_fmt(tc, 3)),
              abs(tv), tc, "|t|", "Compare |t| with t_critical: bigger means reject H0.", list(t = tv, n = n))
}
bq_fstat <- function(lab = NULL) {
  k <- sample(1:3, 1); n <- sample((k + 6):(k + 25), 1)
  ssr <- sample(20:300, 1); sse <- sample(10:100, 1)
  v <- (ssr / k) / (sse / (n - k - 1))
  bq_num("fstat", "F test",
         sprintf("A regression with k = %d predictors and n = %d has SSR = %d and SSE = %d.\nWhat is the F statistic?", k, n, ssr, sse),
         v, c(ssr / sse, (sse / (n - k - 1)) / (ssr / k), (ssr / k) / (sse / n), (ssr / (k + 1)) / (sse / (n - k - 1))), 2,
         "F = (SSR / k) / (SSE / (n - k - 1)).", list(k = k, n = n, ssr = ssr, sse = sse))
}
bq_fcrit <- function(lab = NULL) {
  k <- sample(1:4, 1); n <- sample((k + 6):(k + 30), 1); df2 <- n - k - 1
  bq_num("fcrit", "F test",
         sprintf("A regression with k = %d predictors and n = %d. What is F_critical at alpha = 0.05 (df1 = k, df2 = n - k - 1)?", k, n),
         qf(0.95, k, df2), c(qf(0.95, df2, k), qf(0.975, k, df2), qf(0.95, k, n), qf(0.95, k + 1, df2)), 2,
         "F_critical = qf(0.95, k, n - k - 1).", list(k = k, n = n))
}
bq_fdecision <- function(lab = NULL) {
  k <- sample(1:4, 1); n <- sample((k + 8):(k + 30), 1); fc <- qf(0.95, k, n - k - 1)
  fv <- round(fc * sample(c(0.3, 0.7, 0.9, 1.3, 2, 4), 1), 2)
  bq_decision("fdecision", "F test",
              sprintf("Overall F test, k = %d, n = %d, alpha = 0.05.\nF = %s and F_critical = %s.\nDecision?", k, n, bq_fmt(fv, 2), bq_fmt(fc, 2)),
              fv, fc, "F", "Reject H0 (all slopes zero) when F is bigger than F_critical.", list(f = fv, k = k, n = n))
}
bq_dfres <- function(lab = NULL) {
  k <- sample(1:5, 1); n <- sample(20:60, 1)
  bq_num("dfres", "F test", sprintf("A multiple regression has n = %d observations and k = %d predictors plus an intercept.\nHow many residual degrees of freedom?", n, k),
         n - k - 1, c(n - k, n - 1, n - 2, k), 0, "df = n - k - 1: every estimated coefficient costs one.", list(n = n, k = k))
}
bq_ci <- function(lab = NULL) {
  n <- sample(8:20, 1); b <- round(runif(1, 0.8, 4), 2); s <- round(runif(1, 0.15, 0.9), 2)
  tc <- qt(0.975, n - 2); iv <- function(h) sprintf("(%s, %s)", bq_fmt(b - h, 2), bq_fmt(b + h, 2))
  bq_pack("ci", "Hypothesis tests",
          sprintf("b1 = %s, SE(b1) = %s, n = %d.\nWhich is the 95%% confidence interval for beta1?", bq_fmt(b, 2), bq_fmt(s, 2), n),
          iv(tc * s), c(iv(1.96 * s), iv(s), iv(2 * tc * s), iv(qt(0.975, n) * s * 1.5)),
          "CI = b1 +/- t_critical * SE(b1), with t_critical on n - 2 df.", tc * s, list(b = b, s = s, n = n))
}
bq_cidecision <- function(lab = NULL) {
  b <- round(runif(1, 0.5, 3), 2); h <- round(runif(1, 0.3, 4), 2); lo <- b - h; hi <- b + h
  inside <- lo <= 0 && hi >= 0
  mk <- function(r, inn) sprintf("%s H0: 0 is %s the interval", if (r) "Reject" else "Keep", if (inn) "inside" else "outside")
  bq_pack("cidecision", "Hypothesis tests",
          sprintf("The 95%% confidence interval for beta1 is (%s, %s).\nTest H0: beta1 = 0 at 5%%.", bq_fmt(lo, 2), bq_fmt(hi, 2)),
          mk(!inside, inside), c(mk(inside, !inside), mk(!inside, !inside), mk(inside, inside)),
          "If the interval excludes 0, reject H0 at the same level.", as.numeric(inside), list(lo = lo, hi = hi))
}
bq_ss_identity <- function(lab = NULL) {
  sst <- sample(60:400, 1); ssr <- sample(20:(sst - 10), 1); sse <- sst - ssr
  ask <- sample(c("SSE", "SSR", "SST"), 1)
  val <- c(SSE = sse, SSR = ssr, SST = sst)[[ask]]
  given <- list(SSE = sse, SSR = ssr, SST = sst); given[[ask]] <- NULL
  bq_num("ss_identity", "Sums of squares",
         sprintf("%s = %d and %s = %d.\nWhat is %s?", names(given)[1], given[[1]], names(given)[2], given[[2]], ask), val,
         c(given[[1]] + given[[2]] + 0, abs(given[[1]] - given[[2]]) + 5, given[[1]] * given[[2]] / 10, val + 10), 0,
         "SST = SSR + SSE.", list(sst = sst, ssr = ssr, sse = sse, ask = ask))
}

bq_matrix <- function(lab = NULL) {
  repeat {
    x <- sort(sample(1:6, 4)); y <- sample(2:12, 4, replace = TRUE)
    X <- cbind(1, x); XtX <- crossprod(X); Xty <- crossprod(X, y)
    if (abs(det(XtX)) > 1e-9) { b <- solve(XtX, Xty); if (b[2] != 0) break }
  }
  bq_num("matrix_b", "Matrix form",
         sprintf("X has a column of ones and x = %s. y = %s.\nX'X = [%d %d; %d %d] and X'Y = [%d; %d].\nUsing b = (X'X)^-1 X'Y, what is the slope b1?",
                 paste(x, collapse = ", "), paste(y, collapse = ", "), XtX[1, 1], XtX[1, 2], XtX[2, 1], XtX[2, 2], Xty[1], Xty[2]),
         b[2], c(b[1], Xty[2] / XtX[2, 2], Xty[2] / XtX[1, 2], b[2] + 1), 2,
         "b = (X'X)^-1 X'Y; the second element is the slope.", list(x = x, y = y))
}
bq_xtx <- function(lab = NULL) {
  x <- sort(sample(1:8, sample(4:5, 1)))
  pos <- sample(c("sx", "sx2"), 1)
  val <- if (pos == "sx") sum(x) else sum(x^2)
  bq_num("xtx", "Matrix form",
         sprintf("X = [1 x] with x = %s.\nIn X'X, what is the %s entry?", paste(x, collapse = ", "),
                 if (pos == "sx") "off-diagonal (row 1, column 2)" else "bottom-right (row 2, column 2)"),
         val, c(if (pos == "sx") sum(x^2) else sum(x), length(x), sum(x)^2, val + 2), 0,
         "X'X = [n, sum x; sum x, sum x^2].", list(x = x, pos = pos))
}
bq_dims <- function(lab = NULL) {
  n <- sample(c(30, 40, 50, 100), 1); k <- sample(2:5, 1)
  d <- function(a, b) sprintf("%d x %d", a, b)
  bq_pack("dims", "Matrix form",
          sprintf("X has n = %d rows and k = %d predictors plus a column of ones.\nWhat are the dimensions of X'X?", n, k),
          d(k + 1, k + 1), c(d(n, k + 1), d(k, k), d(n, n)), "X is n x (k+1), so X'X is (k+1) x (k+1).", k + 1, list(n = n, k = k))
}
bq_adjr2 <- function(lab = NULL) {
  k <- sample(2:4, 1); n <- sample(c(20, 25, 30, 40), 1); r2 <- round(runif(1, 0.55, 0.95), 2)
  v <- 1 - (1 - r2) * (n - 1) / (n - k - 1)
  bq_num("adjr2", "Model fit", sprintf("R squared = %s with n = %d and k = %d predictors.\nWhat is adjusted R squared?", bq_fmt(r2, 2), n, k), v,
         c(r2, 1 - (1 - r2) * (n - 1) / n, 1 - (1 - r2) * (n - 1) / (n - k), 1 - (1 - r2) * n / (n - k - 1)), 3,
         "Adj R^2 = 1 - (1 - R^2)(n - 1)/(n - k - 1).", list(r2 = r2, n = n, k = k))
}
bq_vif <- function(lab = NULL) {
  r2 <- sample(c(0.5, 0.8, 0.9, 0.95, 0.75), 1); v <- 1 / (1 - r2)
  bq_num("vif", "Diagnostics", sprintf("Regressing one predictor on the others gives R squared = %s.\nWhat is its VIF?", r2), v,
         c(1 / r2, 1 - r2, r2 / (1 - r2), 1 / (1 - r2^2)), 1, "VIF = 1 / (1 - R_j^2); above 10 is a worry.", list(r2 = r2))
}
bq_aic <- function(lab = NULL) {
  a <- round(runif(1, 180, 320), 1); b <- round(a + sample(c(-1, 1), 1) * runif(1, 4, 40), 1)
  lowA <- a < b; mk <- function(m, low) sprintf("Model %s (%s AIC)", m, if (low) "lower" else "higher")
  bq_pack("aic", "Model selection", sprintf("Model A has AIC = %s. Model B has AIC = %s, fitted to the same data.\nWhich do you prefer?", bq_fmt(a, 1), bq_fmt(b, 1)),
          mk(if (lowA) "A" else "B", TRUE), c(mk(if (lowA) "B" else "A", FALSE), mk(if (lowA) "A" else "B", FALSE), mk(if (lowA) "B" else "A", TRUE)),
          "Smaller AIC is better: it rewards fit and charges for parameters.", as.numeric(lowA), list(a = a, b = b))
}
bq_logit_or <- function(lab = NULL) {
  b <- round(log(sample(c(1.5, 2, 3, 4, 0.5), 1)), 2); v <- exp(b)
  bq_num("logit_or", "Logistic regression", sprintf("A logistic model gives b = %s for a predictor.\nWhat is the odds ratio for a one-unit increase?", bq_fmt(b, 2)), v,
         c(b, 1 / v, v / (1 + v), -b), 2, "Odds ratio = exp(b).", list(b = b))
}
bq_logit_p <- function(lab = NULL) {
  b0 <- sample(-4:-1, 1); b1 <- sample(c(1, 1.5, 2), 1); x <- sample(1:4, 1)
  eta <- b0 + b1 * x; v <- plogis(eta)
  bq_num("logit_p", "Logistic regression",
         sprintf("logit(p) = %s + %s x. For x = %d, what is the probability p of an attack?", b0, b1, x), v,
         c(1 - v, exp(eta), eta, 1 / (1 + exp(eta + 1))), 2, "p = 1 / (1 + exp(-(b0 + b1 x))).", list(b0 = b0, b1 = b1, x = x))
}

bq_concept <- function(key, topic, pool) function(lab = NULL) {
  p <- pool[[sample(length(pool), 1)]]
  bq_pack(key, topic, p[[1]], p[[2]], p[[3]], if (length(p) >= 4) p[[4]] else "")
}
bq_assume <- bq_concept("assumptions", "Diagnostics", list(
  list("The residuals fan out as the fitted values grow.\nWhich assumption is violated?", "Constant variance (homoscedasticity)",
       c("Normality of x", "No multicollinearity", "Linearity of the intercept"), "A funnel shape means unequal variance; try a log transform or robust SEs."),
  list("Residuals follow a long wave in time order, each one close to the last.\nWhich problem is this?", "Autocorrelation",
       c("Multicollinearity", "Heteroscedasticity", "Omitted intercept"), "Check the Durbin-Watson statistic."),
  list("Two predictors have a correlation of 0.98.\nWhat goes wrong?", "Multicollinearity: standard errors inflate",
       c("Residuals become autocorrelated", "R squared must fall", "The intercept is biased"), "VIF flags this."),
  list("The residual plot against fitted values shows a clear U shape.\nWhat does it suggest?", "The linear form is wrong: add a curve term",
       c("The errors are independent", "The variance is constant", "n is too large"), "Curvature: try a polynomial or a log."),
  list("The Durbin-Watson statistic is close to 2. What does it say?", "No sign of autocorrelation",
       c("Strong positive autocorrelation", "Strong negative autocorrelation", "Heteroscedasticity")),
  list("A VIF of 25 for one predictor means:", "Its variance is inflated about 25 times by collinearity",
       c("It explains 25% of y", "It is significant at 25%", "It has 25 outliers")),
  list("The sum of the residuals in a regression with an intercept is always:", "Zero",
       c("Equal to SSE", "Equal to n", "Equal to the mean of y"), "The normal equations force it to zero.")
))
bq_infer <- bq_concept("inference", "Hypothesis tests", list(
  list("The p-value for a slope is 0.003.\nAt alpha = 0.05 what is the decision?", "Reject H0: the predictor is significant",
       c("Keep H0: the predictor is not significant", "The model has no intercept", "Increase alpha to 0.003")),
  list("Why does a 99% interval come out wider than a 95% interval?", "To be more sure it covers the true value, it must be wider",
       c("Because n is smaller", "Because SE is bigger", "Because b1 changes")),
  list("R squared = 0.95, but the F test is not significant.\nWhat is the likely cause?", "Very few observations for the number of predictors",
       c("The slope is exactly zero", "SSE is zero", "Too many observations")),
  list("What does H0 say in the overall F test?", "All slope coefficients are zero",
       c("The intercept is zero", "All residuals are zero", "R squared equals one")),
  list("What happens to R squared when you add a useless predictor?", "It never goes down; adjusted R squared can",
       c("It goes down", "It becomes negative", "It stays exactly the same"))
))
bq_model <- bq_concept("modelling", "Model selection", list(
  list("Lasso shrinks coefficients. What can it do that ridge cannot?", "Set some coefficients exactly to zero",
       c("Remove the intercept", "Fix heteroscedasticity", "Raise R squared")),
  list("Mallows Cp for a good subset model should be:", "Close to p, the number of parameters",
       c("Close to zero", "As large as possible", "Equal to n")),
  list("A response grows very fast near full capacity. Which model suits it?", "A curve or log scale, not a straight line",
       c("A straight line", "No model", "Only ridge")),
  list("A logistic regression predicts:", "The probability of the event (an attack, yes or no)",
       c("The mean response time", "The residual variance", "The sample size")),
  list("Cook's distance for one run is far above the others. It is:", "An influential observation worth checking",
       c("A perfectly typical point", "Proof of multicollinearity", "A sign that R squared is one"))
))

BQ_PREDS <- c("Packet_Rate", "Bandwidth", "Active_Connections", "CPU_Usage")
bq_labfit <- function(lab) {
  f <- stats::lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, data = lab$stable)
  summary(f)$coefficients[BQ_PREDS, , drop = FALSE]
}
bq_lab_t <- function(lab) {
  co <- bq_labfit(lab); tv <- co[, "t value"]
  v <- sample(c("big", "small", "neg"), 1)
  if (v == "big") { ans <- names(which.max(abs(tv))); txt <- "Which indicator has the largest |t|, the strongest evidence?" }
  else if (v == "small") { ans <- names(which.min(abs(tv))); txt <- "Which indicator has the smallest |t|, the weakest evidence?" }
  else { ans <- names(which.min(co[, "Estimate"])); txt <- "Which indicator has the most negative coefficient?" }
  bq_pack("lab_t", "The lab's model",
          paste0("The lab regresses Response_Time on the four indicators (stable runs).\n", txt),
          ans, setdiff(BQ_PREDS, ans), "Read t = estimate / SE from the lab's coefficient table.", NA_real_, list(variant = v))
}
bq_lab_interpret <- function(lab) {
  co <- bq_labfit(lab); pos <- BQ_PREDS[co[, "Estimate"] > 0]; p <- sample(pos, 1); b <- co[p, "Estimate"]
  nm <- gsub("_", " ", p); bb <- bq_fmt(b, 3)
  bq_pack("lab_interpret", "The lab's model",
          sprintf("In the lab's regression the coefficient of %s is %s ms per unit.\nHow do you read it?", nm, bb),
          sprintf("Holding the other indicators fixed, one more unit of %s adds about %s ms to mean response time", nm, bb),
          c(sprintf("Response time is %s ms when %s is zero", bb, nm),
            sprintf("%s%% of the variation in response time is due to %s", bq_fmt(abs(b) * 100, 0), nm),
            sprintf("%s rises by %s for every extra ms of response time", nm, bb)),
          "A multiple-regression coefficient is a partial effect: all else held constant.", b, list(pred = p))
}
bq_lab_models <- function(lab) {
  cr <- lab$classical$criteria
  if (sample(0:1, 1) == 1) {
    ans <- cr$model[which.max(cr$adj_r2)]; txt <- "Which model in the lab's comparison has the highest adjusted R squared?"; col <- "adj_r2"
  } else {
    ans <- cr$model[which.min(cr$loo_rmse)]; txt <- "Which model has the smallest leave-one-out RMSE?"; col <- "loo_rmse"
  }
  bq_pack("lab_models", "The lab's model", txt, ans, setdiff(cr$model, ans)[c(1, 2, 3)],
          "Read lab$classical$criteria.", NA_real_, list(col = col))
}
bq_lab_ftest <- function(lab) {
  ft <- lab$classical$ftests; ft <- ft[is.finite(ft$F), ]; r <- ft[sample(nrow(ft), 1), ]
  fc <- qf(0.95, r$df1, r$df2)
  bq_decision("lab_ftest", "The lab's model",
              sprintf("Lab F test: %s\nF = %s on (%d, %d) df, F_critical = %s.\nDecision at 5%%?", r$question, bq_fmt(r$F, 2), r$df1, r$df2, bq_fmt(fc, 2)),
              r$F, fc, "F", "Reject H0 when F exceeds F_critical.", list(F = r$F, df1 = r$df1, df2 = r$df2))
}
bq_lab_slopes <- function(lab) {
  sl <- lab$classical$slopes; ans <- sl$predictor[which.min(sl$p_difference)]
  bq_pack("lab_slopes", "The lab's model",
          "The lab lets each indicator's slope differ between GET floods and query floods.\nWhich slope differs most (smallest p)?",
          ans, setdiff(sl$predictor, ans), "Read lab$classical$slopes.", NA_real_)
}
bq_lab_rss <- function(lab) {
  r <- lab$classical$rss; v <- 100 * (1 - r[["inter"]] / r[["mlr"]])
  bq_num("lab_rss", "The lab's model",
         sprintf("The lab's linear model has SSE = %s. Adding attack type and its interactions drops SSE to %s.\nWhat share of the SSE is removed (%%)?",
                 format(round(r[["mlr"]]), big.mark = ","), format(round(r[["inter"]]), big.mark = ",")),
         v, c(100 * r[["inter"]] / r[["mlr"]], 100 * (1 - r[["attack"]] / r[["mlr"]]), v / 2, 100 - v / 2), 1,
         "Share removed = 1 - SSE_new / SSE_old.", list(mlr = r[["mlr"]], inter = r[["inter"]]))
}
bq_lab_r2 <- function(lab) {
  cr <- lab$classical$criteria; r2 <- cr$r2[1]
  bq_num("lab_r2", "The lab's model",
         sprintf("The lab's multiple linear regression has R squared = %s.\nWhat percentage of the variation in response time is left unexplained?", bq_fmt(r2, 3)),
         100 * (1 - r2), c(100 * r2, 100 * (1 - r2) / 2, 100 * sqrt(1 - r2), 100 * (1 - r2) * 2), 1, "Unexplained = SSE / SST = 1 - R^2.", list(r2 = r2))
}
bq_lab_knee <- function(lab) {
  if (is.null(.battle_cache$knee)) .battle_cache$knee <- saturation_knee(lab$stable, boot = 0)
  k <- .battle_cache$knee; on_log <- sample(c(FALSE, TRUE), 1)
  v <- if (on_log) k$log$knee else k$ms$knee; o <- if (on_log) k$ms$knee else k$log$knee
  bq_num("lab_knee", "The lab's model",
         sprintf("The lab fits a broken stick of response time on CPU usage (%s scale).\nWhere is the saturation knee, in %% CPU?",
                 if (on_log) "log" else "millisecond"),
         v, c(o, v - 12, v + 10, v - 25), 0, "saturation_knee() finds the CPU level where the slope bends upward.", list(log = on_log))
}
.battle_cache <- new.env()

BQ_GENERATORS <- c(
  slope = bq_slope, intercept = bq_intercept, predict = bq_predict, sse = bq_sse, sst = bq_sst, ssr = bq_ssr,
  r2 = bq_r2, se = bq_se, seb1 = bq_seb1, tstat = bq_tstat, interpret = bq_interpret, tcrit = bq_tcrit,
  tdecision = bq_tdecision, fstat = bq_fstat, fcrit = bq_fcrit, fdecision = bq_fdecision, dfres = bq_dfres,
  ci = bq_ci, cidecision = bq_cidecision, ss_identity = bq_ss_identity, matrix_b = bq_matrix, xtx = bq_xtx,
  dims = bq_dims, adjr2 = bq_adjr2, vif = bq_vif, aic = bq_aic, logit_or = bq_logit_or, logit_p = bq_logit_p,
  assumptions = bq_assume, inference = bq_infer, modelling = bq_model)
BQ_LAB_GENERATORS <- c(lab_t = bq_lab_t, lab_interpret = bq_lab_interpret, lab_models = bq_lab_models,
                       lab_ftest = bq_lab_ftest, lab_slopes = bq_lab_slopes, lab_rss = bq_lab_rss,
                       lab_r2 = bq_lab_r2, lab_knee = bq_lab_knee)

battle_pick_questions <- function(n = 8, lab = NULL) {
  gens <- c(BQ_GENERATORS, if (!is.null(lab)) BQ_LAB_GENERATORS)
  w <- ifelse(names(gens) %in% names(BQ_LAB_GENERATORS), 2.5, 1)
  out <- list()
  while (length(out) < n && length(gens)) {
    i <- sample.int(length(gens), 1, prob = w)
    q <- tryCatch(gens[[i]](lab), error = function(e) NULL)
    gens <- gens[-i]; w <- w[-i]
    if (!is.null(q)) out[[length(out) + 1]] <- q
  }
  out
}

bq_study <- function(lab = NULL) {
  if (!exists("study_question", mode = "function")) stop("no study bank")
  for (i in 1:30) {
    quest <- sample(c("s1", "s2", "s3", "s4", "s5", "s6", "revision", "beyond"), 1)
    q <- tryCatch(study_question(quest, seed = sample.int(1e5, 1), type = "mc", lab = lab), error = function(e) NULL)
    if (is.null(q) || length(q$choices) != 4) next
    labs <- names(q$choices); right <- labs[match(q$answer, q$choices)]
    txt <- q$prompt
    if (length(q$given)) txt <- paste(c(txt, q$given), collapse = "\n")
    if (is.data.frame(q$table) && nrow(q$table) <= 8) {
      txt <- paste(c(txt, utils::capture.output(print(q$table, row.names = FALSE))), collapse = "\n")
    }
    ch <- sample(labs)
    return(list(key = paste0("study_", q$quest), topic = "Study bank", text = txt, choices = ch, correct = match(right, ch),
                explain = q$explain, value = NA_real_, args = list(id = q$id)))
  }
  stop("no mc question")
}
BQ_GENERATORS <- c(BQ_GENERATORS, study_bank = bq_study)
