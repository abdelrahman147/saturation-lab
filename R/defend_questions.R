.dq_seeded <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else suppressWarnings(rm(".Random.seed", envir = globalenv())),
          add = TRUE)
  set.seed(seed)
  force(expr)
}

.dq_n <- function(x, d = 2) {
  vapply(x, function(v) sub("\\.?0+$", "", formatC(round(v, d), format = "f", digits = d)), character(1))
}

.dq_rows <- function(...) {
  v <- list(...)
  paste(vapply(names(v), function(n) paste0(format(n, width = 3), paste(format(v[[n]]), collapse = "  ")), character(1)),
        collapse = "\n")
}

.dq_slr <- function(x, y) {
  n <- length(x)
  sxx <- sum((x - mean(x))^2); sxy <- sum((x - mean(x)) * (y - mean(y)))
  b1 <- sxy / sxx; b0 <- mean(y) - b1 * mean(x)
  yhat <- b0 + b1 * x
  sse <- sum((y - yhat)^2); sst <- sum((y - mean(y))^2); ssr <- sst - sse
  se <- sqrt(sse / (n - 2)); seb1 <- se / sqrt(sxx)
  t <- b1 / seb1; tcrit <- stats::qt(0.975, n - 2)
  list(n = n, sxx = sxx, sxy = sxy, b0 = b0, b1 = b1, yhat = yhat, sse = sse, sst = sst, ssr = ssr,
       r2 = ssr / sst, se = se, seb1 = seb1, t = t, tcrit = tcrit,
       F = ssr / (sse / (n - 2)), Fcrit = stats::qf(0.95, 1, n - 2))
}

.dq_xy <- function(n = 5, cond = function(s) TRUE) {
  for (i in 1:300) {
    x <- seq_len(n)
    sl <- sample(c(1, 1.5, 2, 2.5, 3), 1)
    y <- round(sample(2:8, 1) + sl * x + stats::rnorm(n, 0, sample(c(0.6, 1.2, 2), 1)))
    s <- .dq_slr(x, y)
    if (s$sse > 0.3 && s$b1 > 0 && cond(s)) break
  }
  list(x = x, y = y, s = s, txt = .dq_rows(x = x, y = y))
}

.dq_shuffle <- function(v) v[sample.int(length(v))]

.dq_choices <- function(correct, wrong, d = 2) {
  c0 <- .dq_n(correct, d)
  w <- unique(.dq_n(wrong[is.finite(wrong)], d))
  w <- setdiff(w, c0)
  k <- 1
  while (length(w) < 3) { w <- unique(c(w, setdiff(.dq_n(correct * (1 + 0.37 * k) + k, d), c0))); k <- k + 1 }
  list(choices = .dq_shuffle(c(c0, w[1:3])), answer = c0)
}

.dq_q <- function(id, unit, tier, type, prompt, answer, explanation, data = NULL, choices = NULL, tol = NULL) {
  if (type == "tf") choices <- c("reject", "keep")
  if (type == "num" && is.null(tol)) tol <- max(0.02, 0.002 * abs(answer))
  list(id = id, unit = unit, tier = tier, type = type, prompt = prompt, data = data, choices = choices,
       answer = answer, tol = tol, explanation = explanation,
       limit = c(30, 45, 60)[tier] + if (type == "num") 15 else 0)
}

.dq_pick_slope <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  ch <- .dq_choices(s$b1, c(s$b0, s$sxy / s$n, s$b1 * 2, -s$b1, s$sxy))
  .dq_q("pick_slope", "Section 1", 1, "mc", "Which slope fits this line?", ch$answer,
        sprintf("b1 = Sxy / Sxx = %s / %s = %s.", .dq_n(s$sxy), .dq_n(s$sxx), .dq_n(s$b1)),
        data = d$txt, choices = ch$choices)
}

.dq_sst <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  ch <- .dq_choices(s$sst, c(s$ssr - s$sse, s$ssr * s$sse / s$sst, s$ssr / s$sst, s$sse - s$ssr + 1))
  .dq_q("sst", "Revision", 1, "mc",
        sprintf("SSR = %s and SSE = %s. What is SST?", .dq_n(s$ssr), .dq_n(s$sse)), ch$answer,
        sprintf("SST = SSR + SSE = %s + %s = %s.", .dq_n(s$ssr), .dq_n(s$sse), .dq_n(s$sst)), choices = ch$choices)
}

.dq_formula <- function(lab) {
  right <- "b = (X'X)^-1 X'Y"
  wrong <- c("b = X'Y (X'X)^-1", "b = (XX')^-1 Y'X", "b = (X'X) X'Y")
  .dq_q("formula", "Section 4", 1, "mc", "Which expression is the OLS estimator in matrix form?", right,
        "Normal equations (X'X) b = X'Y, solved by inverting X'X on the left.",
        choices = .dq_shuffle(c(right, wrong)))
}

.dq_ceteris <- function(lab) {
  X1 <- c(1, 2, 3, 4); X2 <- c(1, 1, 2, 3)
  b <- sample(1:4, 3, replace = TRUE)
  Y <- b[1] + b[2] * X1 + b[3] * X2
  cf <- stats::coef(stats::lm(Y ~ X1 + X2))
  j <- sample(2:3, 1); nm <- c("X1", "X2")[j - 1]; other <- c("X1", "X2")[3 - j + 1]
  ch <- .dq_choices(cf[[j]], c(cf[[5 - j]], cf[[2]] + cf[[3]], cf[[1]], cf[[j]] + 1))
  .dq_q("ceteris", "Section 4", 1, "mc",
        sprintf("Fitted: Y = %s + %s X1 + %s X2. %s rises by 1 and %s is held fixed. How much does Y change?",
                .dq_n(cf[[1]]), .dq_n(cf[[2]]), .dq_n(cf[[3]]), nm, other), ch$answer,
        sprintf("A slope is the change in Y per unit of its own predictor, others constant: %s.", .dq_n(cf[[j]])),
        data = .dq_rows(X1 = X1, X2 = X2, Y = Y), choices = ch$choices)
}

.dq_t_decide <- function(lab) {
  df <- sample(2:9, 1); tc <- stats::qt(0.975, df)
  want_reject <- sample(c(TRUE, FALSE), 1)
  t <- round(if (want_reject) tc + stats::runif(1, 0.8, 3) else stats::runif(1, 0.2, tc - 0.8), 2)
  if (sample(c(TRUE, FALSE), 1)) t <- -t
  rej <- abs(t) > tc
  .dq_q("t_decide", "Section 5", 1, "tf",
        sprintf("H0: b1 = 0 at 5%%. t = %s with %d df; t_critical = %s. Reject or keep H0?", .dq_n(t), df, .dq_n(tc, 3)),
        if (rej) "reject" else "keep",
        sprintf("|t| = %s is %s t_critical = %s, so %s H0.", .dq_n(abs(t)), if (rej) "above" else "below", .dq_n(tc, 3),
                if (rej) "reject" else "keep"))
}

.dq_f_decide <- function(lab) {
  k <- sample(1:3, 1); n <- sample(8:20, 1); fc <- stats::qf(0.95, k, n - k - 1)
  want_reject <- sample(c(TRUE, FALSE), 1)
  F <- round(if (want_reject) fc * stats::runif(1, 1.5, 4) else fc * stats::runif(1, 0.2, 0.7), 2)
  rej <- F > fc
  .dq_q("f_decide", "Section 6", 1, "tf",
        sprintf("Overall F-test at 5%%: F = %s on (%d, %d) df; F_critical = %s. Reject or keep H0?", .dq_n(F), k, n - k - 1, .dq_n(fc, 3)),
        if (rej) "reject" else "keep",
        sprintf("F = %s is %s F_critical = %s, so %s H0.", .dq_n(F), if (rej) "above" else "below", .dq_n(fc, 3), if (rej) "reject" else "keep"))
}

.dq_r2_more <- function(lab) {
  right <- "R^2 never falls; adjusted R^2 can"
  .dq_q("r2_more", "Revision", 1, "mc", "You add a useless predictor to a model. What happens?", right,
        "R^2 = SSR / SST cannot fall when SSE cannot rise. Adjusted R^2 charges a penalty per parameter.",
        choices = .dq_shuffle(c(right, "R^2 falls; adjusted R^2 rises", "Both always rise", "Both stay exactly the same")))
}

.dq_resid_sum <- function(lab) {
  d <- .dq_xy(5); r <- sum(d$y - d$s$yhat)
  stopifnot(abs(r) < 1e-8)
  ch <- .dq_choices(0, c(d$s$sse, d$s$sst, d$s$b1, d$s$n))
  .dq_q("resid_sum", "Section 1", 1, "mc", "For this fit with an intercept, what do the residuals sum to?", ch$answer,
        "OLS with an intercept forces the residuals to sum to zero.", data = d$txt, choices = ch$choices)
}

.dq_pick_r2 <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  ch <- .dq_choices(s$r2, c(1 - s$r2, sqrt(s$r2), s$sse / s$sst + 0.1, s$ssr / s$sse / 10), 3)
  .dq_q("pick_r2", "Section 1", 2, "mc", "What is R^2 for the fitted line?", ch$answer,
        sprintf("R^2 = SSR / SST = %s / %s = %s.", .dq_n(s$ssr), .dq_n(s$sst), .dq_n(s$r2, 3)),
        data = d$txt, choices = ch$choices)
}

.dq_t_data <- function(lab) {
  want <- sample(c(TRUE, FALSE), 1)
  d <- .dq_xy(5, function(s) (abs(s$t) > s$tcrit) == want && abs(abs(s$t) - s$tcrit) > 0.5)
  s <- d$s; rej <- abs(s$t) > s$tcrit
  .dq_q("t_data", "Section 3", 2, "tf",
        sprintf("Test H0: b1 = 0 at 5%% (t_critical = %s on 3 df). Reject or keep?", .dq_n(s$tcrit, 3)),
        if (rej) "reject" else "keep",
        sprintf("b1 = %s, SE(b1) = %s, t = %s. |t| is %s %s.", .dq_n(s$b1), .dq_n(s$seb1, 3), .dq_n(s$t),
                if (rej) "above" else "below", .dq_n(s$tcrit, 3)), data = d$txt)
}

.dq_f_data <- function(lab) {
  want <- sample(c(TRUE, FALSE), 1)
  d <- .dq_xy(5, function(s) (s$F > s$Fcrit) == want && abs(s$F - s$Fcrit) > 3)
  s <- d$s; rej <- s$F > s$Fcrit
  .dq_q("f_data", "Section 6", 2, "tf",
        sprintf("Overall F-test at 5%% (F_critical = %s on 1 and 3 df). Reject or keep?", .dq_n(s$Fcrit, 2)),
        if (rej) "reject" else "keep",
        sprintf("F = SSR / (SSE / 3) = %s / (%s / 3) = %s, %s F_critical.", .dq_n(s$ssr), .dq_n(s$sse), .dq_n(s$F),
                if (rej) "above" else "below"), data = d$txt)
}

.dq_se_pick <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  ch <- .dq_choices(s$se, c(sqrt(s$sse / s$n), s$sse / (s$n - 2), sqrt(s$sse), sqrt(s$sse / (s$n - 1))), 2)
  .dq_q("se_pick", "Section 3", 2, "mc", "What is the residual standard error?", ch$answer,
        sprintf("SE = sqrt(SSE / (n - 2)) = sqrt(%s / 3) = %s.", .dq_n(s$sse), .dq_n(s$se)),
        data = d$txt, choices = ch$choices)
}

.dq_slope_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  .dq_q("slope_num", "Section 1", 2, "num", "Compute the slope b1.", round(s$b1, 3),
        sprintf("b1 = Sxy / Sxx = %s / %s = %s.", .dq_n(s$sxy), .dq_n(s$sxx), .dq_n(s$b1)), data = d$txt, tol = 0.02)
}

.dq_intercept_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  .dq_q("intercept_num", "Section 1", 2, "num", "Compute the intercept b0.", round(s$b0, 3),
        sprintf("b0 = ybar - b1 xbar = %s - %s x 3 = %s.", .dq_n(mean(d$y)), .dq_n(s$b1), .dq_n(s$b0)), data = d$txt, tol = 0.03)
}

.dq_sse_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  .dq_q("sse_num", "Section 2", 2, "num", "Compute SSE, the sum of squared residuals.", round(s$sse, 3),
        sprintf("Fitted line y = %s + %s x; SSE = sum of (y - fitted)^2 = %s.", .dq_n(s$b0), .dq_n(s$b1), .dq_n(s$sse)),
        data = d$txt, tol = max(0.05, 0.01 * s$sse))
}

.dq_ssr_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  .dq_q("ssr_num", "Section 2", 2, "num", "Compute SSR, the variation the line explains.", round(s$ssr, 3),
        sprintf("SSR = sum of (fitted - ybar)^2 = %s. Check: SST = %s.", .dq_n(s$ssr), .dq_n(s$sst)),
        data = d$txt, tol = max(0.05, 0.01 * s$ssr))
}

.dq_se_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s
  .dq_q("se_num", "Section 3", 2, "num", "Compute the residual standard error, SE = sqrt(SSE / (n - 2)).", round(s$se, 3),
        sprintf("SSE = %s, so SE = sqrt(%s / 3) = %s.", .dq_n(s$sse), .dq_n(s$sse), .dq_n(s$se)), data = d$txt, tol = 0.03)
}

.dq_predict_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s; x0 <- sample(6:8, 1); p <- s$b0 + s$b1 * x0
  .dq_q("predict_num", "Revision", 2, "num", sprintf("Predict y at x = %d from the fitted line.", x0), round(p, 3),
        sprintf("y-hat = %s + %s x %d = %s.", .dq_n(s$b0), .dq_n(s$b1), x0, .dq_n(p)), data = d$txt, tol = 0.05)
}

.dq_f_num <- function(lab) {
  k <- sample(1:3, 1); n <- sample(10:24, 1); sse <- sample(8:40, 1); ssr <- sample(40:300, 1)
  F <- (ssr / k) / (sse / (n - k - 1))
  .dq_q("f_num", "Section 6", 2, "num", sprintf("SSR = %d, SSE = %d, k = %d predictors, n = %d. Compute F.", ssr, sse, k, n),
        round(F, 3), sprintf("F = (SSR / k) / (SSE / (n - k - 1)) = (%d / %d) / (%d / %d) = %s.", ssr, k, sse, n - k - 1, .dq_n(F)),
        tol = 0.05)
}

.dq_se_coef_num <- function(lab) {
  s2 <- sample(c(0.04, 0.09, 0.16, 0.25, 0.36, 0.64), 1); cjj <- sample(c(0.5, 1, 1.5, 2, 3, 4), 1)
  se <- sqrt(s2 * cjj)
  .dq_q("se_coef_num", "Section 5", 2, "num",
        sprintf("sigma^2 = %s and the diagonal entry of (X'X)^-1 for b_j is %s. Compute SE(b_j).", .dq_n(s2), .dq_n(cjj)),
        round(se, 3), sprintf("SE(b_j) = sqrt(sigma^2 x c_jj) = sqrt(%s x %s) = %s.", .dq_n(s2), .dq_n(cjj), .dq_n(se, 3)), tol = 0.02)
}

.dq_b2x2_num <- function(lab) {
  d <- .dq_xy(4); x <- d$x; y <- d$y
  X <- cbind(1, x); XtX <- crossprod(X); XtY <- crossprod(X, y)
  b <- solve(XtX, XtY)
  .dq_q("b2x2_num", "Section 4", 2, "num", "Solve b = (X'X)^-1 X'Y and give the slope b1.", round(b[2], 3),
        sprintf("(X'X) b = X'Y gives b0 = %s, b1 = %s.", .dq_n(b[1]), .dq_n(b[2])),
        data = sprintf("X'X = [%d %d; %d %d]\nX'Y = [%d; %d]", XtX[1, 1], XtX[1, 2], XtX[2, 1], XtX[2, 2], XtY[1], XtY[2]), tol = 0.03)
}

.dq_b3_num <- function(lab) {
  X1 <- c(1, 2, 3, 4); X2 <- c(1, 1, 2, 3)
  repeat {
    Y <- round(sample(3:6, 1) + sample(1:3, 1) * X1 + sample(1:3, 1) * X2 + stats::rnorm(4, 0, 0.5), 1)
    if (stats::sd(Y) > 0 && sum(abs(stats::resid(stats::lm(Y ~ X1 + X2)))) > 0.05) break
  }
  X <- cbind(1, X1, X2); XtX <- crossprod(X); XtY <- crossprod(X, Y); inv <- solve(XtX)
  b <- as.vector(inv %*% XtY); j <- sample(2:3, 1)
  .dq_q("b3_num", "Section 4", 3, "num", sprintf("Use b = (X'X)^-1 X'Y to find b%d.", j - 1), round(b[j], 3),
        sprintf("b = (%s, %s, %s). Row %d of (X'X)^-1 times X'Y gives %s.", .dq_n(b[1]), .dq_n(b[2]), .dq_n(b[3]), j, .dq_n(b[j], 3)),
        data = paste0(.dq_rows(X1 = X1, X2 = X2, Y = Y), "\nX'Y = [", paste(.dq_n(XtY, 1), collapse = "; "), "]",
                      "\n(X'X)^-1 = [", paste(apply(inv, 1, function(r) paste(.dq_n(r, 3), collapse = " ")), collapse = "; "), "]"),
        tol = 0.05)
}

.dq_t_num <- function(lab) {
  d <- .dq_xy(4); s <- d$s
  .dq_q("t_num", "Section 3", 3, "num", "Compute the t-statistic for the slope, t = b1 / SE(b1).", round(s$t, 3),
        sprintf("b1 = %s, SE = sqrt(%s / 2) = %s, SE(b1) = SE / sqrt(Sxx) = %s, t = %s.", .dq_n(s$b1), .dq_n(s$sse), .dq_n(s$se, 3),
                .dq_n(s$seb1, 3), .dq_n(s$t)),
        data = d$txt, tol = max(0.05, 0.01 * abs(s$t)))
}

.dq_ci_num <- function(lab) {
  d <- .dq_xy(5); s <- d$s; lo <- s$b1 - s$tcrit * s$seb1
  .dq_q("ci_num", "Section 3", 3, "num", "Give the lower end of the 95% CI for the slope (t_critical = 3.182 on 3 df).", round(lo, 3),
        sprintf("b1 - t x SE(b1) = %s - 3.182 x %s = %s.", .dq_n(s$b1), .dq_n(s$seb1, 3), .dq_n(lo)), data = d$txt, tol = 0.04)
}

.dq_lab_coef <- function(lab) {
  r <- lab$classical$robust
  v <- sample(c("Packet_Rate", "Active_Connections", "CPU_Usage"), 1)
  delta <- switch(v, Packet_Rate = sample(c(1000, 2000, 3000), 1), Active_Connections = sample(2:6, 1), CPU_Usage = sample(c(5, 10), 1))
  b <- r$ols[r$term == v]
  unit <- c(Packet_Rate = "packets/s", Active_Connections = "connections", CPU_Usage = "CPU points")[[v]]
  tab <- paste(sprintf("%-20s %9s", r$term, .dq_n(r$ols, 4)), collapse = "\n")
  .dq_q("lab_coef", "Beyond", 3, "num",
        sprintf("Lab model, other inputs fixed: how many ms does +%s %s add to the response time?", format(delta, big.mark = ","), unit),
        round(b * delta, 3), sprintf("%s x %s = %s ms.", .dq_n(b, 4), format(delta, big.mark = ","), .dq_n(b * delta)),
        data = paste0("OLS coefficients (ms per unit)\n", tab), tol = max(0.05, 0.01 * abs(b * delta)))
}

.dq_lab_ftest <- function(lab) {
  ft <- lab$classical$ftests; i <- sample(nrow(ft), 1)
  fc <- stats::qf(0.95, ft$df1[i], ft$df2[i]); rej <- ft$F[i] > fc
  .dq_q("lab_ftest", "Beyond", 3, "tf",
        sprintf("Lab nested F-test: \"%s\" F = %s on (%d, %d) df; F_critical = %s. Reject or keep H0?", ft$question[i],
                .dq_n(ft$F[i]), ft$df1[i], ft$df2[i], .dq_n(fc, 2)),
        if (rej) "reject" else "keep",
        sprintf("F = %s is %s F_critical = %s, so %s H0.", .dq_n(ft$F[i]), if (rej) "above" else "below", .dq_n(fc, 2), if (rej) "reject" else "keep"))
}

.dq_lab_knee <- function(lab) {
  k <- dq_knee(lab)$ms; sl <- k$slopes
  ratio <- sl$slope[2] / sl$slope[1]
  .dq_q("lab_knee", "Beyond", 3, "num",
        sprintf("Broken-stick fit: %s ms per CPU point before the %s%% knee, %s after. How many times steeper is it after?",
                .dq_n(sl$slope[1]), .dq_n(k$knee, 1), .dq_n(sl$slope[2])),
        round(ratio, 2), sprintf("%s / %s = %s times.", .dq_n(sl$slope[2]), .dq_n(sl$slope[1]), .dq_n(ratio)), tol = 0.15)
}

dq_knee <- local({
  cache <- NULL
  function(lab) {
    key <- length(lab$stable$CPU_Usage)
    if (is.null(cache) || cache$key != key)
      cache <<- list(key = key, ms = fit_knee(lab$stable$CPU_Usage, lab$stable$Response_Time, boot = 0))
    list(ms = cache$ms)
  }
})

dq_registry <- function() {
  r <- function(id, tier, type, fn, lab = FALSE) list(id = id, tier = tier, type = type, fn = fn, lab = lab)
  list(
    r("pick_slope", 1, "mc", .dq_pick_slope), r("sst", 1, "mc", .dq_sst), r("formula", 1, "mc", .dq_formula),
    r("ceteris", 1, "mc", .dq_ceteris), r("t_decide", 1, "tf", .dq_t_decide), r("f_decide", 1, "tf", .dq_f_decide),
    r("r2_more", 1, "mc", .dq_r2_more), r("resid_sum", 1, "mc", .dq_resid_sum),
    r("pick_r2", 2, "mc", .dq_pick_r2), r("t_data", 2, "tf", .dq_t_data), r("f_data", 2, "tf", .dq_f_data),
    r("se_pick", 2, "mc", .dq_se_pick),
    r("slope_num", 2, "num", .dq_slope_num), r("intercept_num", 2, "num", .dq_intercept_num), r("sse_num", 2, "num", .dq_sse_num),
    r("ssr_num", 2, "num", .dq_ssr_num), r("se_num", 2, "num", .dq_se_num), r("predict_num", 2, "num", .dq_predict_num),
    r("f_num", 2, "num", .dq_f_num), r("se_coef_num", 2, "num", .dq_se_coef_num), r("b2x2_num", 2, "num", .dq_b2x2_num),
    r("b3_num", 3, "num", .dq_b3_num), r("t_num", 3, "num", .dq_t_num), r("ci_num", 3, "num", .dq_ci_num),
    r("lab_coef", 3, "num", .dq_lab_coef, TRUE), r("lab_ftest", 3, "tf", .dq_lab_ftest, TRUE),
    r("lab_knee", 3, "num", .dq_lab_knee, TRUE)
  )
}

dq_make <- function(id, seed = 1, lab = NULL) {
  e <- Filter(function(z) z$id == id, dq_registry())
  if (!length(e)) stop("unknown question id: ", id)
  .dq_seeded(seed, e[[1]]$fn(lab))
}

.dq_study_pool <- function() {
  p <- function(tier, quest, type) list(src = "study", tier = tier, quest = quest, type = type,
                                        key = paste("study", quest, type, sep = ":"))
  list(p(1, "s1", "mc"), p(1, "s2", "mc"), p(1, "s3", "mc"), p(1, "s4", "mc"), p(1, "s5", "reject_keep"), p(1, "s6", "reject_keep"),
       p(2, "s2", "mc"), p(2, "s3", "mc"), p(2, "revision", "mc"), p(2, "s3", "reject_keep"), p(2, "revision", "reject_keep"),
       p(2, "s1", "numeric"), p(2, "s2", "numeric"), p(2, "s3", "numeric"), p(2, "s4", "numeric"),
       p(3, "s5", "numeric"), p(3, "s6", "numeric"), p(3, "revision", "numeric"), p(3, "beyond", "numeric"),
       p(3, "beyond", "mc"), p(3, "beyond", "reject_keep"), p(3, "s4", "numeric"))
}

dq_from_study <- function(quest, seed, type, tier, lab = NULL) {
  q <- study_question(quest, seed, type, lab)
  unit <- study_quests()$section[match(quest, study_quests()$id)]
  ty <- c(mc = "mc", numeric = "num", reject_keep = "tf")[[q$type]]
  data <- c(q$given, if (!is.null(q$table)) utils::capture.output(print(q$table, row.names = FALSE)))
  prompt <- q$prompt
  if (ty == "num" && !is.null(q$unit) && nzchar(q$unit)) prompt <- paste0(prompt, " (", q$unit, ")")
  ans <- if (ty == "mc") names(q$choices)[match(q$answer, q$choices)] else q$answer
  out <- .dq_q(q$id, unit %||% quest, tier, ty, prompt, ans, q$explain,
               data = if (length(data)) paste(data, collapse = "\n"),
               choices = if (ty == "mc") names(q$choices),
               tol = if (ty == "num") max(q$tol, 0.01))
  out$key <- paste("study", quest, q$type, sep = ":")
  out
}

dq_draw <- function(tier, types, seed, used = character(), lab = NULL) {
  own <- Filter(function(z) z$tier == tier && z$type %in% types && (!z$lab || !is.null(lab)), dq_registry())
  cand <- lapply(own, function(z) c(z, list(src = "own", key = z$id)))
  if (exists("study_question", mode = "function")) {
    tmap <- c(mc = "mc", tf = "reject_keep", num = "numeric")
    cand <- c(cand, Filter(function(z) z$tier == tier && z$type %in% tmap[types], .dq_study_pool()))
  }
  if (!length(cand)) stop("no question for tier ", tier)
  keys <- vapply(cand, function(z) z$key, character(1))
  pool <- which(!keys %in% used); if (!length(pool)) pool <- seq_along(cand)
  pick <- cand[[.dq_seeded(seed, pool[sample.int(length(pool), 1)])]]
  if (pick$src == "own") { q <- dq_make(pick$id, seed + 7L, lab); q$key <- pick$id; return(q) }
  q <- tryCatch(dq_from_study(pick$quest, seed + 7L, pick$type, tier, lab), error = function(e) NULL)
  if (is.null(q)) { f <- cand[vapply(cand, function(z) z$src == "own", logical(1))]; z <- f[[1]]; q <- dq_make(z$id, seed + 7L, lab); q$key <- z$id }
  q
}

dq_boss <- function(seed = 1) {
  .dq_seeded(seed, {
    want <- sample(c(TRUE, FALSE), 1)
    d <- .dq_xy(4, function(s) (abs(s$t) > s$tcrit) == want && abs(abs(s$t) - s$tcrit) > 0.6 && s$b1 == round(s$b1, 1))
    s <- d$s; rej <- abs(s$t) > s$tcrit
    stopifnot(abs(s$tcrit - 4.303) < 0.001)
    hdr <- "Four runs: does the slope differ from zero?"
    list(
      data = d$txt, unit = "Boss", rej = rej,
      steps = list(
        .dq_q("boss1", "Boss", 3, "num", paste(hdr, "Step 1 of 3: compute the slope b1."), round(s$b1, 3),
              sprintf("b1 = Sxy / Sxx = %s / %s = %s.", .dq_n(s$sxy), .dq_n(s$sxx), .dq_n(s$b1)), data = d$txt, tol = 0.02),
        .dq_q("boss2", "Boss", 3, "num",
              sprintf("Step 2 of 3: with b1 = %s and b0 = %s, compute t = b1 / SE(b1).", .dq_n(s$b1), .dq_n(s$b0)), round(s$t, 3),
              sprintf("SSE = %s, SE = sqrt(SSE / 2) = %s, SE(b1) = SE / sqrt(%s) = %s, t = %s.", .dq_n(s$sse), .dq_n(s$se, 3),
                      .dq_n(s$sxx), .dq_n(s$seb1, 3), .dq_n(s$t)),
              data = d$txt, tol = max(0.05, 0.01 * abs(s$t))),
        .dq_q("boss3", "Boss", 3, "tf",
              sprintf("Step 3 of 3: t = %s on 2 df, t_critical = 4.303. Reject or keep H0: b1 = 0?", .dq_n(s$t)),
              if (rej) "reject" else "keep",
              sprintf("|t| = %s is %s 4.303, so %s H0.", .dq_n(abs(s$t)), if (rej) "above" else "below", if (rej) "reject" else "keep"),
              data = d$txt)
      )
    )
  })
}

dq_parse_num <- function(v) {
  v <- gsub("[[:space:]]", "", as.character(v))
  v <- gsub("−", "-", v, fixed = TRUE)
  v <- sub(",", ".", v, fixed = TRUE)
  if (grepl("^-?[0-9.]+/[0-9.]+$", v)) {
    p <- strsplit(v, "/", fixed = TRUE)[[1]]
    return(suppressWarnings(as.numeric(p[1]) / as.numeric(p[2])))
  }
  suppressWarnings(as.numeric(v))
}

dq_grade <- function(q, value) {
  if (is.null(value) || length(value) != 1 || is.na(value)) return(FALSE)
  if (q$type == "num") {
    x <- dq_parse_num(value)
    return(is.finite(x) && abs(x - q$answer) <= q$tol)
  }
  identical(tolower(trimws(as.character(value))), tolower(as.character(q$answer)))
}
