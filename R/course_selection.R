.knee_sse <- function(x, y, grid) {
  vapply(grid, function(k) sum(.lm.fit(cbind(1, x, pmax(x - k, 0)), y)$residuals^2), numeric(1))
}

.connected_ci <- function(grid, inside, best) {
  lo <- best; hi <- best
  while (lo > 1 && inside[lo - 1]) lo <- lo - 1
  while (hi < length(grid) && inside[hi + 1]) hi <- hi + 1
  c(grid[lo], grid[hi])
}

fit_knee <- function(x, y, grid = NULL, level = 0.95, boot = 0, seed = 1, boot_step = 1) {
  n <- length(x)
  if (is.null(grid)) grid <- seq(stats::quantile(x, 0.05, names = FALSE), stats::quantile(x, 0.95, names = FALSE), by = 0.25)
  sse <- .knee_sse(x, y, grid)
  i <- which.min(sse)
  k <- grid[i]
  stat <- n * log(sse / sse[i])
  cutoff <- stats::qchisq(level, 1)
  ci <- .connected_ci(grid, stat <= cutoff, i)
  d <- data.frame(y = y, x = x, h = pmax(x - k, 0))
  m <- stats::lm(y ~ x + h, d)
  V <- stats::vcov(m); b <- stats::coef(m)
  se_after <- sqrt(V["x", "x"] + V["h", "h"] + 2 * V["x", "h"])
  slopes <- data.frame(segment = c("Before the knee", "After the knee"),
                       slope = c(b[["x"]], b[["x"]] + b[["h"]]),
                       se = c(sqrt(V["x", "x"]), se_after))
  slopes$lower <- slopes$slope - stats::qt(0.975, n - 4) * slopes$se
  slopes$upper <- slopes$slope + stats::qt(0.975, n - 4) * slopes$se
  m0 <- stats::lm(y ~ x, d)
  sse0 <- sum(stats::resid(m0)^2); sse1 <- sse[i]
  Fstat <- (sse0 - sse1) / (sse1 / (n - 4))
  p_naive <- stats::pf(Fstat, 1, n - 4, lower.tail = FALSE)
  p_boot <- NA_real_
  if (boot > 0) {
    set.seed(seed)
    g2 <- grid[seq(1, length(grid), by = max(1, round(boot_step / (grid[2] - grid[1]))))]
    s0 <- sqrt(sse0 / (n - 2)); f0 <- stats::fitted(m0)
    Fb <- vapply(seq_len(boot), function(b) {
      yb <- f0 + stats::rnorm(n, 0, s0)
      s0b <- sum(stats::resid(stats::lm.fit(cbind(1, x), yb))^2)
      s1b <- min(.knee_sse(x, yb, g2))
      (s0b - s1b) / (s1b / (n - 4))
    }, numeric(1))
    p_boot <- (1 + sum(Fb >= Fstat)) / (boot + 1)
  }
  list(n = n, knee = k, ci = ci, level = level, grid = grid, sse = sse, profile = stat, cutoff = cutoff,
       coef = b, slopes = slopes, F = Fstat, df = c(1, n - 4), p_naive = p_naive, p_boot = p_boot, boot = boot,
       sse_line = sse0, sse_broken = sse1, r2_line = 1 - sse0 / sum((y - mean(y))^2),
       r2_broken = 1 - sse1 / sum((y - mean(y))^2),
       y_knee = unname(b[1] + b[["x"]] * k))
}

saturation_knee <- function(stable, boot = 199, seed = 1) {
  list(ms = fit_knee(stable$CPU_Usage, stable$Response_Time, boot = boot, seed = seed),
       log = fit_knee(stable$CPU_Usage, log(stable$Response_Time), boot = boot, seed = seed))
}

knee_segments <- function(f, xlim) {
  b <- f$coef; k <- f$knee
  seg <- function(a, z) { xs <- c(a, z); data.frame(x = xs, y = b[[1]] + b[["x"]] * xs + b[["h"]] * pmax(xs - k, 0)) }
  list(before = seg(xlim[1], k), after = seg(k, xlim[2]))
}

all_subsets <- function(data, predictors = PREDICTORS, response = "Response_Time", log_response = TRUE) {
  y <- if (log_response) log(data[[response]]) else data[[response]]
  d <- data[predictors]; d$.y <- y
  n <- nrow(d)
  full <- stats::lm(stats::reformulate(predictors, ".y"), d)
  s2 <- sum(stats::resid(full)^2) / full$df.residual
  subsets <- unlist(lapply(seq_along(predictors), function(k) utils::combn(predictors, k, simplify = FALSE)), recursive = FALSE)
  out <- do.call(rbind, lapply(subsets, function(s) {
    m <- stats::lm(stats::reformulate(s, ".y"), d)
    p <- length(s) + 1
    data.frame(model = paste(s, collapse = " + "), k = length(s), p = p,
               adj_r2 = summary(m)$adj.r.squared, aic = stats::AIC(m), bic = stats::BIC(m),
               cp = sum(stats::resid(m)^2) / s2 - n + 2 * p, stringsAsFactors = FALSE)
  }))
  out$best_adj_r2 <- out$adj_r2 == max(out$adj_r2)
  out$best_aic <- out$aic == min(out$aic)
  out$best_bic <- out$bic == min(out$bic)
  ok <- out$cp <= out$p + 1e-8
  out$best_cp <- if (any(ok)) out$cp == min(out$cp[ok]) & ok else out$cp == min(out$cp)
  out <- out[order(out$bic), ]
  rownames(out) <- NULL
  out
}

stepwise_selection <- function(data, predictors = PREDICTORS, response = "Response_Time", log_response = TRUE) {
  y <- if (log_response) log(data[[response]]) else data[[response]]
  d <- data[predictors]; d$.y <- y
  n <- nrow(d)
  full <- stats::lm(stats::reformulate(predictors, ".y"), d)
  null <- stats::lm(.y ~ 1, d)
  run <- function(start, direction, k) {
    s <- suppressWarnings(stats::step(start, scope = list(lower = ~1, upper = stats::formula(full)),
                                      direction = direction, k = k, trace = 0))
    list(selected = setdiff(attr(stats::terms(s), "term.labels"), character(0)),
         steps = if (is.null(s$anova)) data.frame() else as.data.frame(s$anova))
  }
  list(both_aic = run(full, "both", 2), backward_aic = run(full, "backward", 2),
       forward_aic = run(null, "forward", 2), both_bic = run(full, "both", log(n)))
}

shrinkage_paths <- function(data, predictors = PREDICTORS, response = "Response_Time",
                            alphas = c(ridge = 0, lasso = 1, elastic_net = 0.5), seed = 2024, nfolds = 10) {
  x <- scale(as.matrix(data[predictors])); y <- log(data[[response]])
  ols <- stats::coef(stats::lm(y ~ x))[-1]; names(ols) <- predictors
  res <- lapply(alphas, function(a) {
    fit <- glmnet::glmnet(x, y, alpha = a, standardize = FALSE)
    set.seed(seed)
    cv <- glmnet::cv.glmnet(x, y, alpha = a, standardize = FALSE, nfolds = nfolds)
    cf <- function(s) { v <- as.matrix(glmnet::coef.glmnet(fit, s = s))[-1, 1]; names(v) <- predictors; v }
    b_min <- cf(cv$lambda.min); b_1se <- cf(cv$lambda.1se)
    path <- as.matrix(fit$beta); rownames(path) <- predictors
    list(alpha = a, lambda = fit$lambda, path = path, lambda_min = cv$lambda.min, lambda_1se = cv$lambda.1se,
         cv_lambda = cv$lambda, cvm = cv$cvm, cvsd = cv$cvsd,
         coef_min = b_min, coef_1se = b_1se,
         survivors_min = predictors[b_min != 0], survivors_1se = predictors[b_1se != 0])
  })
  list(fits = res, ols = ols, n = nrow(x))
}

selection_results <- function(stable, boot = 199) {
  list(n = nrow(stable),
       knee = saturation_knee(stable, boot = boot),
       subsets = list(log = all_subsets(stable, log_response = TRUE), ms = all_subsets(stable, log_response = FALSE)),
       steps = list(log = stepwise_selection(stable, log_response = TRUE), ms = stepwise_selection(stable, log_response = FALSE)),
       shrink = shrinkage_paths(stable))
}
