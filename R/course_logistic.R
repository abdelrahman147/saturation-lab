auc_rank <- function(y, p) {
  y <- as.integer(y)
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  r <- rank(p)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

roc_points <- function(y, p) {
  y <- as.integer(y)
  thr <- sort(unique(p), decreasing = TRUE)
  tpr <- vapply(thr, function(t) mean(p[y == 1L] >= t), numeric(1))
  fpr <- vapply(thr, function(t) mean(p[y == 0L] >= t), numeric(1))
  data.frame(threshold = c(Inf, thr), fpr = c(0, fpr), tpr = c(0, tpr))
}

confusion_at <- function(y, p, threshold = 0.5) {
  y <- as.integer(y)
  pred <- p >= threshold
  tp <- sum(pred & y == 1L); fp <- sum(pred & y == 0L)
  tn <- sum(!pred & y == 0L); fn <- sum(!pred & y == 1L)
  safe <- function(a, b) if (b == 0) NA_real_ else a / b
  list(tp = tp, fp = fp, tn = tn, fn = fn, threshold = threshold,
       accuracy = (tp + tn) / length(y),
       sensitivity = safe(tp, tp + fn), specificity = safe(tn, tn + fp))
}

cv_probs <- function(formula, data, y, K = 10, seed = 2026) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed)
  fold <- sample(rep(seq_len(K), length.out = nrow(data)))
  p <- numeric(nrow(data))
  for (k in seq_len(K)) {
    m <- suppressWarnings(stats::glm(formula, family = stats::binomial, data = data[fold != k, , drop = FALSE]))
    p[fold == k] <- stats::predict(m, data[fold == k, , drop = FALSE], type = "response")
  }
  p
}
cv_auc <- function(formula, data, y, K = 10, seed = 2026) auc_rank(y, cv_probs(formula, data, y, K, seed))

ridge_or <- function(x, y, B = 300, seed = 2026) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  x <- as.matrix(x); set.seed(seed)
  lam <- glmnet::cv.glmnet(x, y, family = "binomial", alpha = 0, nfolds = 10)$lambda.min
  est <- as.numeric(stats::coef(glmnet::glmnet(x, y, family = "binomial", alpha = 0, lambda = lam)))[-1]
  bs <- vapply(seq_len(B), function(b) {
    i <- sample(nrow(x), replace = TRUE)
    as.numeric(stats::coef(glmnet::glmnet(x[i, , drop = FALSE], y[i], family = "binomial", alpha = 0, lambda = lam)))[-1]
  }, numeric(ncol(x)))
  bs <- matrix(bs, nrow = ncol(x))
  data.frame(term = colnames(x), odds_ratio = exp(est),
             lo = exp(apply(bs, 1, stats::quantile, 0.025)), hi = exp(apply(bs, 1, stats::quantile, 0.975)),
             stringsAsFactors = FALSE, row.names = NULL)
}

logistic_fit <- function(data, y, numeric_terms, factor_term = NULL, labels = NULL, K = 10, seed = 2026) {
  d <- data.frame(y = as.integer(y))
  sds <- vapply(numeric_terms, function(v) stats::sd(data[[v]]), numeric(1))
  for (v in numeric_terms) d[[v]] <- as.numeric(scale(data[[v]]))
  if (!is.null(factor_term)) d[[factor_term]] <- factor(data[[factor_term]])
  rhs <- c(numeric_terms, factor_term)
  formula <- stats::reformulate(rhs, response = "y")

  warns <- character()
  fit <- withCallingHandlers(stats::glm(formula, family = stats::binomial, data = d),
                             warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") })
  separation <- any(grepl("fitted probabilities numerically 0 or 1|did not converge", warns))

  cf <- stats::coef(fit)[-1]
  ci <- suppressMessages(stats::confint.default(fit))[-1, , drop = FALSE]
  ors <- data.frame(term = names(cf), odds_ratio = unname(exp(cf)), lo = exp(ci[, 1]), hi = exp(ci[, 2]),
                    p_value = summary(fit)$coefficients[-1, 4], stringsAsFactors = FALSE, row.names = NULL)
  ors$sd <- unname(sds[ors$term])
  lab_of <- function(t) {
    if (!is.null(labels) && t %in% names(labels)) return(unname(labels[t]))
    t
  }
  ors$label <- vapply(ors$term, lab_of, character(1))

  ridge <- NULL
  if (separation && is.null(factor_term)) {
    ridge <- ridge_or(d[, numeric_terms, drop = FALSE], d$y)
    ridge$label <- ors$label[match(ridge$term, ors$term)]
    ridge$sd <- unname(sds[ridge$term])
  }
  p_cv <- cv_probs(formula, d, d$y, K, seed)
  lrt_stat <- fit$null.deviance - fit$deviance
  lrt_df <- fit$df.null - fit$df.residual
  list(
    fit = fit, formula = formula, data = d, y = d$y, n = nrow(d), n_pos = sum(d$y),
    odds = ors, ridge = ridge, apparent_auc = auc_rank(d$y, stats::fitted(fit)),
    cv_probs = p_cv, cv_auc = auc_rank(d$y, p_cv), roc = roc_points(d$y, p_cv),
    lrt = list(statistic = lrt_stat, df = lrt_df,
               p_value = stats::pchisq(lrt_stat, lrt_df, lower.tail = FALSE)),
    mcfadden = 1 - fit$deviance / fit$null.deviance,
    separation = separation, warnings = unique(warns)
  )
}

logistic_models <- function(lab, K = 10, seed = 2026)
  lab_memo("logistic_models", lab, function() logistic_models_fit(lab, K, seed), extra = paste(K, seed))
logistic_models_fit <- function(lab, K = 10, seed = 2026) {
  runs <- lab$runs
  a <- logistic_fit(runs, as.integer(runs$Saturated), c("Packet_Rate", "Bandwidth"), "Attack_Type",
                    labels = c(Packet_Rate = "Packet rate (per 1 SD)", Bandwidth = "Bandwidth (per 1 SD)",
Attack_Typequery_flood = "Expensive-query vs GET flood"),
                    K = K, seed = seed)
  st <- lab$stable
  b <- logistic_fit(st, as.integer(st$Attack_Type == "query_flood"), PREDICTORS,
                    labels = stats::setNames(paste0(PRETTY[PREDICTORS], " (per 1 SD)"), PREDICTORS),
                    K = K, seed = seed)
  list(
    saturated = c(a, list(id = "saturated", title = "Will the run saturate?",
                          outcome = "Saturated run", positive = "saturated", negative = "not saturated",
                          inputs = "packet rate, bandwidth and attack type", data_name = "all runs")),
    attack = c(b, list(id = "attack", title = "Which attack is it?",
                       outcome = "Expensive-query flood", positive = "query flood", negative = "GET flood",
                       inputs = "the four indicators", data_name = "steady-state runs"))
  )
}
