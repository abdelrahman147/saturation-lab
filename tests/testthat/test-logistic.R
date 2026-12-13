test_that("auc_rank equals the Mann-Whitney pair-counting formula", {
  y <- c(0, 0, 0, 1, 1, 1, 1, 0)
  p <- c(0.1, 0.4, 0.35, 0.8, 0.4, 0.9, 0.7, 0.2)
  pos <- p[y == 1]; neg <- p[y == 0]
  mw <- mean(outer(pos, neg, function(a, b) (a > b) + 0.5 * (a == b)))
  expect_equal(auc_rank(y, p), mw)
  expect_equal(auc_rank(y, -p), 1 - mw)
  expect_equal(auc_rank(c(0, 1), c(0.2, 0.9)), 1)
  expect_true(is.na(auc_rank(c(1, 1), c(0.2, 0.9))))
})

test_that("roc_points ends at (1, 1) and its trapezoid area equals the AUC", {
  set.seed(1); y <- rbinom(80, 1, 0.4); p <- runif(80) + 0.3 * y
  r <- roc_points(y, p)
  expect_equal(c(r$fpr[1], r$tpr[1]), c(0, 0))
  expect_equal(c(tail(r$fpr, 1), tail(r$tpr, 1)), c(1, 1))
  area <- sum(diff(r$fpr) * (head(r$tpr, -1) + tail(r$tpr, -1)) / 2)
  expect_equal(area, auc_rank(y, p), tolerance = 1e-9)
})

test_that("confusion_at counts and rates are consistent", {
  y <- c(1, 1, 1, 0, 0, 0, 0, 1); p <- c(0.9, 0.6, 0.4, 0.3, 0.7, 0.1, 0.2, 0.5)
  c0 <- confusion_at(y, p, 0.5)
  expect_equal(c(c0$tp, c0$fp, c0$tn, c0$fn), c(3, 1, 3, 1))
  expect_equal(c0$accuracy, 6 / 8)
  expect_equal(c0$sensitivity, 3 / 4)
  expect_equal(c0$specificity, 3 / 4)
})

test_that("cv_auc is reproducible, seed-dependent, and leaves the RNG state alone", {
  set.seed(5); d <- data.frame(x = rnorm(120)); d$y <- rbinom(120, 1, plogis(1.2 * d$x))
  f <- y ~ x
  a1 <- cv_auc(f, d, d$y, seed = 7); a2 <- cv_auc(f, d, d$y, seed = 7)
  expect_identical(a1, a2)
  expect_false(identical(a1, cv_auc(f, d, d$y, seed = 8)))
  set.seed(99); s0 <- runif(1); set.seed(99); invisible(cv_auc(f, d, d$y)); expect_equal(runif(1), s0)
})

test_that("logistic_fit odds ratios equal exp(coef) and the LRT and McFadden match the deviances", {
  skip_if_no_lab()
  m <- logistic_models(lab)$saturated
  expect_equal(m$odds$odds_ratio, unname(exp(coef(m$fit)[-1])))
  expect_true(all(m$odds$lo < m$odds$odds_ratio & m$odds$odds_ratio < m$odds$hi))
  expect_equal(m$lrt$statistic, m$fit$null.deviance - m$fit$deviance)
  expect_equal(m$lrt$p_value, pchisq(m$lrt$statistic, m$lrt$df, lower.tail = FALSE))
  expect_equal(m$mcfadden, 1 - m$fit$deviance / m$fit$null.deviance)
  expect_equal(m$n, 500)
  expect_equal(m$n_pos, sum(lab$runs$Saturated))
})

test_that("the two course models are sensible and reproducible", {
  skip_if_no_lab()
  ms <- logistic_models(lab); ms2 <- logistic_models(lab)
  expect_identical(ms$saturated$cv_auc, ms2$saturated$cv_auc)
  expect_identical(ms$attack$cv_auc, ms2$attack$cv_auc)
  expect_gt(ms$saturated$cv_auc, 0.85)
  expect_lt(ms$saturated$cv_auc, 1)
  expect_gt(ms$attack$cv_auc, 0.9)
  expect_lt(ms$saturated$lrt$p_value, 1e-6)
  expect_false(any(grepl("CPU|Connections", names(coef(ms$saturated$fit)))))
  expect_true(ms$attack$separation)
  expect_true(all(is.finite(ms$attack$ridge$odds_ratio)))
  expect_true(all(ms$attack$ridge$lo <= ms$attack$ridge$odds_ratio & ms$attack$ridge$odds_ratio <= ms$attack$ridge$hi))
})

render_all <- function(output, ids) {
  for (o in ids) {
    res <- tryCatch({ output[[o]]; "ok" }, error = function(e) if (inherits(e, "shiny.silent.error")) "ok" else conditionMessage(e))
    testthat::expect_equal(res, "ok", info = o)
  }
}

test_that("Logistic module renders for both models and any threshold", {
  skip_if_no_lab()
  shiny::testServer(logistic_server, args = list(lab = lab), {
    session$setInputs(model = "saturated", threshold = 0.5)
    render_all(output, c("lead", "fit_stats", "forest", "forest_note", "roc", "roc_note", "confusion", "confusion_note", "coefs"))
    expect_match(as.character(output$confusion_note$html), "accuracy")
    session$setInputs(threshold = 0.2)
    c1 <- cm()
    session$setInputs(threshold = 0.8)
    expect_lte(cm()$tp, c1$tp)
    expect_equal(c1$tp + c1$fp + c1$tn + c1$fn, 500)
    session$setInputs(model = "attack", threshold = 0.5)
    render_all(output, c("fit_stats", "forest", "forest_note", "roc", "confusion", "coefs"))
    expect_match(as.character(output$forest_note$html), "Quasi-separation")
    for (t in c(0.05, 0.95)) { session$setInputs(threshold = t); render_all(output, c("confusion", "confusion_note")) }
  })
})
