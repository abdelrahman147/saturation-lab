sim_knee <- function(n = 300, knee = 50, seed = 11) {
  set.seed(seed)
  x <- runif(n, 10, 95)
  data.frame(x = x, y = 10 + 0.1 * x + 2 * pmax(x - knee, 0) + rnorm(n, 0, 3))
}

test_that("the broken stick finds a known knee and its CI covers it", {
  d <- sim_knee()
  f <- fit_knee(d$x, d$y)
  expect_lt(abs(f$knee - 50), 2)
  expect_true(f$ci[1] <= 50 && 50 <= f$ci[2])
  expect_true(f$ci[1] <= f$knee && f$knee <= f$ci[2])
  expect_equal(f$slopes$slope[1], 0.1, tolerance = 0.1)
  expect_equal(f$slopes$slope[2], 2.1, tolerance = 0.1)
  expect_gt(f$F, 100)
})

test_that("the bootstrap p-value rejects a real knee and not a straight line", {
  d <- sim_knee(150)
  expect_lt(fit_knee(d$x, d$y, boot = 49, seed = 3)$p_boot, 0.05)
  set.seed(5); x <- runif(150, 10, 95); y <- 5 + 0.3 * x + rnorm(150, 0, 3)
  expect_gt(fit_knee(x, y, boot = 49, seed = 3)$p_boot, 0.05)
})

test_that("all-subsets gives 15 models and Cp of the full model equals p", {
  skip_if_no_lab()
  for (lg in c(TRUE, FALSE)) {
    s <- all_subsets(lab$stable, log_response = lg)
    expect_equal(nrow(s), 15)
    expect_equal(length(unique(s$model)), 15)
    full <- s[s$k == 4, ]
    expect_equal(full$cp, full$p)
    expect_equal(full$p, 5)
    expect_equal(sum(s$best_bic), 1)
    expect_equal(s$model[s$best_aic], s$model[which.min(s$aic)])
  }
})

test_that("step() and glmnet return sensible selections", {
  skip_if_no_lab()
  st <- stepwise_selection(lab$stable)
  expect_true(all(st$both_aic$selected %in% PREDICTORS))
  sh <- shrinkage_paths(lab$stable)
  expect_setequal(names(sh$fits), c("ridge", "lasso", "elastic_net"))
  for (f in sh$fits) {
    expect_lte(f$lambda_1se + 1e-12, max(f$lambda))
    expect_gte(f$lambda_1se, f$lambda_min)
    expect_true(all(f$survivors_1se %in% PREDICTORS))
  }
  expect_equal(length(sh$fits$ridge$survivors_1se), 4)
  expect_equal(shrinkage_paths(lab$stable)$fits$lasso$lambda_1se, sh$fits$lasso$lambda_1se)
})

test_that("the Model selection tab renders", {
  skip_if_no_lab()
  expect_s3_class(selection_ui("sel"), "shiny.tag.list")
  shiny::testServer(selection_server, args = list(lab = lab), {
    session$setInputs(scale = "ms", sub_scale = "log", method = "lasso")
    render_ok <- function(ids) for (o in ids) expect_no_error(tryCatch(output[[o]], shiny.silent.error = function(e) NULL))
    ids <- c("lead", "knee", "knee_stats", "knee_howto", "subsets", "subsets_howto", "cp", "cp_howto", "paths", "paths_howto")
    render_ok(ids)
    expect_match(output$lead, "CPU")
    session$setInputs(scale = "log", sub_scale = "ms", method = "ridge")
    render_ok(ids)
    session$setInputs(method = "elastic_net")
    render_ok(ids)
  })
})
