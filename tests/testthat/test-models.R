set.seed(10)
synthetic_queue <- function(n, b0 = 2, S = 8, U = 100, sd = 0.08) {
  cpu <- stats::runif(n, 10, 92)
  data.frame(CPU_Usage = cpu, Response_Time = (b0 + S / (1 - cpu / U)) * exp(stats::rnorm(n, 0, sd)))
}

test_that("nonlinear least squares recovers the queueing law's parameters", {
  d <- synthetic_queue(400)
  th <- spec_queue$fit(d)$theta
  expect_equal(th[["S"]], 8, tolerance = 0.15)
  expect_equal(th[["U"]], 100, tolerance = 0.02)
  g <- function(th, cpu) th[["b0"]] + th[["S"]] / (1 - cpu / th[["U"]])
  expect_equal(g(th, seq(10, 90, 10)), g(c(b0 = 2, S = 8, U = 100), seq(10, 90, 10)), tolerance = 0.05)
})

test_that("split-conformal intervals reach their nominal coverage", {
  set.seed(11)
  n <- 9000
  d <- data.frame(Packet_Rate = stats::runif(n, 1000, 20000), Bandwidth = stats::runif(n, 5, 90),
                  Active_Connections = stats::runif(n, 0, 60), CPU_Usage = stats::runif(n, 10, 95))
  d$Response_Time <- 5 + 0.3 * d$Bandwidth + 0.8 * d$Active_Connections + 0.2 * d$CPU_Usage + stats::rt(n, df = 4) * 3
  idx <- sample(rep(1:3, length.out = n))
  spec <- MONITOR_SPECS$mlr
  fit <- spec$fit(d[idx == 1, ])
  q <- conformal_quantile(spec, fit, d[idx == 2, ], level = 0.9)
  iv <- conformal_interval(spec, fit, q, d[idx == 3, ])
  y <- d$Response_Time[idx == 3]
  coverage <- mean(y >= iv$lwr & y <= iv$upr)
  expect_equal(coverage, 0.9, tolerance = 0.02 / 0.9)
})

stable <- stable_runs(utils::read.csv(file.path(root, "data", "ddos_runs.csv")))
point <- stable[which.max(stable$CPU_Usage), PREDICTORS]

test_that("additive explanations add up to the prediction (MLR and polynomial)", {
  for (id in c("mlr", "poly")) {
    spec <- MONITOR_SPECS[[id]]
    fit <- spec$fit(stable)
    e <- spec$explain(fit, point)
    expect_equal(sum(e$value), spec$predict(fit, point), tolerance = 1e-8, label = id)
  }
})

test_that("log-link explanations multiply up to the prediction (Gamma GLM and GAM)", {
  for (id in c("gamma", "gam")) {
    spec <- MONITOR_SPECS[[id]]
    fit <- spec$fit(stable)
    e <- spec$explain(fit, point)
    rebuilt <- e$value[e$kind == "base"] * exp(sum(e$value[e$kind != "base"]))
    expect_equal(rebuilt, spec$predict(fit, point), tolerance = 1e-6, label = id)
  }
})

test_that("the packet-rate breaking point is where the model reaches the SLA", {
  fit <- spec_packet$fit(stable)
  bp <- breaking_point(fit$theta, fit$smear, sla_ms = 100)
  expect_setequal(names(bp), c("get_flood", "query_flood"))
  for (a in names(bp)) {
    rt <- spec_packet$predict(fit, data.frame(Packet_Rate = bp[[a]], Attack_Type = a))
    expect_equal(rt, 100, tolerance = 1e-6, label = a)
  }
})

test_that("saturated runs are excluded from model fitting", {
  all <- utils::read.csv(file.path(root, "data", "ddos_runs.csv"))
  expect_true(all(stable$Legit_Failure_Pct < 1))
  expect_equal(nrow(stable) + sum(all$Legit_Failure_Pct >= 1 | is.na(all$Response_Time)), nrow(all))
})
