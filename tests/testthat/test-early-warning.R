test_that("the EWMA control limit converges to the asymptotic formula", {
  ch <- ewma_chart(rep(0, 200), mu = 0, sigma = 1, lambda = 0.2, L = 3)
  expect_equal(ch$ucl[200], 3 * sqrt(0.2 / (2 - 0.2)), tolerance = 1e-10)
  expect_equal(ch$ucl[1], 3 * 0.2, tolerance = 1e-10)
  expect_false(any(ch$alarm))
})

test_that("a sustained shift is detected, and the chart resets after an alarm", {
  x <- c(rep(0, 50), rep(3, 50))
  ch <- ewma_chart(x, mu = 0, sigma = 1, lambda = 0.2, L = 3)
  first <- which(ch$alarm)[1]
  expect_gt(first, 50)
  expect_lt(first, 56)
  expect_gt(sum(ch$alarm), 1)
  no_reset <- ewma_chart(x, 0, 1, 0.2, 3, reset = FALSE)
  expect_true(all(no_reset$alarm[first:100]))
})

test_that("in-control noise rarely alarms at the calibrated width", {
  set.seed(5)
  x <- stats::rnorm(20000)
  rate <- mean(ewma_chart(x, 0, 1, EW_LAMBDA, L = 3.5)$alarm)
  expect_lt(rate, 0.002)
  expect_gt(mean(ewma_chart(x + 3, 0, 1, EW_LAMBDA, L = 3.5)$alarm), 0.3)
})

test_that("the stored detector warns before the SLA breaks in both replays", {
  skip_if_no_lab()
  ew <- lab$early_warning
  expect_true(ew$L >= 2.5 && ew$L <= 6)
  expect_lte(ew$validation_rate, 1)
  expect_gte(ew$validation_minutes, 50)
  for (a in c("get_flood", "query_flood")) {
    r <- ew$replay[[a]]
    expect_true(is.finite(r$alarm_time))
    expect_gt(r$alarm_time, 30)
    expect_lt(r$alarm_time, r$breach_time)
    expect_lt(r$response_at_alarm, 100)
  }
})

test_that("calibration picks the smallest limit width that meets the false-alarm target", {
  normal <- simulate_normal_trace(1200, seed = 21)
  cal <- simulate_normal_trace(1200, seed = 22)
  np <- learn_normal(normal)
  expect_equal(np$n, nrow(normal))
  expect_named(np$mu, EW_VARS)
  expect_true(all(np$sigma > 0))
  c1 <- calibrate_L(cal, np, target_per_hour = 1)
  ok <- c1$grid$false_alarms_per_hour <= 1
  expect_equal(c1$L, if (any(ok)) min(c1$grid$L[ok]) else max(c1$grid$L))
  expect_true(all(diff(c1$grid$false_alarms_per_hour) <= 1e-9))
  expect_lte(false_alarm_rate(cal, np, c1$L), 1)
})

test_that("an attack replay alarms after the attack starts and reports a consistent lead time", {
  normal <- simulate_normal_trace(1200, seed = 21)
  np <- learn_normal(normal)
  tr <- normal
  tr$Time <- seq_len(nrow(tr)) * 2
  late <- tr$Time > 60
  tr$CPU_Usage[late] <- tr$CPU_Usage[late] + 6 * np$sigma[["CPU_Usage"]]
  tr$Response_Time <- ifelse(tr$Time > 100, 500, 10)
  s <- early_warning_summary(tr, np, L = 3.5, sla = 100, attack_start = 60)
  expect_gt(s$alarm_time, 60)
  expect_lt(s$alarm_time, 80)
  expect_equal(s$breach_time, 102)
  expect_equal(s$lead_s, s$breach_time - s$alarm_time)
  expect_match(s$first_indicator, "CPU")
})

test_that("the false-alarm summary gives the exact Poisson upper bound", {
  fa <- false_alarm_summary(0, 60)
  expect_equal(fa$count, 0)
  expect_equal(fa$upper95, -log(0.05), tolerance = 1e-10)
  expect_equal(false_alarm_summary(2, 30)$count, 1)
})
