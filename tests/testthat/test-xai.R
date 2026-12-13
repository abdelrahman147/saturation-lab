test_that("exact Shapley values add up to the prediction, for every interval model", {
  skip_if_no_lab()
  for (id in INTERVAL_MODELS) {
    for (x in list(scenario_frame(12000, 70, 20, 85), scenario_frame(4000, 25, 1.5, 35), scenario_frame(9000, 60, 45, 97))) {
      sh <- scenario_shapley(lab, x, id)
      expect_equal(sh$baseline + sum(sh$contributions), sh$prediction, tolerance = 1e-8)
      expect_equal(sh$prediction, MONITOR_SPECS[[id]]$predict(lab$studies[[id]]$fit, x), tolerance = 1e-8)
      expect_named(sh$contributions, PREDICTORS)
    }
  }
})

test_that("Shapley values match hand-computed values for an interaction", {
  f <- function(nd) nd$Packet_Rate * nd$Active_Connections
  bg <- data.frame(Packet_Rate = c(1, 2, 3), Bandwidth = c(4, 5, 6), Active_Connections = c(0, 1, 2), CPU_Usage = c(10, 20, 30))
  x <- data.frame(Packet_Rate = 5, Bandwidth = 100, Active_Connections = 4, CPU_Usage = 99)
  sh <- shapley_exact(f, x, bg, vars = c("Packet_Rate", "Active_Connections"))
  expect_equal(unname(sh$contributions), c(43 / 6, 61 / 6), tolerance = 1e-8)
  g <- function(nd) nd$Packet_Rate * nd$Bandwidth
  bg2 <- data.frame(Packet_Rate = c(1, 2, 3), Bandwidth = c(1, 2, 3), Active_Connections = 0, CPU_Usage = 0)
  x2 <- data.frame(Packet_Rate = 7, Bandwidth = 7, Active_Connections = 0, CPU_Usage = 0)
  s2 <- shapley_exact(g, x2, bg2)
  expect_equal(s2$contributions[["Packet_Rate"]], s2$contributions[["Bandwidth"]], tolerance = 1e-10)
  expect_equal(unname(s2$contributions[c("Active_Connections", "CPU_Usage")]), c(0, 0))
})

test_that("Shapley values satisfy the dummy axiom and reduce to beta * (x - mean) for a linear function", {
  bg <- data.frame(Packet_Rate = c(1, 2, 3), Bandwidth = c(4, 5, 6), Active_Connections = c(0, 1, 2), CPU_Usage = c(10, 20, 30))
  f <- function(nd) 2 * nd$Packet_Rate + 3 * nd$Active_Connections
  x <- data.frame(Packet_Rate = 5, Bandwidth = 100, Active_Connections = 4, CPU_Usage = 99)
  sh <- shapley_exact(f, x, bg)
  expect_equal(unname(sh$contributions[c("Bandwidth", "CPU_Usage")]), c(0, 0))
  expect_equal(sh$contributions[["Packet_Rate"]], 2 * (5 - 2))
  expect_equal(sh$contributions[["Active_Connections"]], 3 * (4 - 1))
})

test_that("traffic scaling follows the utilisation law and stops at saturation", {
  x <- scenario_frame(10000, 50, 10, 53)
  nd <- scale_traffic(x, c(0.5, 1, 1.5))
  expect_equal(nd$Packet_Rate, c(5000, 10000, 15000))
  expect_equal(nd$Bandwidth, c(25, 50, 75))
  expect_equal(nd$CPU_Usage, IDLE_CPU + (53 - IDLE_CPU) * c(0.5, 1, 1.5))
  expect_equal(saturation_scale(x), (SATURATION_CPU - IDLE_CPU) / (53 - IDLE_CPU))
  expect_equal(saturation_scale(scenario_frame(1, 1, 1, IDLE_CPU)), Inf)
})

test_that("the headroom curve is evaluated where it should be and meets the SLA where it says", {
  skip_if_no_lab()
  x <- scenario_frame(12000, 70, 20, 85)
  h <- scenario_headroom(lab, x, 100)
  expect_true(all(h$curve$scale < saturation_scale(x)))
  expect_true(any(h$curve$scale == 1))
  expect_true(all(h$curve$lower <= h$curve$response & h$curve$response <= h$curve$upper))
  expect_equal(h$limit, "sla")
  at <- scenario_at_scale(lab, x, h$scale_upper)
  expect_equal(at$upper, 100, tolerance = 0.02)
  h2 <- scenario_headroom(lab, x, 70)
  expect_lte(h2$scale_upper, h$scale_upper %||% Inf)
})

test_that("headroom wording covers every case", {
  base <- list(unreachable = FALSE, min_scale = 0.3, max_scale = 1.6, saturation_scale = 1.2, saturation_headroom_pct = 20)
  txt <- function(...) headroom_text(utils::modifyList(base, list(...)))
  expect_match(txt(limit = "sla", headroom_upper_pct = 12)$value, "^\\+12% traffic$")
  expect_match(txt(limit = "sla", headroom_upper_pct = -30)$value, "^Cut 30%$")
  expect_match(txt(limit = "saturation", headroom_upper_pct = NA)$sentence, "CPU saturates first")
  expect_match(txt(limit = "none", headroom_upper_pct = NA)$value, "> \\+60% traffic")
  expect_match(txt(limit = "saturated_now", headroom_upper_pct = -11)$sentence, "saturated now")
  expect_match(txt(unreachable = TRUE, limit = "sla", headroom_upper_pct = NA)$value, "^Cut > 70%$")
})

test_that("a saturated scenario requires a cut at least down to the saturation point", {
  skip_if_no_lab()
  x <- scenario_frame(14000, 80, 60, 100)
  h <- scenario_headroom(lab, x, 100)
  expect_equal(h$limit, "saturated_now")
  expect_lte(h$scale_upper, saturation_scale(x))
  expect_lt(h$headroom_upper_pct, 0)
})
