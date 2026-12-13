test_that("a run obeys Little's law: connections = request rate x time in system", {
  r <- simulate_run(legit_rate = 120, attack_rate = 300, attack_type = "get_flood", seed = 1)
  expected <- r$Request_Rate * r$Response_Time_All / 1000
  expect_lt(abs(r$Active_Connections - expected) / expected, 0.05)
})

test_that("measured utilisation matches the offered load below saturation", {
  legit <- 100; attack <- 400
  r <- simulate_run(legit_rate = legit, attack_rate = attack, attack_type = "get_flood", seed = 2)
  rho <- (legit * TRAFFIC$legit$service_ms + attack * TRAFFIC$get_flood$service_ms) / 1000 / SIM_CONFIG$workers
  expect_gt(r$Utilisation_True, rho - 0.03)
  expect_lt(r$Utilisation_True, rho * 1.15)
  expect_lt(r$Legit_Failure_Pct, 1)
})

test_that("response time rises steeply as the server approaches saturation", {
  light <- simulate_run(120, 100, "get_flood", seed = 3)
  heavy <- simulate_run(120, 900, "get_flood", seed = 3)
  expect_gt(heavy$Response_Time, 3 * light$Response_Time)
  expect_gt(heavy$CPU_Usage, light$CPU_Usage)
})

test_that("at the same request rate, an expensive-query flood sends fewer packets yet is slower", {
  q <- simulate_run(120, 100, "query_flood", seed = 4)
  g <- simulate_run(120, 100, "get_flood", seed = 4)
  expect_lt(q$Packet_Rate, 0.9 * g$Packet_Rate)
  expect_gt(q$Response_Time, g$Response_Time)
})
