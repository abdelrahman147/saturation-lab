test_that("verdicts follow the documented rules", {
  expect_equal(scenario_verdict(99.6, 10, 12, 100), "saturated")
  expect_equal(scenario_verdict(80, 120, 130, 100), "breach")
  expect_equal(scenario_verdict(80, 90, 110, 100), "risk")
  expect_equal(scenario_verdict(80, 50, 60, 100), "ok")
  expect_equal(server_busy_pct(IDLE_CPU), 0)
  expect_equal(server_busy_pct(100), 97)
  expect_equal(server_busy_pct(1), 0)
})

test_that("impossible predictions are clipped and flagged", {
  skip_if_no_lab()
  grid <- expand.grid(Packet_Rate = c(1000, 20000), Bandwidth = c(5, 99), Active_Connections = c(0, 76), CPU_Usage = c(10, 100))
  raw <- MONITOR_SPECS$poly$predict(lab$studies$poly$fit, grid)
  i <- which.min(raw)
  a <- assess_scenario(lab, grid[i, ], 100, "poly")
  expect_lt(raw[i], PRED_FLOOR_MS)
  expect_true(a$below_floor)
  expect_equal(a$prediction, PRED_FLOOR_MS)
  expect_true(all(vapply(a$intervals, function(z) z$lwr >= PRED_FLOOR_MS, logical(1))))
  expect_true(a$range$extrapolating)
})

csv <- function(text) { f <- tempfile(fileext = ".csv"); writeLines(text, f); f }

test_that("a normal CSV is scored with verdicts and intervals", {
  skip_if_no_lab()
  s <- score_upload(csv(c("Packet_Rate,Bandwidth,Active_Connections,CPU_Usage", "12000,70,20,85", "5000,30,2,40")), lab, 100)
  expect_null(s$error)
  expect_equal(nrow(s$data), 2)
  expect_true(all(s$data$Lower_95 <= s$data$Predicted_ms & s$data$Predicted_ms <= s$data$Upper_95))
  expect_equal(s$data$Verdict, c("Within SLA", "Within SLA"))
})

test_that("semicolon files with decimal commas and odd column names are read", {
  skip_if_no_lab()
  s <- score_upload(csv(c("packet rate;BANDWIDTH;active_connections;cpu usage", "12000;70,5;20;85,2")), lab, 100)
  expect_null(s$error)
  expect_equal(s$data$Bandwidth, 70.5)
  expect_equal(s$data$CPU_Usage, 85.2)
})

test_that("bad rows are skipped with a message, never crash, and never get a false verdict", {
  skip_if_no_lab()
  s <- score_upload(csv(c("Packet_Rate,Bandwidth,Active_Connections,CPU_Usage", "12000,70,20,85", "abc,70,20,85",
                          "Inf,70,20,85", "-5,70,20,85", "12000,70,20,140", "12000,,20,85", "1e7,70,20,85")), lab, 100)
  expect_null(s$error)
  expect_equal(nrow(s$data), 2)
  expect_match(s$messages[1], "^5 rows skipped")
  expect_equal(s$data$Verdict[2], "Outside the data")
  expect_true(any(grepl("outside the range", s$messages)))
})

test_that("missing columns, empty files and huge files give clear messages", {
  skip_if_no_lab()
  expect_match(score_upload(csv(c("Packet_Rate,Bandwidth", "1,2")), lab, 100)$error, "Missing columns: Active_Connections, CPU_Usage")
  expect_match(score_upload(csv(character()), lab, 100)$error, "could not be read")
  expect_match(score_upload(csv(c("Packet_Rate,Bandwidth,Active_Connections,CPU_Usage", "x,y,z,w")), lab, 100)$error, "No rows")
  big <- c("Packet_Rate,Bandwidth,Active_Connections,CPU_Usage", rep("12000,70,20,85", UPLOAD_MAX_ROWS + 10))
  s <- score_upload(csv(big), lab, 100)
  expect_equal(nrow(s$data), UPLOAD_MAX_ROWS)
  expect_true(any(grepl("only the first 5,000", s$messages)))
})
