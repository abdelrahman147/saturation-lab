EW_VARS <- c("CPU_Usage", "Packet_Rate")
EW_LAMBDA <- 0.2

ewma_chart <- function(x, mu, sigma, lambda = EW_LAMBDA, L = 3, reset = TRUE) {
  n <- length(x)
  z <- numeric(n)
  ucl <- numeric(n)
  alarm <- logical(n)
  prev <- mu
  k <- 0
  for (i in seq_len(n)) {
    k <- k + 1
    prev <- lambda * x[i] + (1 - lambda) * prev
    z[i] <- prev
    ucl[i] <- mu + L * sigma * sqrt(lambda / (2 - lambda) * (1 - (1 - lambda)^(2 * k)))
    alarm[i] <- prev > ucl[i]
    if (alarm[i] && reset) {
      prev <- mu
      k <- 0
    }
  }
  data.frame(z = z, ucl = ucl, alarm = alarm)
}

learn_normal <- function(normal, vars = EW_VARS) {
  list(mu = vapply(normal[vars], mean, numeric(1)),
       sigma = vapply(normal[vars], stats::sd, numeric(1)),
       n = nrow(normal))
}

ew_detect <- function(tr, normal_params, L, lambda = EW_LAMBDA, reset = TRUE) {
  charts <- lapply(names(normal_params$mu), function(v) {
    ewma_chart(tr[[v]], normal_params$mu[[v]], normal_params$sigma[[v]], lambda, L, reset)
  })
  names(charts) <- names(normal_params$mu)
  any_alarm <- Reduce(`|`, lapply(charts, `[[`, "alarm"))
  list(charts = charts, alarm = any_alarm)
}

false_alarm_rate <- function(normal, normal_params, L, window_s = 2) {
  a <- ew_detect(normal, normal_params, L)$alarm
  sum(a) / (nrow(normal) * window_s / 3600)
}

calibrate_L <- function(normal, normal_params, target_per_hour = 1, grid = seq(2.5, 6, by = 0.25)) {
  rates <- vapply(grid, function(L) false_alarm_rate(normal, normal_params, L), numeric(1))
  ok <- which(rates <= target_per_hour)
  list(L = if (length(ok)) grid[min(ok)] else max(grid),
       grid = data.frame(L = grid, false_alarms_per_hour = rates))
}

early_warning_summary <- function(tr, normal_params, L, sla, attack_start = 30) {
  tr <- tr[order(tr$Time), ]
  det <- ew_detect(tr, normal_params, L, reset = FALSE)
  alarm_i <- which(det$alarm)[1]
  breach_i <- which(tr$Response_Time > sla)[1]
  alarm_t <- if (is.na(alarm_i)) NA_real_ else tr$Time[alarm_i]
  breach_t <- if (is.na(breach_i)) NA_real_ else tr$Time[breach_i]
  first_var <- if (is.na(alarm_i)) NA_character_ else {
    hit <- vapply(det$charts, function(ch) isTRUE(ch$alarm[alarm_i]), logical(1))
    paste(PRETTY[names(hit)[hit]], collapse = " and ")
  }
  list(alarm_time = alarm_t, breach_time = breach_t,
       lead_s = breach_t - alarm_t,
       detection_delay_s = alarm_t - attack_start,
       first_indicator = first_var,
       response_at_alarm = if (is.na(alarm_i)) NA_real_ else tr$Response_Time[alarm_i],
       cpu_at_alarm = if (is.na(alarm_i)) NA_real_ else tr$CPU_Usage[alarm_i],
       charts = lapply(det$charts, function(ch) cbind(Time = tr$Time, ch)))
}

simulate_normal_trace <- function(horizon, seed, legit = 120, window_s = 2, config = SIM_CONFIG) {
  with_seed(seed, {
    sim <- run_server_sim(function(t) rep(legit, length(t)), function(t) rep(0, length(t)), "get_flood", horizon, config)
    starts <- seq(0, horizon - window_s, by = window_s)
    do.call(rbind, lapply(starts, function(s) {
      w <- summarise_window(sim, s, s + window_s, "get_flood")
      w$Time <- s + window_s
      w
    }))
  })
}

false_alarm_summary <- function(rate_per_hour, minutes) {
  hours <- minutes / 60
  k <- round(rate_per_hour * hours)
  list(count = k, minutes = minutes, rate = k / hours, upper95 = stats::qchisq(0.95, 2 * (k + 1)) / 2 / hours)
}
