SIM_CONFIG <- list(
  workers        = 4,
  queue_size     = 150,
  timeout_s      = 2,
  overhead       = 0.35,
  background_cpu = 3,
  cpu_noise_sd   = 1.5,
  sim_seconds    = 25,
  warmup_seconds = 5
)

TRAFFIC <- list(
  legit       = list(label = "Legitimate users", service_ms = 10, service_cv = 0.6,
                     packets = 50, kb = 41.5, burst_mean = 1),
  get_flood   = list(label = "HTTP GET flood", service_ms = 3, service_cv = 0.3,
                     packets = 19, kb = 8.4, burst_mean = 8),
  query_flood = list(label = "Expensive-query flood", service_ms = 25, service_cv = 0.5,
                     packets = 12, kb = 2.6, burst_mean = 3)
)
DROPPED_PACKETS <- 3
DROPPED_KB      <- 0.2
RENEGED_PACKETS <- 9
RENEGED_KB      <- 1.0

lnorm_params <- function(mean, cv) {
  sdlog <- sqrt(log(1 + cv^2))
  c(meanlog = log(mean) - sdlog^2 / 2, sdlog = sdlog)
}

arrival_times <- function(rate_fn, horizon, burst_mean = 1, step = 0.5) {
  grid <- seq(0, horizon - step, by = step)
  burst_rate <- pmax(rate_fn(grid + step / 2), 0) / burst_mean
  n_bursts <- stats::rpois(length(grid), burst_rate * step)
  if (sum(n_bursts) == 0) return(numeric(0))
  starts <- rep(grid, n_bursts) + stats::runif(sum(n_bursts), 0, step)
  sizes <- if (burst_mean > 1) 1 + stats::rgeom(length(starts), 1 / burst_mean) else rep(1L, length(starts))
  times <- rep(starts, sizes) + sequence(sizes, from = 0) * 0.0002
  sort(times[times < horizon])
}

time_weighted_mean <- function(time, value, t0, t1) {
  if (length(time) == 0) return(0)
  o <- order(time)
  time <- time[o]
  value <- value[o]
  t_next <- c(time[-1], t1)
  dur <- pmax(0, pmin(t_next, t1) - pmax(time, t0))
  sum(value * dur) / (t1 - t0)
}

run_server_sim <- function(legit_rate_fn, attack_rate_fn, attack_type, horizon,
                           config = SIM_CONFIG) {
  stopifnot(attack_type %in% c("get_flood", "query_flood"))
  env <- simmer::simmer("server")
  K <- config$queue_size

  make_traj <- function(cls) {
    p <- lnorm_params(cls$service_ms / 1000, cls$service_cv)
    simmer::trajectory() |>
      simmer::renege_in(config$timeout_s) |>
      simmer::seize("server", 1) |>
      simmer::renege_abort() |>
      simmer::timeout(function() {
        stats::rlnorm(1, p[["meanlog"]], p[["sdlog"]]) *
          (1 + config$overhead * simmer::get_queue_count(env, "server") / K)
      }) |>
      simmer::release("server", 1)
  }

  env |> simmer::add_resource("server", capacity = config$workers, queue_size = K)

  legit_t <- arrival_times(legit_rate_fn, horizon, TRAFFIC$legit$burst_mean)
  attack_t <- arrival_times(attack_rate_fn, horizon, TRAFFIC[[attack_type]]$burst_mean)
  if (length(legit_t)) {
    env |> simmer::add_generator("legit", make_traj(TRAFFIC$legit), simmer::at(legit_t))
  }
  if (length(attack_t)) {
    env |> simmer::add_generator("attack", make_traj(TRAFFIC[[attack_type]]), simmer::at(attack_t))
  }

  env |> simmer::run(until = horizon + config$timeout_s + 5)

  arr <- simmer::get_mon_arrivals(env)
  arr$class <- ifelse(startsWith(arr$name, "legit"), "legit", attack_type)
  sojourn <- arr$end_time - arr$start_time
  arr$outcome <- ifelse(arr$finished, "served",
                        ifelse(sojourn < 1e-9, "dropped", "reneged"))
  list(arrivals = arr, resources = simmer::get_mon_resources(env), config = config)
}

summarise_window <- function(sim, t0, t1, attack_type) {
  cfg <- sim$config
  a <- sim$arrivals[sim$arrivals$start_time >= t0 & sim$arrivals$start_time < t1, ]
  span <- t1 - t0
  cls_info <- function(cls) TRAFFIC[[cls]]

  pk <- numeric(nrow(a))
  kb <- numeric(nrow(a))
  for (cls in unique(a$class)) {
    i <- a$class == cls
    info <- cls_info(cls)
    pk[i] <- ifelse(a$outcome[i] == "served", info$packets,
                    ifelse(a$outcome[i] == "dropped", DROPPED_PACKETS, RENEGED_PACKETS))
    kb[i] <- ifelse(a$outcome[i] == "served", info$kb,
                    ifelse(a$outcome[i] == "dropped", DROPPED_KB, RENEGED_KB))
  }

  r <- sim$resources
  busy <- time_weighted_mean(r$time, r$server, t0, t1)
  in_system <- time_weighted_mean(r$time, r$server + r$queue, t0, t1)
  cpu <- cfg$background_cpu + 100 * busy / cfg$workers + stats::rnorm(1, 0, cfg$cpu_noise_sd)

  legit <- a[a$class == "legit", ]
  served <- legit[legit$outcome == "served", ]
  rt <- (served$end_time - served$start_time) * 1000
  served_all <- a[a$outcome == "served", ]
  rt_all <- (served_all$end_time - served_all$start_time) * 1000

  data.frame(
    Packet_Rate        = sum(pk) / span,
    Bandwidth          = sum(kb) * 8 / 1000 / span,
    Active_Connections = in_system,
    CPU_Usage          = min(100, max(0, cpu)),
    Response_Time      = if (length(rt)) mean(rt) else NA_real_,
    RT_p95             = if (length(rt)) unname(stats::quantile(rt, 0.95)) else NA_real_,
    Response_Time_All  = if (length(rt_all)) mean(rt_all) else NA_real_,
    Request_Rate       = nrow(a) / span,
    Legit_Rate         = nrow(legit) / span,
    Attack_Rate        = sum(a$class != "legit") / span,
    Legit_Failure_Pct  = if (nrow(legit)) 100 * mean(legit$outcome != "served") else NA_real_,
    Utilisation_True   = busy / cfg$workers
  )
}

simulate_run <- function(legit_rate, attack_rate, attack_type, seed, config = SIM_CONFIG) {
  set.seed(seed)
  horizon <- config$sim_seconds
  sim <- run_server_sim(function(t) rep(legit_rate, length(t)),
                        function(t) rep(attack_rate, length(t)),
                        attack_type, horizon, config)
  out <- summarise_window(sim, config$warmup_seconds, horizon, attack_type)
  out$Attack_Type <- attack_type
  out
}

design_experiment <- function(n_runs, seed = 2026, config = SIM_CONFIG) {
  set.seed(seed)
  attack_type <- sample(c("get_flood", "query_flood"), n_runs, replace = TRUE)
  legit_rate <- stats::runif(n_runs, 40, 180)
  rho_target <- stats::runif(n_runs, 0.15, 1.15)
  attack_service <- vapply(attack_type, function(a) TRAFFIC[[a]]$service_ms / 1000, numeric(1))
  legit_work <- legit_rate * TRAFFIC$legit$service_ms / 1000
  attack_rate <- pmax(0, (rho_target * config$workers - legit_work) / attack_service)
  data.frame(Run_ID = seq_len(n_runs), Attack_Type = attack_type,
             legit_rate = legit_rate, attack_rate = unname(attack_rate),
             rho_nominal = pmax(rho_target, legit_work / config$workers),
             seed = seed * 1000 + seq_len(n_runs))
}

simulate_live_trace <- function(attack_type, seed, window_s = 2, config = SIM_CONFIG) {
  set.seed(seed)
  horizon <- 180
  legit <- 120
  capacity_attack <- (config$workers - legit * TRAFFIC$legit$service_ms / 1000) /
    (TRAFFIC[[attack_type]]$service_ms / 1000)
  peak <- 1.25 * capacity_attack
  attack_fn <- function(t) {
    ifelse(t < 30, 0,
           ifelse(t < 120, peak * (t - 30) / 90,
                  ifelse(t < 150, peak, 0)))
  }
  sim <- run_server_sim(function(t) rep(legit, length(t)), attack_fn, attack_type, horizon, config)
  starts <- seq(0, horizon - window_s, by = window_s)
  rows <- lapply(starts, function(s) {
    w <- summarise_window(sim, s, s + window_s, attack_type)
    w$Time <- s + window_s
    w
  })
  out <- do.call(rbind, rows)
  out$Attack_Type <- attack_type
  out$Attack_Rate_Set <- attack_fn(out$Time - window_s / 2)
  out
}
