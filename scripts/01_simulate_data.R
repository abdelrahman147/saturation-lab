source("R/simulate.R")

N_RUNS <- 500
design <- design_experiment(N_RUNS, seed = 2026)

n_workers <- max(1, min(10, parallel::detectCores() - 2))
cl <- parallel::makeCluster(n_workers)
on.exit(parallel::stopCluster(cl), add = TRUE)
invisible(parallel::clusterCall(cl, function(lib, file) {
  .libPaths(lib)
  source(file)
  NULL
}, .libPaths(), normalizePath("R/simulate.R")))

t0 <- Sys.time()
rows <- parallel::parLapplyLB(cl, seq_len(nrow(design)), function(i, design) {
  x <- design[i, ]
  out <- simulate_run(x$legit_rate, x$attack_rate, x$Attack_Type, x$seed)
  out$Attack_Type <- NULL
  cbind(x[c("Run_ID", "Attack_Type")], Rho_Nominal = x$rho_nominal, out)
}, design = design)
runs <- do.call(rbind, rows)
runs$Saturated <- runs$Legit_Failure_Pct >= 1
cat(sprintf("Simulated %d runs in %.1f s (%d saturated)\n", nrow(runs),
            as.numeric(difftime(Sys.time(), t0, units = "secs")), sum(runs$Saturated)))

live <- parallel::parLapply(cl, list(c("get_flood", "7001"), c("query_flood", "7002")),
                            function(a) simulate_live_trace(a[1], as.integer(a[2])))
live <- do.call(rbind, live)

round_df <- function(d, digits = 3) {
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], round, digits)
  d
}
dir.create("data", showWarnings = FALSE)
utils::write.csv(round_df(runs), "data/ddos_runs.csv", row.names = FALSE)
utils::write.csv(round_df(live), "data/live_traces.csv", row.names = FALSE)
cat("Wrote data/ddos_runs.csv and data/live_traces.csv\n")
