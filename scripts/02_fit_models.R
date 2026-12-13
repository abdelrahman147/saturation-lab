for (f in c("R/simulate.R", "R/ml.R", "R/models.R", "R/intervals.R", "R/validation.R",
            "R/classical.R", "R/xai.R", "R/early_warning.R")) source(f)

n_workers <- max(1, min(8, parallel::detectCores() - 2))
cl <- parallel::makeCluster(n_workers)
on.exit(parallel::stopCluster(cl), add = TRUE)
invisible(parallel::clusterCall(cl, function(lib, files) {
  .libPaths(lib)
  for (f in files) source(f)
  for (pkg in c("mgcv", "glmnet", "quantreg", "minpack.lm", "ranger")) loadNamespace(pkg)
  NULL
}, .libPaths(), normalizePath(c("R/simulate.R", "R/ml.R", "R/models.R", "R/intervals.R",
                                "R/validation.R", "R/early_warning.R"))))

say <- function(...) cat(sprintf(...), "\n")
t_start <- Sys.time()

runs <- utils::read.csv("data/ddos_runs.csv")
stable <- stable_runs(runs)
say("Runs: %d total, %d stable (legitimate failure < 1%%), %d saturated",
    nrow(runs), nrow(stable), sum(runs$Saturated))

full_fits <- lapply(ALL_SPECS, function(s) s$fit(stable))
say("Polynomial degree chosen by inner CV: %d", full_fits$poly$degree)
say("Naive queueing law: b0 = %.2f ms, S = %.2f ms, U = %.2f%% CPU",
    full_fits$queue$theta[["b0"]], full_fits$queue$theta[["S"]], full_fits$queue$theta[["U"]])

cv_monitor <- cv_ladder(stable, MONITOR_SPECS, k = 10, repeats = 5, seed = 42)
cv_forecast <- cv_ladder(stable, FORECAST_SPECS, k = 10, repeats = 5, seed = 42)
cv_summary <- list(monitor = summarise_cv(cv_monitor, MONITOR_SPECS),
                   forecast = summarise_cv(cv_forecast, FORECAST_SPECS))
for (track in names(cv_summary)) {
  say("\nCross-validation, %s track:", track)
  print(cv_summary[[track]][c("label", "rmse", "rmse_se", "mae", "mape", "within_1se")], row.names = FALSE)
}

extrap <- list(
  monitor = extrapolation_test(stable, MONITOR_SPECS[c("mlr", "poly", "gamma", "queue", "gam", "ridge", "little", "quantile", "rf")], cpu_cut = 80),
  forecast = extrapolation_test(stable, FORECAST_SPECS, cpu_cut = 80)
)
for (track in names(extrap)) {
  say("\nExtrapolation, %s track: trained on %d runs, tested on %d heavier runs",
      track, extrap[[track]]$n_train, extrap[[track]]$n_test)
  m <- extrap[[track]]$metrics
  print(m[order(m$mape), c("label", "rmse", "mape", "bias")], row.names = FALSE)
}
cv <- list(monitor = cv_monitor, forecast = cv_forecast)
MODEL_SPECS <- MONITOR_SPECS

split_id <- stratified_split(stable, seed = 99)
train <- stable[split_id == "train", ]
cal <- stable[split_id == "cal", ]
test <- stable[split_id == "test", ]
say("Interval study split: %d train, %d calibration, %d test", nrow(train), nrow(cal), nrow(test))
studies <- lapply(stats::setNames(INTERVAL_MODELS, INTERVAL_MODELS),
                  function(id) interval_study(MODEL_SPECS[[id]], train, cal, test, B = 500))
for (id in INTERVAL_MODELS) {
  cv_all <- studies[[id]]$coverage
  print(cv_all[cv_all$band == "All test runs", c("method", "coverage", "median_width")], row.names = FALSE)
}

forecast_model <- "gam_f"
forecast_study <- interval_study(FORECAST_SPECS[[forecast_model]], train, cal, test, B = 200)
say("Forecast GAM interval coverage (one split):")
print(forecast_study$coverage[forecast_study$coverage$band == "All test runs", c("method", "coverage", "median_width")], row.names = FALSE)

split_seeds <- 1000 + seq_len(40)
cov_splits <- do.call(rbind, parallel::parLapplyLB(cl, split_seeds, function(sd, d, ids) {
  coverage_over_splits(d, ids, sd, B = 200)
}, d = stable, ids = INTERVAL_MODELS))
coverage_splits <- summarise_coverage_splits(cov_splits)
say("\nCoverage over %d re-splits (mean, 10th percentile):", length(split_seeds))
print(coverage_splits[coverage_splits$band %in% c("All test runs", "High load (CPU > 80%)"),
                      c("model", "method", "band", "mean_coverage", "p10_coverage")], row.names = FALSE)

ex <- extrap$monitor$metrics[extrap$monitor$metrics$model %in% INTERVAL_MODELS, ]
champion <- ex$model[which.min(ex$mape)]
say("Champion model for the console: %s", MODEL_SPECS[[champion]]$label)

loglin <- stats::lm(log(Response_Time) ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, data = stable)
diagnostics <- list(
  mlr = lm_diagnostics(full_fits$mlr$model, "Multiple linear regression"),
  poly = lm_diagnostics(full_fits$poly$model, sprintf("Polynomial regression (degree %d)", full_fits$poly$degree)),
  loglin = lm_diagnostics(loglin, "Log-linear regression")
)

importance <- relative_importance(stable, B = 200)

littles <- littles_law_test(stable)
say("Little's law (all requests): slopes %.3f and %.3f, R^2 = %.4f",
    littles$all$coefs$estimate[2], littles$all$coefs$estimate[3], littles$all$r2)

pca <- stats::prcomp(stable[PREDICTORS], scale. = TRUE)
collinearity <- list(
  cor = stats::cor(stable[PREDICTORS]),
  pca_var = summary(pca)$importance[2, ],
  pca_loadings = pca$rotation
)

packet_fit <- full_fits$packet
pr_grid <- do.call(rbind, lapply(c("get_flood", "query_flood"), function(a) {
  mu <- if (a == "get_flood") packet_fit$theta[["mu_get"]] else packet_fit$theta[["mu_query"]]
  pr <- seq(min(runs$Packet_Rate), mu * 0.985, length.out = 200)
  data.frame(Attack_Type = a, Packet_Rate = pr,
             Response_Time = MODEL_SPECS$packet$predict(packet_fit, data.frame(Packet_Rate = pr, Attack_Type = a)))
}))

mahal_center <- colMeans(train[PREDICTORS])
mahal_cov <- stats::cov(train[PREDICTORS])
mahal_train <- stats::mahalanobis(train[PREDICTORS], mahal_center, mahal_cov)
mahal <- list(center = mahal_center, cov = mahal_cov,
              threshold = unname(stats::quantile(mahal_train, 0.99)),
              ranges = sapply(stable[PREDICTORS], range))

pick <- function(type, cpu) {
  cand <- stable[stable$Attack_Type == type, ]
  cand[which.min(abs(cand$CPU_Usage - cpu)), ]
}
quiet <- stable[order(stable$Attack_Rate, abs(stable$Legit_Rate - 120)), ][1, ]
presets <- rbind(
  cbind(Preset = "Normal day (no attack)", quiet),
  cbind(Preset = "Moderate GET flood", pick("get_flood", 70)),
  cbind(Preset = "Heavy GET flood", pick("get_flood", 90)),
  cbind(Preset = "Heavy expensive-query flood", pick("query_flood", 90)),
  cbind(Preset = "On the edge of collapse", stable[which.max(stable$CPU_Usage), ])
)

live <- utils::read.csv("data/live_traces.csv")
champ_spec <- MODEL_SPECS[[champion]]
champ_study <- studies[[champion]]
live_ok <- is.finite(live$Response_Time)
live$prediction <- NA_real_
live$conf_lwr <- NA_real_
live$conf_upr <- NA_real_
live$prediction[live_ok] <- champ_spec$predict(champ_study$fit, live[live_ok, ])
ci <- conformal_interval(champ_spec, champ_study$fit, champ_study$conformal_q, live[live_ok, ])
live$conf_lwr[live_ok] <- ci$lwr
live$conf_upr[live_ok] <- ci$upr
live$mahal <- stats::mahalanobis(live[PREDICTORS], mahal_center, mahal_cov)
live$saturated <- live$Legit_Failure_Pct >= 1

classical <- classical_toolkit(stable, full_fits$poly$degree)
say("\nNested F-tests:")
print(classical$ftests[c("question", "F", "df1", "p_value")], row.names = FALSE)

normal_block <- function(seed) {
  tr <- simulate_normal_trace(600, seed)
  tr[tr$Time > 10, ]
}
blocks <- parallel::parLapplyLB(cl, 8100 + 1:14, normal_block)
phase1 <- do.call(rbind, blocks[1:2])
calib <- blocks[3:8]
valid <- blocks[9:14]
normal_params <- learn_normal(phase1)
rate_on <- function(bl, L) {
  sum(vapply(bl, function(b) sum(ew_detect(b, normal_params, L)$alarm), numeric(1))) /
    (sum(vapply(bl, nrow, numeric(1))) * 2 / 3600)
}
L_grid <- seq(2.5, 6, by = 0.25)
calib_rates <- vapply(L_grid, function(L) rate_on(calib, L), numeric(1))
ew_L <- L_grid[min(which(calib_rates <= 1), length(L_grid))]
ew <- list(
  normal = normal_params, L = ew_L, lambda = EW_LAMBDA, vars = EW_VARS,
  calibration = data.frame(L = L_grid, false_alarms_per_hour = calib_rates),
  validation_rate = rate_on(valid, ew_L), validation_minutes = sum(vapply(valid, nrow, numeric(1))) * 2 / 60,
  replay = lapply(stats::setNames(c("get_flood", "query_flood"), c("get_flood", "query_flood")), function(a) {
    early_warning_summary(live[live$Attack_Type == a, ], normal_params, ew_L, sla = 100)
  })
)
say("\nEarly warning: L = %.2f, false alarms per hour %.2f (calibration) and %.2f (validation, %.0f min)",
    ew_L, calib_rates[L_grid == ew_L], ew$validation_rate, ew$validation_minutes)
for (a in names(ew$replay)) {
  r <- ew$replay[[a]]
  say("  %s: alarm at %.0f s (%s), SLA 100 ms first broken at %.0f s, lead %.0f s",
      a, r$alarm_time, r$first_indicator, r$breach_time, r$lead_s)
}

shap_bg <- with_seed(21, stable[sample.int(nrow(stable), 100), PREDICTORS])

observed_max_pr <- tapply(runs$Packet_Rate, runs$Attack_Type, max)

lab <- list(
  created = Sys.time(),
  runs = runs, stable = stable, live = live,
  full_fits = full_fits, cv = cv, cv_summary = cv_summary, extrap = extrap,
  studies = studies, champion = champion, split_sizes = c(train = nrow(train), cal = nrow(cal), test = nrow(test)),
  coverage_splits = coverage_splits, coverage_split_seeds = length(split_seeds),
  forecast_model = forecast_model, forecast_study = forecast_study,
  diagnostics = diagnostics, importance = importance, littles = littles,
  collinearity = collinearity, packet_grid = pr_grid, mahal = mahal, presets = presets,
  classical = classical, early_warning = ew, shap_bg = shap_bg, observed_max_pr = observed_max_pr
)
dir.create("artifacts", showWarnings = FALSE)
saveRDS(lab, "artifacts/lab.rds")
say("Saved artifacts/lab.rds (%.1f MB) in %.0f s", file.size("artifacts/lab.rds") / 1e6,
    as.numeric(difftime(Sys.time(), t_start, units = "secs")))
