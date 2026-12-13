tool_arg_error <- function(msg) stop(structure(class = c("tool_arg_error", "error", "condition"),
                                               list(message = msg, call = NULL)))

TRAFFIC_SCALE_RANGE <- c(0.2, 3)

arg_num <- function(args, name, lo, hi, default = NULL) {
  v <- args[[name]]
  if (is.null(v)) {
    if (is.null(default)) tool_arg_error(sprintf("Missing required argument '%s'.", name))
    return(default)
  }
  if (is.character(v)) {
    v <- if (length(v) == 1 && grepl("^\\s*[-+]?(\\d+\\.?\\d*|\\.\\d+)([eE][-+]?\\d+)?\\s*$", v)) as.numeric(v) else NA_real_
  }
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v)) {
    tool_arg_error(sprintf("'%s' must be a single finite number.", name))
  }
  if (v < lo || v > hi) {
    tool_arg_error(sprintf("'%s' = %s is outside the allowed range %s to %s.", name, format(v), format(lo), format(hi)))
  }
  as.numeric(v)
}

arg_enum <- function(args, name, choices, default = NULL) {
  v <- args[[name]]
  if (is.null(v)) {
    if (is.null(default)) tool_arg_error(sprintf("Missing required argument '%s'.", name))
    return(default)
  }
  if (!is.character(v) || length(v) != 1 || !(v %in% choices)) {
    tool_arg_error(sprintf("'%s' must be one of: %s.", name, paste(choices, collapse = ", ")))
  }
  v
}

scenario_args <- function(args, ctx) {
  s <- ctx$scenario
  scenario_frame(
    packet_rate = arg_num(args, "packet_rate", 0, 2e5, s$Packet_Rate),
    bandwidth = arg_num(args, "bandwidth_mbps", 0, 1e4, s$Bandwidth),
    connections = arg_num(args, "active_connections", 0, 1e5, s$Active_Connections),
    cpu = arg_num(args, "cpu_percent", 0, 100, s$CPU_Usage))
}

SCENARIO_PROPS <- list(
  packet_rate = list(type = "number", description = "Packets per second. Optional: defaults to the Attack console's current value."),
  bandwidth_mbps = list(type = "number", description = "Bandwidth (throughput) in Mbit/s. Optional: defaults to the console."),
  active_connections = list(type = "number", description = "Open connections (time-average). Optional: defaults to the console."),
  cpu_percent = list(type = "number", description = "CPU usage, 0-100. Optional: defaults to the console.")
)
SLA_PROP <- list(sla_ms = list(type = "number", description = "Service-level target in ms. Optional: defaults to the console's target."))
ATTACK_PROP <- list(attack_type = list(type = "string", enum = list("get_flood", "query_flood"),
                                       description = "get_flood = HTTP GET flood (cheap requests); query_flood = expensive-query flood."))

obj_schema <- function(props, required = list()) {
  list(type = "object", properties = if (length(props)) props else structure(list(), names = character(0)),
       required = required)
}

rnd1 <- function(x) round(x, 1)
rnd2 <- function(x) round(x, 2)
rnd3 <- function(x) round(x, 3)
sig3 <- function(x) signif(x, 3)

scenario_echo <- function(x) {
  list(packet_rate = rnd1(x$Packet_Rate), bandwidth_mbps = rnd2(x$Bandwidth),
       active_connections = rnd2(x$Active_Connections), cpu_percent = rnd1(x$CPU_Usage))
}

analyst_tools <- function(lab) {
  champion <- lab$champion
  tools <- list(

    predict_response_time = list(
      description = paste(
        "Predict the web server's mean response time (ms) for given network indicators, with three 95% prediction",
        "intervals, the server load and an SLA verdict. Call this whenever the user asks how slow the server is or",
        "would be, or asks about 'this scenario' / 'the current input' (omit arguments to use the Attack console's values)."),
      input_schema = obj_schema(c(SCENARIO_PROPS, SLA_PROP, list(model = list(
        type = "string", enum = as.list(INTERVAL_MODELS),
        description = "gam (default, best on unseen heavy load), gamma (Gamma GLM) or poly (polynomial regression, required by the brief)")))),
      run = function(args, ctx) {
        x <- scenario_args(args, ctx)
        sla <- arg_num(args, "sla_ms", 1, 1e5, ctx$sla)
        model <- arg_enum(args, "model", INTERVAL_MODELS, ctx$model %||% champion)
        a <- assess_scenario(lab, x, sla, model)
        iv <- lapply(a$intervals, function(z) c(lower = rnd1(z$lwr), upper = rnd1(z$upr)))
        list(scenario = scenario_echo(x), model = a$model_label,
             predicted_ms = rnd1(a$prediction),
             interval_95_conformal_ms = as.list(iv$Conformal), interval_95_bootstrap_ms = as.list(iv$Bootstrap),
             interval_95_classical_ms = as.list(iv$Classical),
             test_set_coverage_pct = as.list(rnd1(100 * a$coverage)),
             sla_ms = sla, verdict = status_label(a$verdict), verdict_meaning = VERDICT_MEANING[[a$verdict]],
             server_busy_pct = rnd1(a$busy_pct), headroom_pct = rnd1(100 - a$busy_pct),
             in_training_range = !a$range$extrapolating,
             outside_training_range = as.list(unname(PRETTY[a$range$outside])),
             unusual_combination = a$range$unusual,
             prediction_clipped_at_floor = a$below_floor,
             note = "Data are simulated. Intervals are 95%; coverage was measured on test runs the model never saw.")
      }),

    traffic_headroom = list(
      description = paste(
        "How much can total traffic grow before the SLA breaks, or how much must it be cut (rate-limited) to get back",
        "under the SLA? Scales packet rate and bandwidth with traffic and CPU with the utilisation law, and predicts",
        "with the forecast model (traffic-side indicators only, because open connections are a consequence of",
        "slowness). Call this for 'how do I get back under the SLA', 'how much rate limiting', 'how much more traffic",
        "can we take', 'what if traffic doubles/halves'. Give traffic_scale (e.g. 1.2 for +20%, 0.5 for half) to",
        "evaluate one specific level."),
      input_schema = obj_schema(c(SCENARIO_PROPS, SLA_PROP, list(traffic_scale = list(
        type = "number", description = "Optional. Multiply all traffic by this factor (0.2 to 3) and report the result.")))),
      run = function(args, ctx) {
        x <- scenario_args(args, ctx)
        sla <- arg_num(args, "sla_ms", 1, 1e5, ctx$sla)
        s <- arg_num(args, "traffic_scale", TRAFFIC_SCALE_RANGE[1], TRAFFIC_SCALE_RANGE[2], NA_real_)
        h <- scenario_headroom(lab, x, sla)
        hp <- h$headroom_upper_pct
        out <- list(scenario = scenario_echo(x), model = paste(h$model_label, "- forecast track (no connections)"),
                    sla_ms = sla, forecast_now_ms = if (is.na(h$now_response)) NULL else rnd1(h$now_response),
                    forecast_now_upper_95_ms = if (is.na(h$now_upper)) NULL else rnd1(h$now_upper))
        out$answer <- headroom_text(h)$sentence
        out$binding_limit <- c(sla = "SLA", saturation = "CPU saturation", none = "none within 1.6x",
                               saturated_now = "CPU already saturated")[[h$limit]]
        out$headroom_upper_95_pct <- if (is.na(hp)) NULL else rnd1(hp)
        out$required_cut_pct <- if (!is.na(hp) && hp < 0) rnd1(-hp) else NULL
        out$headroom_point_pct <- if (is.na(h$headroom_point_pct)) NULL else rnd1(h$headroom_point_pct)
        out$cpu_saturation_headroom_pct <- if (is.finite(h$saturation_scale)) rnd1(h$saturation_headroom_pct) else NULL
        if (is.finite(s)) {
          st <- scenario_at_scale(lab, x, s)
          out$at_traffic_scale <- if (is.null(st)) {
            list(traffic_scale = s, result = "CPU would reach 100%: no steady state, the server saturates.")
          } else {
            rc <- range_check(lab, st$nd)
            list(traffic_scale = s, predicted_ms = rnd1(st$response),
                 interval_95_conformal_ms = list(lower = rnd1(st$lower), upper = rnd1(st$upper)),
                 change_vs_now_ms = if (is.na(h$now_response)) NULL else rnd1(st$response - h$now_response),
                 change_vs_now_pct = if (is.na(h$now_response)) NULL else rnd1(100 * (st$response / h$now_response - 1)),
                 packet_rate = rnd1(st$nd$Packet_Rate), bandwidth_mbps = rnd2(st$nd$Bandwidth), cpu_percent = rnd1(st$nd$CPU_Usage),
                 in_training_range = !rc$extrapolating)
          }
        }
        out$caveat <- paste("Assumes a rate limit or extra load affects all traffic proportionally. The forecast model's",
                            "numbers differ slightly from the console's monitor model, which also sees connections.")
        out
      }),

    explain_prediction = list(
      description = paste(
        "Exact Shapley values: how many milliseconds each indicator adds to or removes from the prediction, compared",
        "with the average prediction over 100 real runs. Contributions add up exactly to the prediction. Call this for",
        "'why is it slow', 'what drives this prediction', 'which indicator matters most here'."),
      input_schema = obj_schema(SCENARIO_PROPS),
      run = function(args, ctx) {
        x <- scenario_args(args, ctx)
        sh <- scenario_shapley(lab, x)
        ord <- order(-abs(sh$contributions))
        contrib <- lapply(ord, function(i) list(indicator = unname(PRETTY[names(sh$contributions)[i]]),
                                                contribution_ms = rnd1(sh$contributions[[i]])))
        list(scenario = scenario_echo(x), model = MONITOR_SPECS[[champion]]$label,
             baseline_ms = rnd1(sh$baseline), prediction_ms = rnd1(sh$prediction),
             contributions = contrib,
             note = "Shapley values describe the model, not causes: the indicators are correlated, so credit is shared.")
      }),

    what_if_one_indicator = list(
      description = paste(
        "Change ONE indicator while holding the other three fixed and compare predictions. Physically the indicators",
        "move together, so prefer traffic_headroom for 'more/less traffic' questions; use this only when the user",
        "explicitly asks to change a single indicator (e.g. 'what if CPU were 90%')."),
      input_schema = obj_schema(c(SCENARIO_PROPS, list(
        indicator = list(type = "string", enum = list("packet_rate", "bandwidth_mbps", "active_connections", "cpu_percent")),
        new_value = list(type = "number", description = "The new value for that indicator.")), SLA_PROP),
        required = list("indicator", "new_value")),
      run = function(args, ctx) {
        x <- scenario_args(args, ctx)
        sla <- arg_num(args, "sla_ms", 1, 1e5, ctx$sla)
        ind <- arg_enum(args, "indicator", c("packet_rate", "bandwidth_mbps", "active_connections", "cpu_percent"))
        col <- c(packet_rate = "Packet_Rate", bandwidth_mbps = "Bandwidth",
                 active_connections = "Active_Connections", cpu_percent = "CPU_Usage")[[ind]]
        hi <- c(packet_rate = 2e5, bandwidth_mbps = 1e4, active_connections = 1e5, cpu_percent = 100)[[ind]]
        x2 <- x
        x2[[col]] <- arg_num(args, "new_value", 0, hi)
        a1 <- assess_scenario(lab, x, sla)
        a2 <- assess_scenario(lab, x2, sla)
        list(model = a1$model_label, indicator = unname(PRETTY[col]),
             from = rnd2(x[[col]]), to = rnd2(x2[[col]]),
             before_ms = rnd1(a1$prediction), after_ms = rnd1(a2$prediction),
             change_ms = rnd1(a2$prediction - a1$prediction),
             change_pct = rnd1(100 * (a2$prediction / a1$prediction - 1)),
             after_interval_95_conformal_ms = list(lower = rnd1(a2$intervals$Conformal$lwr), upper = rnd1(a2$intervals$Conformal$upr)),
             verdict_before = status_label(a1$verdict), verdict_after = status_label(a2$verdict), sla_ms = sla,
             after_in_training_range = !a2$range$extrapolating,
             caveat = "Holding the other indicators fixed is not physically realistic; treat as a sensitivity check.")
      }),

    compare_models = list(
      description = paste(
        "The model ladder's accuracy: 10-fold cross-validation (5 repeats) and the extrapolation stress test (train",
        "below 80% CPU, test on heavier unseen load). Call this for 'which model is best', 'how accurate',",
        "'is the polynomial better than linear', 'how does the random forest do'."),
      input_schema = obj_schema(list(track = list(
        type = "string", enum = list("monitor", "forecast"),
        description = "monitor (default) uses all four indicators; forecast leaves out active connections."))),
      run = function(args, ctx) {
        track <- arg_enum(args, "track", c("monitor", "forecast"), "monitor")
        cvs <- lab$cv_summary[[track]]
        ex <- lab$extrap[[track]]$metrics
        rows <- lapply(seq_len(nrow(cvs)), function(i) {
          m <- cvs$model[i]
          e <- ex[ex$model == m, ]
          list(model = cvs$label[i], cv_rmse_ms = rnd2(cvs$rmse[i]), cv_mape_pct = rnd2(cvs$mape[i]),
               stress_test_mape_pct = if (nrow(e)) rnd2(e$mape) else NULL,
               stress_test_bias_ms = if (nrow(e)) rnd2(e$bias) else NULL)
        })
        best_cv <- cvs$label[which.min(cvs$rmse)]
        best_ex <- ex$label[which.min(ex$mape)]
        list(track = track, models = rows, best_in_cross_validation = best_cv, best_in_stress_test = best_ex,
             stress_test = list(train_runs = lab$extrap[[track]]$n_train, test_runs = lab$extrap[[track]]$n_test,
                                cpu_cut_pct = lab$extrap[[track]]$cpu_cut),
             note = "Errors in ms (RMSE) and percent (MAPE). Negative bias means the model is too optimistic about heavy load.")
      }),

    interval_coverage = list(
      description = paste(
        "How often each 95% prediction interval (classical, bootstrap, conformal) really contains the measured value,",
        "overall and by load band, on one held-out test split and averaged over 40 independent re-splits.",
        "Call this for questions about uncertainty, prediction intervals, conformal prediction or coverage."),
      input_schema = obj_schema(list(model = list(type = "string", enum = as.list(INTERVAL_MODELS)))),
      run = function(args, ctx) {
        model <- arg_enum(args, "model", INTERVAL_MODELS, champion)
        one <- lab$studies[[model]]$coverage
        many <- lab$coverage_splits[lab$coverage_splits$model == model, ]
        rows <- lapply(seq_len(nrow(one)), function(i) {
          k <- many[many$method == one$method[i] & many$band == one$band[i], ]
          list(method = one$method[i], band = one$band[i], test_runs = one$n[i],
               coverage_one_split_pct = rnd1(100 * one$coverage[i]),
               mean_coverage_40_splits_pct = rnd1(100 * k$mean_coverage),
               coverage_10th_percentile_pct = rnd1(100 * k$p10_coverage))
        })
        list(model = MONITOR_SPECS[[model]]$label, nominal_pct = 95, resplits = lab$coverage_split_seeds, rows = rows,
             note = "Split conformal guarantees 95% coverage on average over all runs, not inside each load band.")
      }),

    regression_diagnostics = list(
      description = paste(
        "Assumption tests for the linear-model rungs: Breusch-Pagan (constant variance), Shapiro-Wilk (normal",
        "residuals), Ramsey RESET (functional form), R-squared, and variance inflation factors. Call this for",
        "questions about assumptions, residuals, heteroscedasticity, normality or multicollinearity."),
      input_schema = obj_schema(list(model = list(type = "string", enum = list("mlr", "poly", "loglin"),
                                                  description = "mlr (default), poly, or loglin (log-linear)"))),
      run = function(args, ctx) {
        m <- arg_enum(args, "model", c("mlr", "poly", "loglin"), "mlr")
        dg <- lab$diagnostics[[m]]
        tests <- lapply(seq_len(nrow(dg$tests)), function(i) {
          list(test = dg$tests$test[i], statistic = sig3(dg$tests$statistic[i]), p_value = sig3(dg$tests$p_value[i]),
               meaning_if_p_below_0.05 = dg$tests$meaning_if_small[i])
        })
        list(model = dg$label, r_squared = rnd3(dg$r2), adjusted_r_squared = rnd3(dg$adj_r2), tests = tests,
             vif = if (is.null(dg$vif)) NULL else as.list(rnd2(dg$vif)),
             note = "VIF above 10 signals serious multicollinearity (packet rate and bandwidth move together).")
      }),

    classical_tests = list(
      description = paste(
        "The classical regression toolkit: nested F-tests (is curvature needed, does bandwidth add anything, does",
        "the attack type change the slopes), fit criteria (R-squared, adjusted R-squared, AIC, BIC, leave-one-out",
        "RMSE), the Box-Cox transformation, influential runs and robust regression. Call this for F-tests, AIC/BIC,",
        "Box-Cox, 'is the polynomial justified', outliers or influence."),
      input_schema = obj_schema(list()),
      run = function(args, ctx) {
        ct <- lab$classical
        list(
          f_tests = lapply(seq_len(nrow(ct$ftests)), function(i) list(
            question = ct$ftests$question[i], F = rnd2(ct$ftests$F[i]), df1 = ct$ftests$df1[i], df2 = ct$ftests$df2[i],
            p_value = sig3(ct$ftests$p_value[i]), verdict = ct$ftests$verdict[i])),
          fit_criteria = lapply(seq_len(nrow(ct$criteria)), function(i) list(
            model = ct$criteria$model[i], parameters = ct$criteria$parameters[i],
            r_squared = if (is.na(ct$criteria$r2[i])) NULL else rnd3(ct$criteria$r2[i]),
            adjusted_r_squared = if (is.na(ct$criteria$adj_r2[i])) NULL else rnd3(ct$criteria$adj_r2[i]),
            aic = rnd1(ct$criteria$aic[i]), bic = rnd1(ct$criteria$bic[i]), loo_rmse_ms = rnd2(ct$criteria$loo_rmse[i]))),
          box_cox = list(linear_lambda = ct$boxcox$mlr$lambda_hat, linear_ci_95 = ct$boxcox$mlr$ci,
                         polynomial_lambda = ct$boxcox$poly$lambda_hat, polynomial_ci_95 = ct$boxcox$poly$ci,
                         meaning = "Both intervals exclude 1 (no transform) and 0 (log): the response needs a strong concave transform; log is a practical compromise."),
          influential_runs = list(n_runs = ct$n, cooks_distance_above_4_over_n = ct$flag_counts[["cooks"]],
                                  bonferroni_outliers = lapply(seq_len(nrow(ct$outliers)), function(i) list(
                                    run = ct$outliers$Run_ID[i], studentized_residual = rnd2(ct$outliers$rstudent[i]),
                                    bonferroni_p = sig3(ct$outliers$bonferroni_p[i])))),
          gamma_glm_deviance_explained_pct = rnd1(100 * ct$gamma_dev_explained),
          note = "AIC and BIC are all on the millisecond scale (the log-linear model's are Jacobian-adjusted).")
      }),

    early_warning = list(
      description = paste(
        "Results of the statistical early-warning detector (EWMA control charts on CPU usage and packet rate,",
        "learned on simulated normal traffic) for a Live attack replay: when it alarms, when the measured response",
        "time first breaks the SLA, the lead time, and when the regression model first warns. Call this for early",
        "warning, detection, lead time, alarms, or an incident summary of a replay."),
      input_schema = obj_schema(c(ATTACK_PROP, SLA_PROP)),
      run = function(args, ctx) {
        a <- arg_enum(args, "attack_type", c("get_flood", "query_flood"), ctx$attack %||% "get_flood")
        sla <- arg_num(args, "sla_ms", 1, 1e5, ctx$sla)
        ew <- lab$early_warning
        rep <- ew$replay[[a]]
        rt <- replay_times(lab, a, sla)
        tr <- rt$trace
        list(attack = ATTACK_LABELS[[a]], replay_seconds = max(tr$Time), attack_starts_s = 30, sla_ms = sla,
             detector_alarm_s = rep$alarm_time, detector_first_indicator = rep$first_indicator,
             cpu_at_alarm_pct = rnd1(rep$cpu_at_alarm), response_at_alarm_ms = rnd1(rep$response_at_alarm),
             first_sla_breach_s = rt$breach_time,
             detector_lead_s = if (is.na(rt$breach_time)) NULL else rt$breach_time - rep$alarm_time,
             regression_first_warning_s = rt$model_warning_time,
             first_saturated_window_s = rt$first_saturated_time,
             peak_response_ms = rnd1(max(tr$Response_Time, na.rm = TRUE)),
             detector_settings = list(lambda = ew$lambda, limit_width_L = ew$L,
                                      false_alarms_validation = false_alarm_summary(ew$validation_rate, ew$validation_minutes)$count,
                                      false_alarms_per_hour_upper_95 = rnd1(false_alarm_summary(ew$validation_rate, ew$validation_minutes)$upper95),
                                      validation_minutes = round(ew$validation_minutes)),
             note = "The detector says 'traffic is no longer normal'; the regression says how slow it will be.")
      }),

    littles_law = list(
      description = "The Little's-law check (connections = request rate x response time) as a log-log regression. Call this for Little's law questions.",
      input_schema = obj_schema(list()),
      run = function(args, ctx) {
        ll <- lab$littles$all
        list(label = ll$label, r_squared = round(ll$r2, 4),
             coefficients = lapply(seq_len(nrow(ll$coefs)), function(i) list(
               term = ll$coefs$term[i], estimate = rnd3(ll$coefs$estimate[i]),
               ci_95 = c(rnd3(ll$coefs$lower[i]), rnd3(ll$coefs$upper[i])), theory = ll$coefs$theory[i])),
             joint_test_p_value = sig3(ll$joint_p),
             note = "In this simulation L, lambda and W are measured over the same window, so the law holds almost by construction; it confirms the simulator's bookkeeping.")
      }),

    breaking_point = list(
      description = paste(
        "The packet-rate queueing model's 'breaking point': the packet rate at which its predicted response time reaches",
        "the SLA, per attack type. Call this only when asked about packet-rate limits; it is an extrapolated model",
        "asymptote, so report its caveats."),
      input_schema = obj_schema(c(ATTACK_PROP, SLA_PROP)),
      run = function(args, ctx) {
        a <- arg_enum(args, "attack_type", c("get_flood", "query_flood"), ctx$attack %||% "get_flood")
        sla <- arg_num(args, "sla_ms", 1, 1e5, ctx$sla)
        bp <- breaking_point(lab$full_fits$packet$theta, lab$full_fits$packet$smear, sla)[[a]]
        obs <- lab$observed_max_pr[[a]]
        cvm <- lab$cv_summary$monitor
        list(attack = ATTACK_LABELS[[a]], sla_ms = sla, packet_rate_at_sla = round(bp),
             highest_packet_rate_observed = round(obs), beyond_observed_data = bp > obs,
             model_cv_mape_pct = rnd1(cvm$mape[cvm$model == "packet"]),
             caveat = paste("Packet rate is a weak predictor: it includes legitimate traffic and flattens once the",
                            "server drops requests. Treat this as an extrapolated asymptote, not a measured limit."))
      }),

    dataset_summary = list(
      description = "Facts about the simulated dataset and the simulator (runs, steady-state vs saturated, ranges, server settings). Call this for questions about the data.",
      input_schema = obj_schema(list()),
      run = function(args, ctx) {
        st <- lab$stable
        rng <- lapply(c(PREDICTORS, "Response_Time"), function(v) list(variable = v, min = rnd2(min(st[[v]])), max = rnd2(max(st[[v]]))))
        list(total_runs = nrow(lab$runs), steady_state_runs = nrow(st), saturated_runs = sum(lab$runs$Saturated),
             runs_by_attack = as.list(table(lab$runs$Attack_Type)), seconds_per_run = 25, warmup_seconds = 5,
             steady_state_ranges = rng,
             simulator = list(workers = 4, queue_slots = 150, client_timeout_s = 2, idle_cpu_pct = IDLE_CPU),
             note = "Simulated with a discrete-event model (simmer). Saturated = at least 1% of legitimate requests failed.")
      })
  )
  tools <- c(tools, web_tools(), file_tools(lab))
  for (nm in names(tools)) tools[[nm]]$name <- nm
  tools
}

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

status_label <- function(verdict) status_info(verdict)$label

tool_definitions <- function(tools) {
  unname(lapply(tools, function(t) list(name = t$name, description = t$description, input_schema = t$input_schema)))
}

run_tool <- function(tools, name, args, ctx) {
  if (!is.character(name) || length(name) != 1 || !name %in% names(tools)) {
    return(list(output = list(error = sprintf("Unknown tool '%s'.", paste(format(name), collapse = " "))), is_error = TRUE))
  }
  if (is.null(args) || !is.list(args)) args <- list()
  takes <- names(tools[[name]]$input_schema$properties)
  extra <- setdiff(names(args), takes)
  if (length(extra)) {
    return(list(output = list(error = sprintf("Unknown argument(s) %s. This tool takes: %s.", paste(extra, collapse = ", "),
                                              if (length(takes)) paste(takes, collapse = ", ") else "no arguments")),
                is_error = TRUE))
  }
  tryCatch(list(output = tools[[name]]$run(args, ctx), is_error = FALSE),
           tool_arg_error = function(e) list(output = list(error = conditionMessage(e)), is_error = TRUE),
           error = function(e) list(output = list(error = paste("The tool failed:", conditionMessage(e))), is_error = TRUE))
}
