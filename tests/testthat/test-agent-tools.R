test_that("every tool runs on the console's scenario and returns plain data", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  core <- c("predict_response_time", "traffic_headroom", "explain_prediction", "what_if_one_indicator",
            "compare_models", "interval_coverage", "regression_diagnostics", "classical_tests",
            "early_warning", "littles_law", "breaking_point", "dataset_summary")
  expect_setequal(names(tools), c(core, "web_search", "fetch_page", "list_workspace", "read_workspace_file", "write_file",
                                  "export_csv", "build_report", "make_video", "fit_model"))
  for (ctx in list(scenario_ctx(), scenario_ctx(3000, 20, 1, 25, sla = 30, attack = "query_flood"),
                   scenario_ctx(15000, 85, 60, 100, model = "poly"))) {
    for (nm in core) {
      args <- if (nm == "what_if_one_indicator") list(indicator = "cpu_percent", new_value = 95) else list()
      r <- run_tool(tools, nm, args, ctx)
      expect_false(r$is_error, info = paste(nm, r$output$error))
      expect_silent(js <- to_json(r$output))
      expect_true(jsonlite::validate(js), info = nm)
    }
  }
})

test_that("the console's numbers and the analyst's numbers agree", {
  skip_if_no_lab()
  ctx <- scenario_ctx()
  a <- assess_scenario(lab, ctx$scenario, ctx$sla, "gam")
  o <- run_tool(analyst_tools(lab), "predict_response_time", list(), ctx)$output
  expect_equal(o$predicted_ms, round(a$prediction, 1))
  expect_equal(o$interval_95_conformal_ms$upper, round(a$intervals$Conformal$upr, 1))
  expect_equal(o$verdict, status_info(a$verdict)$label)
})

test_that("bad arguments come back as error results the model can read", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  ctx <- scenario_ctx()
  bad <- list(
    list("predict_response_time", list(cpu_percent = 150), "outside the allowed range"),
    list("predict_response_time", list(cpu_percent = "high"), "single finite number"),
    list("predict_response_time", list(cpu_percent = list(1, 2)), "single finite number"),
    list("predict_response_time", list(model = "xgboost"), "must be one of"),
    list("traffic_headroom", list(traffic_scale = 5), "outside the allowed range"),
    list("what_if_one_indicator", list(indicator = "cpu_percent"), "Missing required argument 'new_value'"),
    list("what_if_one_indicator", list(indicator = "memory", new_value = 3), "must be one of"),
    list("early_warning", list(attack_type = "syn_flood"), "must be one of"),
    list("no_such_tool", list(), "Unknown tool"))
  for (b in bad) {
    r <- run_tool(tools, b[[1]], b[[2]], ctx)
    expect_true(r$is_error, info = b[[1]])
    expect_match(r$output$error, b[[3]], info = b[[1]])
  }
  expect_false(run_tool(tools, "predict_response_time", list(cpu_percent = "90"), ctx)$is_error)
})

test_that("what-if and scaled scenarios report extrapolation honestly", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  o <- run_tool(tools, "what_if_one_indicator", list(indicator = "packet_rate", new_value = 1e5), scenario_ctx())$output
  expect_false(o$after_in_training_range)
  o <- run_tool(tools, "traffic_headroom", list(traffic_scale = 1.5), scenario_ctx())$output
  expect_match(o$at_traffic_scale$result, "saturates")
  o <- run_tool(tools, "breaking_point", list(attack_type = "query_flood"), scenario_ctx())$output
  expect_true(o$beyond_observed_data)
  expect_gt(o$packet_rate_at_sla, o$highest_packet_rate_observed)
})
