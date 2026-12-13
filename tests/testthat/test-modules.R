render_ok <- function(output, ids) {
  for (o in ids) {
    res <- tryCatch({ output[[o]]; "ok" }, error = function(e) {
      if (inherits(e, "shiny.silent.error")) "ok" else conditionMessage(e)
    })
    testthat::expect_equal(res, "ok", info = o)
  }
}

console_outputs <- c("warning", "vb_pred", "vb_pred_sub", "vb_load", "vb_load_sub", "vb_status", "vb_status_icon",
                     "vb_status_sub", "vb_head", "vb_head_sub", "intervals", "why", "why_note", "headroom", "headroom_note", "packet")

test_that("Attack Console renders for every model, preset and extreme input", {
  skip_if_no_lab()
  shiny::testServer(console_server, args = list(lab = lab), {
    session$setInputs(pr = 12000, bw = 70, conn = 20, cpu = 85, attack = "get_flood", sla = 100, model = "gam", preset = "")
    session$elapse(300)
    render_ok(output, console_outputs)
    expect_match(output$vb_pred, "^[0-9][0-9,.]* ms$")
    for (m in INTERVAL_MODELS) { session$setInputs(model = m); render_ok(output, console_outputs) }
    session$setInputs(model = "gam")
    for (p in lab$presets$Preset) { session$setInputs(preset = p); session$elapse(300); render_ok(output, c("vb_pred", "vb_head")) }
    session$setInputs(cpu = 100); session$elapse(300)
    expect_match(output$vb_load, "≥")
    expect_match(output$vb_head, "^Cut")
    render_ok(output, console_outputs)
    session$setInputs(pr = 1000, bw = 5, conn = 0, cpu = 10, model = "poly", sla = 20); session$elapse(300)
    render_ok(output, console_outputs)
    rv <- session$getReturned()
    expect_equal(rv$sla(), 20)
    expect_equal(rv$scenario()$CPU_Usage, 10)
  })
})

test_that("AI Analyst answers chip and typed questions offline, and clears", {
  skip_if_no_lab()
  withr::local_envvar(LAB_OFFLINE = "1", LAB_FAKE_LLM = NA)
  console <- list(scenario = shiny::reactive(scenario_frame(12000, 70, 20, 85)), sla = shiny::reactive(100),
                  model = shiny::reactive("gam"), attack = shiny::reactive("get_flood"))
  shiny::testServer(analyst_server, args = list(lab = lab, console = console), {
    expect_equal(mode, "offline")
    render_ok(output, c("mode_badge", "context", "transcript"))
    session$setInputs(chip2 = 1)
    expect_length(turns(), 1)
    expect_equal(turns()[[1]]$question, ANALYST_SUGGESTIONS[2])
    session$setInputs(submit = list(q = "What if CPU were 95%?", nonce = 1))
    expect_length(turns(), 2)
    r <- turns()[[2]]$result
    expect_true(r$verification$ok)
    expect_equal(r$evidence[[1]]$tool, "what_if_one_indicator")
    html <- as.character(output$transcript$html)
    expect_match(html, "numbers found in tool results")
    expect_match(html, "Evidence: 1 tool call")
    session$setInputs(submit = list(q = "   ", nonce = 2))
    expect_length(turns(), 2)
    session$setInputs(clear = 1)
    expect_length(turns(), 0)
  })
})

test_that("AI Analyst runs the full agent loop with the scripted Claude", {
  skip_if_no_lab()
  old <- Sys.getenv("LAB_FAKE_LLM")
  Sys.setenv(LAB_FAKE_LLM = "1")
  on.exit(Sys.setenv(LAB_FAKE_LLM = old))
  console <- list(scenario = shiny::reactive(scenario_frame(12000, 70, 20, 85)), sla = shiny::reactive(100),
                  model = shiny::reactive("gam"), attack = shiny::reactive("query_flood"))
  shiny::testServer(analyst_server, args = list(lab = lab, console = console), {
    expect_equal(mode, "fake")
    session$setInputs(submit = list(q = "When did the early warning fire?", nonce = 1))
    r <- turns()[[1]]$result
    expect_equal(r$mode, "fake")
    expect_equal(r$evidence[[1]]$tool, "early_warning")
    expect_true(r$verification$ok)
    expect_length(history(), 4)
    session$setInputs(submit = list(q = "Draft an incident report", nonce = 2))
    h <- history()
    expect_gt(length(h), 4)
    expect_match(h[[5]]$content, "^Draft an incident report")
    expect_equal(h[[length(h)]]$role, "assistant")
    expect_true(turns()[[2]]$result$verification$ok)
    expect_length(turns()[[2]]$result$evidence, 4)
  })
})

test_that("Live Attack renders through a whole replay and the detector marker appears", {
  skip_if_no_lab()
  shiny::testServer(live_server, args = list(lab = lab), {
    for (ty in c("get_flood", "query_flood")) {
      session$setInputs(type = ty, sla = 100, speed = 8)
      for (k in c(1, 15, 30, 60, 90)) {
        idx(k)
        session$flushReact()
        render_ok(output, c("vb_time", "vb_time_sub", "vb_attack", "vb_attack_sub", "vb_cpu", "vb_cpu_sub", "vb_status",
                            "vb_status_icon", "vb_status_sub", "rt", "traffic", "ewma", "ewma_note", "lead_note"))
      }
      expect_match(output$rt, "Early warning")
    }
    expect_match(as.character(output$lead_note$html), "early-warning detector alarms")
  })
})

test_that("Model Lab, Classical Toolkit, Diagnostics, Drivers, Little's Law render", {
  skip_if_no_lab()
  shiny::testServer(modellab_server, args = list(lab = lab), {
    for (tr in c("monitor", "forecast")) {
      session$setInputs(track = tr, stress_model = if (tr == "monitor") "rf" else "rf_f")
      render_ok(output, c("track_note", "dumbbell", "stress", "stress_note", "table", "coverage"))
    }
  })
  shiny::testServer(classical_server, args = list(lab = lab), {
    render_ok(output, c("ftests", "criteria", "boxcox", "crplots", "cooks", "influence_note", "robust", "slopes"))
  })
  shiny::testServer(diagnostics_server, args = list(lab = lab), {
    for (m in names(lab$diagnostics)) {
      session$setInputs(model = m)
      render_ok(output, c("fit_stats", "assumptions", "tests", "rvf", "qq", "sl", "lev", "vif", "coefs"))
    }
  })
  shiny::testServer(drivers_server, args = list(lab = lab),
                    render_ok(output, c("cor", "lmg", "lmg_note", "pca_load", "pca_note", "pca_var")))
  shiny::testServer(littles_server, args = list(lab = lab), render_ok(output, c("all", "legit", "all_note", "legit_note", "coefs")))
})

test_that("Data & Method scores an uploaded CSV and offers both downloads", {
  skip_if_no_lab()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(lab$stable[1:20, PREDICTORS], f, row.names = FALSE)
  shiny::testServer(data_server, args = list(lab = lab), {
    session$setInputs(sla = 100, upload = data.frame(name = "x.csv", size = file.size(f), type = "text/csv", datapath = f))
    render_ok(output, c("dictionary", "runs", "upload_status", "scored", "download_scored_ui"))
    expect_equal(nrow(scored()$data), 20)
    expect_match(as.character(output$upload_status$html), "Scored 20 rows")
    expect_true(file.exists(output$download_runs))
    expect_equal(nrow(utils::read.csv(output$download_scored)), 20)
  })
})

test_that("Overview reads its numbers from the lab, follows the console and routes its links", {
  skip_if_no_lab()
  f <- overview_facts(lab)
  expect_equal(f$n_runs, nrow(lab$stable))
  expect_equal(f$stress_gam, lab$extrap$monitor$metrics["gam", "mape"])
  expect_gt(f$coverage, 0.9)
  expect_equal(f$lead_get, lab$early_warning$replay$get_flood$lead_s)
  expect_lt(f$bp_query, f$bp_get)
  ui <- as.character(htmltools::renderTags(overview_ui("overview", lab))$html)
  expect_match(ui, sprintf("%.1f%%", f$stress_gam), fixed = TRUE)
  expect_match(ui, fmt_num(f$bp_query), fixed = TRUE)
  for (v in c("ok", "breach")) {
    x <- if (v == "ok") scenario_frame(6000, 30, 8, 35) else scenario_frame(30000, 140, 60, 97)
    console <- list(scenario = shiny::reactive(x), sla = shiny::reactive(100),
                    model = shiny::reactive(lab$champion), attack = shiny::reactive("get_flood"))
    shiny::testServer(overview_server, args = list(lab = lab, console = console), {
      verdict <- assess_scenario(lab, x, 100, lab$champion)$verdict
      expect_match(output$status$html, paste0("server-glyph is-", verdict), fixed = TRUE)
      expect_gt(nchar(output$chart), 1000)
      session$setInputs(go_live = 1)
      expect_equal(go()$tab, "live")
      session$setInputs(demo = 1)
      expect_equal(session$returned$demo(), 1)
    })
  }
})

test_that("the server glyph and the note helper render accessibly", {
  for (s in c("ok", "risk", "breach", "saturated")) {
    g <- as.character(server_glyph(s))
    expect_match(g, sprintf('class="server-glyph is-%s"', s), fixed = TRUE)
    expect_match(g, sprintf('aria-label="Server status: %s"', status_info(s)$label), fixed = TRUE)
    expect_equal(lengths(regmatches(g, gregexpr('class="seg on"', g))), c(ok = 2, risk = 3, breach = 4, saturated = 5)[[s]])
  }
  expect_equal(grepl('class="ring"', as.character(server_glyph("saturated"))), TRUE)
  h <- as.character(howto("Short line.", "Detail one.", NULL, "Detail two."))
  expect_match(h, "<details class=\"more\">", fixed = TRUE)
  expect_match(h, "How to read this", fixed = TRUE)
  expect_equal(lengths(regmatches(h, gregexpr("<p>", h))), 2)
  expect_false(grepl("<details", as.character(howto("Only a line."))))
})
