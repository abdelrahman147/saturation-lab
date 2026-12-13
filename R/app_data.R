DATA_DICTIONARY <- data.frame(
  Variable = c("Packet_Rate", "Bandwidth", "Active_Connections", "CPU_Usage", "Response_Time",
               "RT_p95", "Request_Rate", "Legit_Rate", "Attack_Rate", "Attack_Type", "Legit_Failure_Pct", "Saturated"),
  Unit = c("packets/s", "Mbit/s", "connections", "%", "ms", "ms", "requests/s", "requests/s", "requests/s",
           "category", "%", "yes/no"),
  Role = c("Predictor (brief)", "Predictor (brief)", "Predictor (brief)", "Predictor (brief)", "Response (brief)",
           "Extra", "Extra", "Extra", "Extra", "Extra", "Extra", "Extra"),
  Meaning = c(
    "Packets reaching the server per second, attack and legitimate traffic combined.",
    "Network throughput into and out of the server: the volume of traffic, not the share of the link in use.",
    "Average number of requests inside the server (queued or being served) during the window.",
    "Share of time the server's 4 workers were busy, plus 3% background load and measurement noise.",
    "Mean response time of legitimate users' requests that completed.",
    "95th percentile of legitimate response time: the slow tail users notice.",
    "All requests per second, as an access log would count them.",
    "Requests per second from legitimate (simulated) users.",
    "Requests per second from the attacker.",
    "HTTP GET flood (many cheap requests) or expensive-query flood (fewer, costly requests).",
    "Legitimate requests that failed: dropped because the queue was full (the 2 s client timeout never triggered in these runs).",
    "Legit_Failure_Pct of 1% or more: the server is past steady state. Excluded from model fitting. (The Attack console flags CPU at 99.5% or more as the sign of this state.)"
  )
)

finding_row <- function(title, ...) {
  htmltools::div(class = "finding-row",
                 htmltools::tags$h6(class = "finding-title", title),
                 htmltools::p(class = "finding-body", ...))
}

data_css <- "
.finding-list .finding-row { padding-block: var(--sp-3); }
.finding-list .finding-row + .finding-row { border-top: 1px solid var(--rule); }
.finding-list .finding-row:first-child { padding-top: 0; }
.finding-list .finding-row:last-child { padding-bottom: 0; }
.finding-list .finding-title { margin-bottom: var(--sp-1); }
.finding-list .finding-body { max-width: 72ch; }
.data-stack { display: flex; flex-direction: column; gap: var(--gap); }
.data-refs { columns: 2; column-gap: var(--sp-6); font-size: 0.8125rem; line-height: 1.55; padding-inline-start: 1.1rem; margin: 0; }
.data-refs li { break-inside: avoid; margin-bottom: var(--sp-2); overflow-wrap: anywhere; }
@media (max-width: 768px) { .data-refs { columns: 1; } }
"

lead_phrase <- function(lead) {
  if (length(lead) != 1 || !is.finite(lead)) return("no lead time could be measured")
  if (lead > 0) return(sprintf("%d s before the SLA was breached", round(lead)))
  if (lead == 0) return("at the moment the SLA was breached")
  sprintf("%d s after the SLA was breached", round(-lead))
}

DATA_REPRO_FILES <- list(
  simulate = list(path = "scripts/01_simulate_data.R", label = "1. Simulate the data"),
  fit      = list(path = "scripts/02_fit_models.R", label = "2. Fit the models"),
  course   = list(path = "scripts/03_course_steps.R", label = "3. Course steps"),
  hand     = list(path = "scripts/04_hand_calculation.R", label = "4. Hand calculation"),
  dataset  = list(path = "data/ddos_course_dataset.csv", label = "Course dataset (CSV)")
)

data_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  n_runs <- nrow(lab$runs)
  tests <- lab$diagnostics$mlr$tests
  n_fail <- sum(tests$p_value < 0.05, na.rm = TRUE)
  bp <- breaking_point(lab$full_fits$packet$theta, lab$full_fits$packet$smear, 100)
  mx <- lab$extrap$monitor$metrics
  mf <- lab$extrap$forecast$metrics
  cs <- lab$coverage_splits
  k <- cs[cs$model == lab$champion & cs$method == "Conformal", ]
  r <- lab$early_warning$replay
  fa <- false_alarm_summary(lab$early_warning$validation_rate, lab$early_warning$validation_minutes)
  findings <- bslib::card(
    class = "finding-list", full_screen = FALSE,
    finding_row("Packet rate and response time",
                sprintf("The correlation is %.2f. For a 100 ms target the query flood needs about %s packets/s against %s for the GET flood (extrapolated).",
                        stats::cor(lab$stable$Packet_Rate, lab$stable$Response_Time),
                        format(round(bp[["query_flood"]], -3), big.mark = ","), format(round(bp[["get_flood"]], -3), big.mark = ","))),
    finding_row("Active connections and Little's law",
                sprintf("Slopes are %.3f and %.3f for all requests (near 1 by construction), %.2f and %.2f for legitimate response time.",
                        lab$littles$all$coefs$estimate[2], lab$littles$all$coefs$estimate[3],
                        lab$littles$legit$coefs$estimate[2], lab$littles$legit$coefs$estimate[3])),
    finding_row("Straight-line model",
                sprintf("Multiple linear regression fails %d of %d assumption tests. Stress-test error: Gamma GLM %.0f%%, GAM %.0f%% (MAPE).",
                        n_fail, nrow(tests), mx$mape[mx$model == "gamma"], mx$mape[mx$model == "gam"])),
    finding_row("Capacity from light-load data",
                sprintf("A capacity estimated from light load misses heavy load by %.0f%% on average; fixing it at 100%% busy gives %.0f%%.",
                         mf$mape[mf$model == "oplaw_est"], mf$mape[mf$model == "oplaw_fixed"])),
    finding_row("Interval coverage",
                sprintf("The %s's 95%% conformal intervals covered %.0f%% of test runs over %d splits, %.0f%% under heavy load (10th percentile %.0f%%).",
                        MONITOR_SPECS[[lab$champion]]$label, 100 * k$mean_coverage[k$band == "All test runs"], lab$coverage_split_seeds,
                        100 * k$mean_coverage[k$band == "High load (CPU > 80%)"], 100 * k$p10_coverage[k$band == "High load (CPU > 80%)"])),
    finding_row("Early-warning lead time",
                sprintf("The EWMA alarm came %s (GET flood) and %s (query flood), with %d false alarms in %d minutes of normal traffic.",
                        lead_phrase(r$get_flood$lead_s), lead_phrase(r$query_flood$lead_s), fa$count, round(fa$minutes)))
  )
  refs <- list(
    "Simulation: Ucar, Smeets & Azcorra (2019), simmer: discrete-event simulation for R, Journal of Statistical Software 90(2).",
    "Queueing and operational laws: Little (1961), Operations Research 9(3); Denning & Buzen (1978), ACM Computing Surveys 10(3); Harchol-Balter (2013), Performance Modeling and Design of Computer Systems.",
    "Regression: Kutner, Nachtsheim, Neter & Li (2005), Applied Linear Statistical Models; Fox & Weisberg (2019), An R Companion to Applied Regression; Box & Cox (1964), JRSS-B 26(2); Cook (1977), Technometrics 19(1); Huber (1964), Annals of Mathematical Statistics 35(1).",
    "Models: Wood (2017), Generalized Additive Models (mgcv); Koenker (2005), Quantile Regression; Hoerl & Kennard (1970), ridge regression; Duan (1983), smearing estimate; Breiman (2001), random forests; Wright & Ziegler (2017), ranger, Journal of Statistical Software 77(1).",
    "Validation: repeated 10-fold cross-validation with the one-standard-error rule (Hastie, Tibshirani & Friedman 2009).",
    "Intervals: Lei, G'Sell, Rinaldo, Tibshirani & Wasserman (2018), distribution-free predictive inference (split conformal); Efron & Tibshirani (1993), the bootstrap.",
    "Diagnostics: Breusch & Pagan (1979); Ramsey (1969), JRSS-B 31(2):350\u2013371 (RESET); Long & Ervin (2000), HC3 standard errors; Fox & Monette (1992), JASA 87(417):178\u2013183 (generalised VIF); Gr\u00f6mping (2006), relaimpo (LMG).",
    "Explanations: Shapley (1953), a value for n-person games; Lundberg & Lee (2017), SHAP, NeurIPS.",
    "Early warning: Roberts (1959), EWMA control charts, Technometrics 1(3); Lucas & Saccucci (1990), Technometrics 32(1).",
    "DDoS context: Mirkovic & Reiher (2004), a taxonomy of DDoS attacks, ACM SIGCOMM CCR 34(2)."
  )
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(data_css)),
    page_head("Data and method", "500 simulated runs. Every assumption stated.", course = "All sections",
              htmltools::tags$a(class = "btn btn-outline-secondary btn-sm", href = "#research", `data-goto` = "research",
                                "Open the research paper")),
    page_section(
      "How the data were made",
      note = "Simulated with simmer. No real network was attacked.",
      howto(sprintf("All %d runs are simulated: a discrete-event model of a web server under attack, written in R with simmer. No real network was attacked, so the models can be checked against the known mechanism.", n_runs),
            "The server has 4 workers and a queue of 150 requests. Clients give up after 2 seconds, but the queue fills first, so failures are drops. Service times are log-normal, attack requests arrive in bursts, and the server slows a little as its queue fills.",
            "Each run picks an attack type, a level of legitimate traffic (40 to 180 requests/s) and a target load (15% to 115% of capacity), simulates 25 seconds, discards the first 5 as warm-up, and records indicators the way a monitoring tool would. The live replays are 3-minute traces with an attack that ramps up and stops.")
    ),
    page_section("Key findings", findings),
    grid_2(
      bslib::card(
        bslib::card_header("Variables"),
        DT::DTOutput(ns("dictionary"), fill = FALSE)
      ),
      htmltools::div(
        class = "data-stack",
        bslib::card(
          bslib::card_header("Score your own CSV"),
          howto("Upload a CSV with Packet_Rate, Bandwidth, Active_Connections and CPU_Usage (up to 5,000 rows).",
                sprintf("Comma, semicolon or tab separated. Each row gets a predicted response time, a 95%% conformal interval and an SLA verdict from the champion model, a %s.",
                        MONITOR_SPECS[[lab$champion]]$label)),
          shiny::fileInput(ns("upload"), NULL, accept = c(".csv", ".txt", "text/csv"), buttonLabel = "Choose CSV", placeholder = "No file selected"),
          shiny::sliderInput(ns("sla"), "SLA target (ms)", min = 20, max = 400, value = 100, step = 5),
          shiny::uiOutput(ns("upload_status")),
          DT::DTOutput(ns("scored"), fill = FALSE),
          shiny::uiOutput(ns("download_scored_ui"))
        ),
        bslib::card(
          bslib::card_header("Reproduce every number"),
          htmltools::p(class = "viz-note", "Each script runs on its own in R and prints the numbers shown in this app."),
          htmltools::div(class = "repro-files d-flex flex-wrap gap-2",
            lapply(names(DATA_REPRO_FILES), function(k)
              shiny::downloadButton(ns(paste0("get_", k)), DATA_REPRO_FILES[[k]]$label, class = "btn-outline-secondary btn-sm"))),
          htmltools::p(class = "viz-note", "Seeds, versions and checksums are on the ",
                       htmltools::tags$a(href = "#repro", `data-goto` = "repro", "Reproducibility tab"), ".")
        )
      )
    ),
    bslib::card(
      bslib::card_header(htmltools::div(class = "d-flex justify-content-between align-items-center w-100",
        htmltools::span(sprintf("Simulated runs (%d)", n_runs)),
        shiny::downloadButton(ns("download_runs"), "Download CSV", class = "btn-outline-secondary btn-sm"))),
      DT::DTOutput(ns("runs"), fill = FALSE)
    ),
    page_section("Method and references",
                 htmltools::tags$ul(class = "data-refs", lapply(refs, htmltools::tags$li)))
  )
}

data_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    output$dictionary <- DT::renderDT(dark_table(DATA_DICTIONARY, page_length = 12, ordering = FALSE))

    show_cols <- c("Run_ID", "Attack_Type", PREDICTORS, "Response_Time", "RT_p95", "Request_Rate", "Legit_Failure_Pct", "Saturated")
    output$runs <- DT::renderDT({
      d <- lab$runs[show_cols]
      d$Attack_Type <- ATTACK_LABELS[d$Attack_Type]
      dark_table(d, page_length = 8, ordering = TRUE) |>
        DT::formatRound(c(setdiff(PREDICTORS, "Packet_Rate"), "Response_Time", "RT_p95", "Request_Rate", "Legit_Failure_Pct"), 1) |>
        DT::formatRound("Packet_Rate", 0)
    })
    lapply(names(DATA_REPRO_FILES), function(k) {
      f <- DATA_REPRO_FILES[[k]]$path
      output[[paste0("get_", k)]] <- shiny::downloadHandler(
        filename = function() basename(f),
        content = function(file) file.copy(f, file, overwrite = TRUE)
      )
    })
    output$download_runs <- shiny::downloadHandler(
      filename = function() "ddos_runs.csv",
      content = function(file) utils::write.csv(lab$runs, file, row.names = FALSE)
    )

    scored <- shiny::reactive({
      shiny::req(input$upload)
      score_upload(input$upload$datapath, lab, input$sla)
    })

    output$upload_status <- shiny::renderUI({
      s <- scored()
      extra <- if (length(s$messages)) htmltools::tags$ul(class = "viz-note", lapply(s$messages, htmltools::tags$li))
      if (!is.null(s$error)) {
        htmltools::tagList(htmltools::div(class = "alert alert-warning", role = "status",
                                          bsicons::bs_icon("exclamation-triangle-fill"), " ", s$error), extra)
      } else {
        lv <- c("Within SLA", "At risk", "SLA breached", "Saturated", "Outside the data")
        v <- table(factor(s$data$Verdict, levels = lv))
        v <- v[v > 0]
        htmltools::tagList(note(sprintf("Scored %s %s with the %s: %s.", format(nrow(s$data), big.mark = ","),
                                        if (nrow(s$data) == 1) "row" else "rows", s$model_label,
                                        paste(sprintf("%d %s", as.integer(v), sub("^([A-Z])(?![A-Z])", "\\L\\1", names(v), perl = TRUE)),
                                              collapse = ", "))), extra)
      }
    })
    output$scored <- DT::renderDT({
      s <- scored()
      shiny::req(is.null(s$error))
      dark_table(s$data, page_length = 6, ordering = TRUE) |>
        DT::formatRound(c(setdiff(PREDICTORS, "Packet_Rate"), intersect(c("Predicted_ms", "Lower_95", "Upper_95"), names(s$data))), 1) |>
        DT::formatRound("Packet_Rate", 0)
    })
    output$download_scored_ui <- shiny::renderUI({
      s <- scored()
      shiny::req(is.null(s$error))
      shiny::downloadButton(session$ns("download_scored"), "Download scored CSV", class = "btn-outline-secondary btn-sm")
    })
    output$download_scored <- shiny::downloadHandler(
      filename = function() "ddos_predictions.csv",
      content = function(file) utils::write.csv(scored()$data, file, row.names = FALSE)
    )
  })
}
