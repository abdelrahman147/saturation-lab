overview_facts <- function(lab, sla = 100) {
  m <- lab$extrap$monitor$metrics
  cov <- lab$coverage_splits
  gam_cov <- cov[cov$model == lab$champion & cov$method == "Conformal" & cov$band == "All test runs", ]
  bp <- breaking_point(lab$full_fits$packet$theta, lab$full_fits$packet$smear, sla)
  rp <- lab$early_warning$replay
  list(
    n_runs = nrow(lab$stable), n_all = nrow(lab$runs),
    stress_gam = m["gam", "mape"], stress_mlr = m["mlr", "mape"],
    stress_n = lab$extrap$monitor$n_test, stress_cut = lab$extrap$monitor$cpu_cut,
    coverage = gam_cov$mean_coverage[1], coverage_p10 = gam_cov$p10_coverage[1], splits = gam_cov$splits[1],
    lead_get = rp$get_flood$lead_s, lead_query = rp$query_flood$lead_s,
    bp_get = bp[["get_flood"]], bp_query = bp[["query_flood"]],
    n_tools = length(analyst_tools(lab))
  )
}

overview_css <- "
.overview .hero { padding: 2rem; }
.overview .hero h1 { max-width: 18ch; }
.overview .hero-status { align-self: center; justify-self: end; width: 100%; max-width: 340px; }
.overview .hero-chart .html-widget:empty { min-height: 400px; border-radius: var(--radius); background: var(--rule); opacity: 0.5; }
"

overview_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  f <- overview_facts(lab)
  secs <- function(x) if (length(x) && is.finite(x)) sprintf("%d s", round(x)) else "n/a"
  num <- function(x) htmltools::tags$span(class = "num", x)
  step <- function(n, title, text) {
    htmltools::tags$li(class = "step", htmltools::tags$span(class = "step-n", n),
                       htmltools::tags$strong(title), htmltools::tags$span(text))
  }
  htmltools::tags$div(
    class = "overview",
    htmltools::tags$style(htmltools::HTML(overview_css)),
    htmltools::tags$section(
      class = "hero",
      htmltools::tags$div(
        class = "hero-copy",
        htmltools::tags$h1("See the slowdown before users do."),
        htmltools::tags$p(class = "hero-sub", sprintf(
          "%s simulated attacks. Ten models. Intervals tested on unseen runs.", fmt_num(f$n_all))),
        htmltools::tags$div(
          class = "hero-actions",
          shiny::actionButton(ns("demo"), htmltools::tagList(bsicons::bs_icon("play-fill", a11y = "deco"), "Play the replay"),
                              class = "btn-primary btn-lg"),
          shiny::actionButton(ns("go_console2"), "Open the console", class = "btn-outline-secondary btn-lg")
        )
      ),
      htmltools::tags$div(class = "hero-status", shiny::uiOutput(ns("status")))
    ),
    bslib::card(
      class = "hero-chart",
      bslib::card_header(htmltools::span("Same packet rate, different damage")),
      plotly::plotlyOutput(ns("chart"), height = "400px"),
      fig_cap(sprintf("The query flood hits the 100 ms SLA at %s packets/s, %s%% of the GET flood.",
                      fmt_num(f$bp_query), round(100 * f$bp_query / f$bp_get))),
      howto(sprintf("The expensive-query flood hits the 100 ms SLA at %s packets/s, %s%% of what a GET flood needs (%s).",
                    fmt_num(f$bp_query), round(100 * f$bp_query / f$bp_get), fmt_num(f$bp_get)),
            "Each point is one simulated run. Lines are the fitted packet-rate law for each attack type; the y axis is logarithmic.",
            "Hollow points are saturated runs (CPU pinned, legitimate requests dropped); no steady-state model applies to them.",
            "Packet rate alone cannot tell the two attacks apart: an expensive query costs the server far more CPU per packet.")
    ),
    stat_ledger(
      stat_item("Forecast error under heavy load", num(fmt_pct(f$stress_gam)),
                sprintf("%d unseen runs, linear model %s", f$stress_n, fmt_pct(f$stress_mlr))),
      stat_item("Inside the 95% interval", num(fmt_pct(100 * f$coverage)), sprintf("%d random splits", f$splits)),
      stat_item("Warning before breach", num(secs(f$lead_get)), "HTTP GET replay"),
      stat_item("Analyst tools", num(sprintf("%d", f$n_tools)), "every number is checked")
    ),
    page_section(
      "How the lab works",
      htmltools::tags$ol(
        class = "steps",
        step(1, "Simulate", sprintf("%s runs of a queueing server", fmt_num(f$n_all))),
        step(2, "Model", "Ten models, linear to GAM"),
        step(3, "Quantify", "Classical, bootstrap, conformal intervals"),
        step(4, "Explain", "Drivers, Little's law, early warning")
      ),
      htmltools::tags$p(class = "viz-note",
                        "All data are simulated. Assumptions and limits are in",
                        shiny::actionLink(ns("go_data"), "Data and method"), ".")
    )
  )
}

overview_server <- function(id, lab, console) {
  shiny::moduleServer(id, function(input, output, session) {
    output$status <- shiny::renderUI({
      a <- assess_scenario(lab, console$scenario(), console$sla(), console$model())
      s <- status_info(a$verdict)
      htmltools::tags$div(
        class = paste("status-card", paste0("is-", a$verdict)), style = sprintf("--glyph:%s", s$color),
        server_glyph(a$verdict, size = 210),
        htmltools::tags$div(
          class = "status-text",
          htmltools::tags$div(class = "status-big", fmt_ms(a$prediction)),
          status_chip(a$verdict),
          htmltools::tags$div(class = "status-sub", sprintf("Console scenario, SLA %s", fmt_sla(console$sla())))
        )
      )
    })

    output$chart <- plotly::renderPlotly({
      runs <- lab$runs
      grid <- lab$packet_grid
      bp <- breaking_point(lab$full_fits$packet$theta, lab$full_fits$packet$smear, 100)
      p <- plotly::plot_ly()
      for (at in names(ATTACK_LABELS)) {
        st <- runs[runs$Attack_Type == at & !runs$Saturated, ]
        sat <- runs[runs$Attack_Type == at & runs$Saturated, ]
        hov <- paste0(ATTACK_LABELS[[at]], "<br>%{x:,.0f} packets/s<br>%{y:.1f} ms<extra></extra>")
        p <- p |>
          plotly::add_markers(data = st, x = ~Packet_Rate, y = ~Response_Time, name = ATTACK_LABELS[[at]],
                              legendgroup = at, hovertemplate = hov, marker = viz_marker(ATTACK_COLORS[[at]], opacity = 0.85)) |>
          plotly::add_markers(data = sat, x = ~Packet_Rate, y = ~Response_Time, legendgroup = at, showlegend = FALSE,
                              hovertemplate = sub("<extra>", " (saturated)<extra>", hov),
                              marker = list(symbol = "circle-open", color = ATTACK_COLORS[[at]], size = 8,
                                            line = list(width = 1.5, color = ATTACK_COLORS[[at]]))) |>
          plotly::add_lines(data = grid[grid$Attack_Type == at, ], x = ~Packet_Rate, y = ~Response_Time,
                            legendgroup = at, showlegend = FALSE, hoverinfo = "skip", line = viz_line(ATTACK_COLORS[[at]]))
      }
      shapes <- list(hline(100, VIZ$critical, 1.5))
      ann <- list(ref_label("SLA 100 ms", 0, log10(100), xref = "paper", font = list(color = VIZ$critical, size = VIZ_TXT$note)))
      for (at in names(bp)) if (bp[[at]] > 0) {
        shapes <- c(shapes, list(vline(bp[[at]], ATTACK_COLORS[[at]], 1, "dot")))
        ann <- c(ann, list(ref_label(sprintf("%s packets/s", fmt_num(bp[[at]])), bp[[at]], 0.98, yref = "paper",
                                     xanchor = "center", yanchor = "top",
                                     font = list(color = ATTACK_COLORS[[at]], size = VIZ_TXT$note))))
      }
      if (bp[["query_flood"]] > 0) {
        xr <- diff(range(runs$Packet_Rate))
        shapes <- c(shapes, list(knee_loop(bp[["query_flood"]], 100, xr * 0.03, 0.17)))
        ann <- c(ann, list(list(x = bp[["query_flood"]], y = 2.0 + 0.17 + 0.01, xref = "x", yref = "y", text = "the knee",
                                showarrow = TRUE, arrowhead = 0, arrowwidth = 2.5, arrowcolor = VIZ$ink, ax = 62, ay = -52,
                                xanchor = "left", font = list(family = FONT_STACK, size = 18, color = VIZ$ink),
                                bgcolor = "rgba(0,0,0,0)")))
      }
      p |> viz_layout(x = list(title = "Packet rate (packets/s)", tickformat = ",.0f"),
                      y = log_axis("Response time (ms, log scale)"),
                      shapes = shapes, annotations = ann)
    })

    go <- shiny::reactiveVal(NULL)
    for (tab in c("modellab", "console", "live", "analyst", "data")) local({
      t <- tab
      shiny::observeEvent(input[[paste0("go_", t)]], go(list(tab = t, at = Sys.time())))
    })
    shiny::observeEvent(input$go_console2, go(list(tab = "console", at = Sys.time())))
    list(go = go, demo = shiny::reactive(input$demo))
  })
}
