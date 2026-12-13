live_verdict <- function(tr, sla) {
  ifelse(tr$saturated, "saturated",
         ifelse(tr$prediction > sla, "breach",
                ifelse(tr$conf_upr > sla, "risk", "ok")))
}

live_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  htmltools::tagList(
  page_head("Live attack", "Replay a flood. Watch the warning fire.", course = "Section 9 · Early warning"),
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      open = list(desktop = "open", mobile = "closed"), width = 300, title = "Attack replay",
      shiny::radioButtons(ns("type"), "Attack type", choices = stats::setNames(names(ATTACK_LABELS), ATTACK_LABELS)),
      shiny::sliderInput(ns("sla"), "SLA target (ms)", min = 20, max = 400, value = 100, step = 5),
      htmltools::div(class = "d-flex gap-2 live-controls",
        shiny::actionButton(ns("play"), "Play", icon = shiny::icon("play"), class = "btn-primary"),
        shiny::actionButton(ns("pause"), "Pause", icon = shiny::icon("pause"), class = "btn-outline-secondary"),
        shiny::actionButton(ns("reset"), "Reset", icon = shiny::icon("rotate-left"), class = "btn-outline-secondary")),
      shiny::sliderInput(ns("speed"), "Playback speed", min = 1, max = 8, value = 4, step = 1, post = "x", ticks = FALSE)
    ),
    bslib::layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      bslib::value_box(title = "SLA verdict", value = shiny::uiOutput(ns("vb_status")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_status_sub"))),
                       showcase = shiny::uiOutput(ns("vb_status_icon")), showcase_layout = "top right", class = "vb"),
      bslib::value_box(title = "Attack traffic", value = shiny::textOutput(ns("vb_attack")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_attack_sub"))), class = "vb"),
      bslib::value_box(title = "CPU usage", value = shiny::textOutput(ns("vb_cpu")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_cpu_sub"))), class = "vb"),
      bslib::value_box(title = "Time", value = shiny::textOutput(ns("vb_time")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_time_sub"))), class = "vb")
    ),
    bslib::card(
      bslib::card_header("Response time: measured and predicted"),
      plotly::plotlyOutput(ns("rt"), height = "340px"),
      shiny::uiOutput(ns("lead_note")),
      howto(sprintf("Three simulated minutes, scored every 2 s by the %s.", MONITOR_SPECS[[lab$champion]]$label),
            "30 s of normal traffic, a 90 s ramp up to 125% of the server's capacity, 30 s at the peak, then the attack stops.",
            "Traffic here is counted in requests per second; the console's packet rate counts network packets, and one request takes several packets.")
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Early warning control chart"),
        plotly::plotlyOutput(ns("ewma"), height = "260px"),
        shiny::uiOutput(ns("ewma_note"))
      ),
      bslib::card(
        bslib::card_header("Attack traffic"),
        plotly::plotlyOutput(ns("traffic"), height = "260px")
      )
    )
  ))
}

live_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    idx <- shiny::reactiveVal(1)
    playing <- shiny::reactiveVal(FALSE)
    trace <- shiny::reactive({
      tr <- lab$live[lab$live$Attack_Type == input$type, ]
      tr[order(tr$Time), ]
    })

    ew <- lab$early_warning
    ew_now <- shiny::reactive(ew$replay[[input$type]])
    told <- shiny::reactiveValues(alarm = FALSE, saturated = FALSE)
    rewind <- function() { playing(FALSE); idx(1); told$alarm <- FALSE; told$saturated <- FALSE }

    autoplay <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$type, {
      rewind()
      if (autoplay()) { autoplay(FALSE); playing(TRUE) }
    })
    shiny::observeEvent(input$play, {
      if (idx() >= nrow(trace())) rewind()
      playing(TRUE)
    })
    shiny::observeEvent(input$pause, playing(FALSE))
    shiny::observeEvent(input$reset, rewind())

    shiny::observeEvent(idx(), {
      x <- now()
      r <- ew_now()
      if (!told$alarm && is.finite(r$alarm_time) && x$Time >= r$alarm_time) {
        told$alarm <- TRUE
        shiny::showNotification(sprintf("Early warning at %d s: %s is off its normal range.",
                                        round(r$alarm_time), lc(r$first_indicator)),
                                type = "warning", duration = 6)
      }
      if (!told$saturated && isTRUE(x$saturated)) {
        told$saturated <- TRUE
        shiny::showNotification(sprintf("Saturated at %d s: the queue is full and requests are being dropped.",
                                        round(x$Time)), type = "error", duration = 6)
      }
    })
    shiny::observe({
      shiny::req(playing())
      step <- ceiling(input$speed * 0.4)
      shiny::invalidateLater(round(1000 * step / input$speed))
      shiny::isolate(if (idx() < nrow(trace())) idx(min(nrow(trace()), idx() + step)) else playing(FALSE))
    })

    now <- shiny::reactive(trace()[idx(), ])
    shown <- shiny::reactive(trace()[seq_len(idx()), ])
    verdict_now <- shiny::reactive(live_verdict(now(), input$sla))

    output$vb_time <- shiny::renderText(sprintf("%d s", round(now()$Time)))
    output$vb_time_sub <- shiny::renderText({
      t <- now()$Time
      phase <- if (t <= 30) "normal" else if (t <= 120) "ramping up" else if (t <= 150) "at peak" else "stopped"
      sprintf("of 180 s: %s", phase)
    })
    output$vb_attack <- shiny::renderText(sprintf("%s requests/s", fmt_num(now()$Attack_Rate)))
    output$vb_attack_sub <- shiny::renderText(sprintf("+ %s legitimate requests/s", fmt_num(now()$Legit_Rate)))
    output$vb_cpu <- shiny::renderText(fmt_pct(now()$CPU_Usage, 0))
    output$vb_cpu_sub <- shiny::renderText({
      n <- now()$Active_Connections
      sprintf("%s %s open", fmt_num(n), if (fmt_num(n) == "1") "connection" else "connections")
    })
    output$vb_status <- shiny::renderUI(status_info(verdict_now())$label)
    output$vb_status_icon <- shiny::renderUI(server_glyph(verdict_now(), size = 64))
    output$vb_status_sub <- shiny::renderText({
      x <- now()
      if (x$saturated) sprintf("measured %s; %s of legit requests dropped", fmt_ms(x$Response_Time), fmt_pct(x$Legit_Failure_Pct))
      else sprintf("measured %s, predicted %s", fmt_ms(x$Response_Time), fmt_ms(x$prediction))
    })

    y_range <- shiny::reactive({
      tr <- trace()
      log10(c(5, max(c(tr$Response_Time, tr$conf_upr[!tr$saturated], input$sla), na.rm = TRUE) * 1.4))
    })

    sat_shapes <- function(tr) {
      s <- tr$Time[tr$saturated]
      lapply(s, function(t) list(type = "rect", xref = "x", yref = "paper", x0 = t - 2, x1 = t, y0 = 0, y1 = 1,
                                 fillcolor = VIZ$critical, opacity = 0.12, line = list(width = 0), layer = "below"))
    }

    output$rt <- plotly::renderPlotly({
      tr <- shown()
      valid <- is.finite(tr$prediction) & !tr$saturated
      stretch <- cumsum(!valid)
      p <- plotly::plot_ly()
      first <- TRUE
      for (g in unique(stretch[valid])) {
        s <- tr[valid & stretch == g, ]
        p <- p |>
          plotly::add_ribbons(x = s$Time, ymin = pmax(s$conf_lwr, 1), ymax = s$conf_upr, legendgroup = "band",
                              name = "95% conformal band", showlegend = first,
                              fillcolor = viz_band(ROLE$model, 0.2)$fillcolor, line = viz_band(ROLE$model)$line,
                              hoverinfo = "skip") |>
          plotly::add_lines(x = s$Time, y = s$prediction, legendgroup = "pred", name = "Predicted", showlegend = first,
                            line = viz_line(ROLE$model),
                            hovertemplate = "Predicted: %{y:.1f} ms<extra></extra>")
        first <- FALSE
      }
      p <- p |>
        plotly::add_trace(x = tr$Time, y = tr$Response_Time, type = "scatter", mode = "lines+markers",
                          name = "Measured", line = viz_line(ROLE$observed, 1.5), marker = viz_marker(ROLE$observed),
                          hovertemplate = "Measured: %{y:.1f} ms<extra></extra>")
      if (any(tr$saturated)) {
        k <- which(tr$saturated)[1]
        p <- p |> plotly::add_trace(x = rep(tr$Time[k], 3), y = rep(tr$Response_Time[k], 3), type = "scatter",
                                    mode = "none", fill = "toself", fillcolor = rgba(VIZ$critical, 0.35),
                                    name = "Saturated window", hoverinfo = "skip")
      }
      p |>
        viz_layout(hover = "x unified",
                   x = list(title = "Time (s)", range = c(0, 182), hoverformat = "t = %{x} s"),
                   y = log_axis("Response time (ms, log scale)", range = y_range()),
                   shapes = c(list(hline(input$sla, VIZ$critical, 1.5)), sat_shapes(tr), alarm_shape(tr)),
                   annotations = c(list(ref_label(sprintf("SLA %s", fmt_sla(input$sla)), x = 1, xref = "paper",
                                                  y = log10(input$sla), xanchor = "right", yanchor = "bottom")),
                                   alarm_label(tr)))
    })

    alarm_shape <- function(tr) {
      a <- ew_now()$alarm_time
      if (!is.finite(a) || max(tr$Time) < a) return(list())
      list(vline(a, VIZ$warn, 1.5, "dash"))
    }
    alarm_label <- function(tr) {
      a <- ew_now()$alarm_time
      if (!is.finite(a) || max(tr$Time) < a) return(list())
      list(ref_label(sprintf("Early warning (%d s)", round(a)), x = a, y = 1, yref = "paper", yanchor = "top",
                     font = list(color = VIZ$warn, size = VIZ_TXT$note)))
    }

    output$ewma <- plotly::renderPlotly({
      ch <- ew_now()$charts
      n <- idx()
      cols <- c(CPU_Usage = VIZ$s3, Packet_Rate = VIZ$s1)
      cap <- 3 * ew$L
      p <- plotly::plot_ly()
      for (v in names(ch)) {
        d <- ch[[v]][seq_len(n), ]
        mu <- ew$normal$mu[[v]]
        k <- seq_len(nrow(d))
        width <- ew$normal$sigma[[v]] * sqrt(ew$lambda / (2 - ew$lambda) * (1 - (1 - ew$lambda)^(2 * k)))
        zs <- pmin((d$z - mu) / width, cap)
        p <- p |> plotly::add_lines(x = d$Time, y = zs, name = PRETTY[[v]], line = viz_line(cols[[v]]),
                                    hovertemplate = paste0(PRETTY[[v]], ": %{y:.1f}<extra></extra>"))
      }
      p |> viz_layout(hover = "x unified", x = list(title = "Time (s)", range = c(0, 182), hoverformat = "t = %{x} s"),
                      y = list(title = "EWMA (standardised)", range = c(-3, cap * 1.05)),
                      shapes = list(hline(ew$L, VIZ$warn, 1.5, "dash")),
                      annotations = list(ref_label(sprintf("alarm limit L = %s", ew$L), x = 0, xref = "paper", y = ew$L)))
    })

    output$ewma_note <- shiny::renderUI({
      fa <- false_alarm_summary(ew$validation_rate, ew$validation_minutes)
      howto(sprintf("Standardised EWMA per indicator; the alarm fires above L = %s.", ew$L),
            sprintf(paste("Each line is an exponentially weighted moving average (weight %s) of one indicator, standardised by",
                          "its normal-traffic mean and spread; values are capped at %s for display. The limit L = %s was chosen on",
                          "an hour of simulated normal traffic, aiming for at most 1 false alarm per hour, and checked on another",
                          "%s minutes of separately simulated normal traffic: %s false alarms (a stretch this short still allows",
                          "up to about %.0f per hour, 95%% upper bound)."),
                    ew$lambda, 3 * ew$L, ew$L, round(fa$minutes), fa$count, fa$upper95))
    })

    output$traffic <- plotly::renderPlotly({
      tr <- shown()
      full <- trace()
      col <- ATTACK_COLORS[[input$type]]
      plotly::plot_ly(x = tr$Time, y = tr$Attack_Rate, type = "scatter", mode = "lines", fill = "tozeroy",
                      fillcolor = rgba(col, 0.12), line = viz_line(col),
                      name = "Attack requests/s", hovertemplate = "%{y:,.0f} attack requests/s<extra></extra>") |>
        viz_layout(hover = "x unified", x = list(title = "Time (s)", range = c(0, 182), hoverformat = "t = %{x} s"),
                   y = list(title = "Attack requests per second", range = c(0, max(full$Attack_Rate) * 1.1)), legend = FALSE,
                   shapes = sat_shapes(tr))
    })

    output$lead_note <- shiny::renderUI({
      tr <- trace()
      v <- live_verdict(tr, input$sla)
      model_warn <- tr$Time[which(v != "ok")[1]]
      breach <- tr$Time[which(tr$Response_Time > input$sla)[1]]
      r <- ew_now()
      ew_txt <- if (is.finite(r$alarm_time) && !is.na(breach) && r$alarm_time < breach) {
        sprintf("The early-warning detector alarms at %d s on %s, %d s before response time breaks the %s target at %d s.",
                round(r$alarm_time), lc(r$first_indicator), round(breach - r$alarm_time), fmt_sla(input$sla), round(breach))
      } else if (is.na(breach)) {
        sprintf("Measured response time never breaks the %s target in this replay.", fmt_sla(input$sla))
      } else ""
      at_alarm_txt <- if (is.finite(r$alarm_time) && !is.na(breach) && r$alarm_time < breach)
        sprintf("Response time is still %s at the alarm. ", fmt_ms(r$response_at_alarm)) else ""
      model_txt <- if (is.na(model_warn) || is.na(breach)) "" else if (model_warn < breach) {
        sprintf("The regression model first warns at %d s. ", round(model_warn))
      } else {
        sprintf(paste("The regression model's first warning comes at %d s, at or after the breach: it is a monitoring model that",
                      "tracks the present closely and cannot see ahead, likely because active connections only pile up once the",
                      "queue is already building. That is why the detector exists: it says 'traffic is no longer normal',",
                      "and the regression says how slow the server will be. "), round(model_warn))
      }
      cap <- if (is.finite(r$alarm_time) && !is.na(breach) && r$alarm_time < breach)
        sprintf("The detector alarms %d s before response time breaks the %s target.", round(breach - r$alarm_time), fmt_sla(input$sla))
      else if (is.na(breach)) sprintf("Response time never breaks the %s target in this replay.", fmt_sla(input$sla))
      else NULL
      htmltools::tagList(
      if (!is.null(cap)) fig_cap(cap),
      howto(ew_txt,
            paste0(at_alarm_txt, model_txt),
            "Red-shaded windows are saturated: at least 1% of legitimate users' requests were dropped because the queue was full. That is outside the steady state the models describe, so no prediction is drawn there. The band is the split-conformal interval. The lead times come from one replay per attack type."))
    })

    list(play = function(type) {
      if (identical(shiny::isolate(input$type), type)) {
        rewind()
        playing(TRUE)
      } else {
        autoplay(TRUE)
        shiny::updateRadioButtons(session, "type", selected = type)
      }
    })
  })
}
