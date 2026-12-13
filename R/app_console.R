console_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  r <- lab$mahal$ranges
  start <- lab$presets[lab$presets$Preset == "Moderate GET flood", ]
  model_choices <- stats::setNames(INTERVAL_MODELS,
                                   vapply(INTERVAL_MODELS, function(m) MONITOR_SPECS[[m]]$label, character(1)))
  htmltools::tagList(
  page_head("Attack console", "Set the traffic. Read the verdict.", course = "Section 4 · Matrix OLS"),
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      open = list(desktop = "open", mobile = "closed"), width = 320, title = "Network indicators",
      shiny::selectInput(ns("preset"), "Scenario",
                         choices = c("Choose a scenario" = "", lab$presets$Preset)),
      shiny::sliderInput(ns("pr"), "Packet rate (packets/s)", min = 1000,
                         max = ceiling(r[2, "Packet_Rate"] * 1.08 / 500) * 500,
                         value = round(start$Packet_Rate), step = 50, ticks = FALSE),
      shiny::sliderInput(ns("bw"), "Bandwidth (Mbit/s of traffic)", min = 5,
                         max = ceiling(r[2, "Bandwidth"] * 1.1),
                         value = round(start$Bandwidth, 1), step = 0.5, ticks = FALSE),
      shiny::sliderInput(ns("conn"), "Active connections", min = 0,
                         max = ceiling(r[2, "Active_Connections"] * 1.15),
                         value = round(start$Active_Connections, 1), step = 0.5, ticks = FALSE),
      shiny::sliderInput(ns("cpu"), "CPU usage (%)", min = 10, max = 100,
                         value = round(start$CPU_Usage, 1), step = 0.5, ticks = FALSE),
      shiny::hr(),
      shiny::selectInput(ns("attack"), "Attack type",
                         choices = stats::setNames(names(ATTACK_LABELS), ATTACK_LABELS)),
      shiny::sliderInput(ns("sla"), "SLA target (ms)", min = 20, max = 400, value = 100, step = 5, ticks = FALSE),
      shiny::selectInput(ns("model"), "Model", choices = model_choices, selected = lab$champion)
    ),
    shiny::uiOutput(ns("warning")),
    bslib::layout_columns(
      fill = FALSE, col_widths = c(3, 3, 3, 3),
      bslib::value_box(title = "SLA verdict", value = shiny::uiOutput(ns("vb_status")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_status_sub"))),
                       showcase = shiny::uiOutput(ns("vb_status_icon")), showcase_layout = "top right", class = "vb"),
      bslib::value_box(title = "Predicted response time", value = htmltools::tagAppendAttributes(shiny::textOutput(ns("vb_pred")), class = "roll"),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_pred_sub"))), class = "vb"),
      bslib::value_box(title = "Server load", value = htmltools::tagAppendAttributes(shiny::textOutput(ns("vb_load")), class = "roll"),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_load_sub"))), class = "vb"),
      bslib::value_box(title = "Traffic headroom", value = shiny::textOutput(ns("vb_head")),
                       htmltools::div(class = "vb-sub", shiny::textOutput(ns("vb_head_sub"))), class = "vb")
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("95% prediction intervals"),
        plotly::plotlyOutput(ns("intervals"), height = "300px"),
        shiny::uiOutput(ns("intervals_note")),
        howto("Each bar should contain the true response time 95% of the time; coverage is measured on unseen test runs.",
              paste0("The classical interval assumes the model's error distribution is exactly right; the bootstrap one refits the model ",
                     "on resampled runs; the conformal one is built from the model's errors on held-out calibration runs, which gives a ",
                     "95% coverage guarantee on average over all runs (not for every input).",
                     " SLA = service-level agreement, the maximum acceptable response time."),
              "Breach: the prediction is above the SLA. At risk: only the 95% upper bound is above it.")
      ),
      bslib::card(
        bslib::card_header("Shapley contributions"),
        plotly::plotlyOutput(ns("why"), height = "300px"),
        shiny::uiOutput(ns("why_note"))
      )
    ),
    bslib::layout_columns(
      col_widths = c(5, 7),
      bslib::card(
        bslib::card_header("Rate-limit curve"),
        plotly::plotlyOutput(ns("headroom"), height = "380px"),
        shiny::uiOutput(ns("headroom_note"))
      ),
      bslib::card(
        bslib::card_header("Packet rate vs response time"),
        plotly::plotlyOutput(ns("packet"), height = "380px"),
        shiny::uiOutput(ns("packet_note")),
        howto("Dots are 25-second runs; curves are the fitted queueing law; dashed lines mark where each reaches the SLA.",
             paste0("Hollow circles are saturated runs (at least 1% of legitimate users' requests failed). Curves are the queueing law ",
                    "R = S / (1 - packet rate / limit), fitted per attack type. 'Beyond data' means that point lies past the ",
                    "highest packet rate observed for that attack, so it is an extrapolation of the fitted curve, not a measured ",
                    "limit. The expensive-query flood hurts at a far lower packet rate: packet rate alone is a misleading measure ",
                    "of how dangerous an attack is."))
      )
    )
  ))
}

console_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$preset, {
      shiny::req(input$preset)
      p <- lab$presets[lab$presets$Preset == input$preset, ]
      shiny::updateSliderInput(session, "pr", value = round(p$Packet_Rate))
      shiny::updateSliderInput(session, "bw", value = round(p$Bandwidth, 1))
      shiny::updateSliderInput(session, "conn", value = round(p$Active_Connections, 1))
      shiny::updateSliderInput(session, "cpu", value = round(p$CPU_Usage, 1))
      shiny::updateSelectInput(session, "attack", selected = p$Attack_Type)
    })

    nd <- shiny::debounce(shiny::reactive(scenario_frame(input$pr, input$bw, input$conn, input$cpu)), 200)

    study <- shiny::reactive(lab$studies[[input$model]])
    a <- shiny::reactive(assess_scenario(lab, nd(), input$sla, input$model))
    pred <- shiny::reactive(a()$prediction)
    ints <- shiny::reactive(a()$intervals)
    status <- shiny::reactive(a()$verdict)
    head <- shiny::reactive(scenario_headroom(lab, nd(), input$sla))

    output$warning <- shiny::renderUI({
      x <- a()
      msgs <- list()
      if (x$saturated) {
        msgs <- c(msgs, list(htmltools::tags$div(class = "alert alert-danger", role = "alert", bsicons::bs_icon("x-octagon-fill"),
          " CPU at 99.5% or more: the server is saturated. No steady-state model applies. Requests queue up and are dropped once the queue is full.")))
      }
      if (x$range$extrapolating) {
        why <- if (length(x$range$outside)) paste0("outside the training range for ", paste(PRETTY[x$range$outside], collapse = ", "))
               else "an unusual combination of values (the indicators normally move together)"
        msgs <- c(msgs, list(htmltools::tags$div(class = "alert alert-warning", role = "status", bsicons::bs_icon("exclamation-triangle-fill"),
          sprintf(" These inputs are %s: the prediction is an extrapolation.", why))))
      }
      if (x$below_floor) {
        msgs <- c(msgs, list(htmltools::tags$div(class = "alert alert-warning", role = "status", bsicons::bs_icon("exclamation-triangle-fill"),
          sprintf(" The %s predicts below %s ms, which is impossible; shown as %s ms. Polynomials bend sharply outside the data.",
                  lc(x$model_label), PRED_FLOOR_MS, PRED_FLOOR_MS))))
      }
      htmltools::tagList(msgs)
    })

    output$vb_pred <- shiny::renderText(fmt_ms(pred()))
    output$vb_pred_sub <- shiny::renderText({
      ci <- ints()$Conformal
      sprintf("95%% conformal range: %s to %s", fmt_ms(ci$lwr), fmt_ms(ci$upr))
    })
    output$vb_load <- shiny::renderText({
      if (a()$saturated) sprintf("≥ %s", fmt_pct(a()$busy_pct, 0)) else fmt_pct(a()$busy_pct, 0)
    })
    output$vb_load_sub <- shiny::renderText({
      if (a()$saturated) "busy: no spare capacity"
      else sprintf("busy; headroom %s", fmt_pct(100 - a()$busy_pct, 0))
    })
    output$vb_status <- shiny::renderUI(status_info(status())$label)
    output$vb_status_icon <- shiny::renderUI(server_glyph(status(), size = 64))
    output$vb_status_sub <- shiny::renderText(sprintf("Against the %s SLA", fmt_sla(input$sla)))
    output$vb_head <- shiny::renderText(headroom_text(head())$value)
    output$vb_head_sub <- shiny::renderText({
      h <- head()
      x <- a()
      sub <- headroom_text(h)$sub
      allows_growth <- !isTRUE(h$unreachable) && h$limit != "saturated_now" && !(h$limit == "sla" && isTRUE(h$headroom_upper_pct < 0))
      if (allows_growth && x$verdict == "breach") {
        paste0(sub, "; forecast may disagree")
      } else if (x$range$extrapolating) {
        paste0(sub, "; inputs outside data")
      } else sub
    })

    output$intervals <- plotly::renderPlotly({
      iv <- ints()
      cov <- study()$coverage
      cov <- cov[cov$band == "All test runs", ]
      df <- data.frame(method = names(iv),
                       lwr = vapply(iv, function(z) z$lwr, numeric(1)),
                       upr = vapply(iv, function(z) z$upr, numeric(1)))
      df$cover <- cov$coverage[match(df$method, cov$method)]
      df$label <- sprintf("%s  ·  %s coverage", df$method, fmt_pct(100 * df$cover, 0))
      df$label <- factor(df$label, levels = rev(df$label))
      xr <- log10(c(max(min(df$lwr, pred(), input$sla) * 0.8, 0.5), max(df$upr, pred(), input$sla) * 1.25))
      col <- unname(METHOD_COLORS[df$method])
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(df))) {
        p <- p |> plotly::add_segments(
          x = df$lwr[i], xend = df$upr[i], y = df$label[i], yend = df$label[i],
          line = list(color = col[i], width = 10), name = df$method[i],
          hovertemplate = sprintf("%s interval: %s to %s<extra></extra>", df$method[i], fmt_ms(df$lwr[i]), fmt_ms(df$upr[i])))
      }
      p |>
        plotly::add_markers(x = rep(pred(), nrow(df)), y = df$label, name = "Prediction",
                            marker = list(symbol = "line-ns", size = 22, color = VIZ$ink, line = list(color = VIZ$ink, width = 2.5)),
                            hovertemplate = sprintf("Prediction: %s<extra></extra>", fmt_ms(pred()))) |>
        plotly::add_text(x = df$upr, y = df$label, text = paste0("  ", fmt_ms(df$lwr), " to ", fmt_ms(df$upr)),
                         textposition = "middle right", cliponaxis = FALSE, showlegend = FALSE, hoverinfo = "skip",
                         textfont = list(color = VIZ$ink2, size = 11)) |>
        viz_layout(x = log_axis("Response time (ms, log scale)", range = xr),
                   y = list(title = NULL, showgrid = FALSE), legend = FALSE,
                   shapes = list(vline(input$sla, VIZ$critical, 1.5)),
                   annotations = list(ref_label(sprintf("SLA %s", fmt_sla(input$sla)), x = log10(input$sla), y = 1.02,
                                                yref = "paper", xanchor = "center")),
                   margin = list(l = 8, r = 90, t = 36, b = 8))
    })

    output$intervals_note <- shiny::renderUI({
      cov <- study()$coverage
      cv <- cov$coverage[cov$band == "All test runs" & cov$method == "Conformal"]
      if (length(cv) == 1 && is.finite(cv))
        fig_cap(sprintf("The conformal bar held the true time in %s of unseen runs.", fmt_pct(100 * cv, 0)))
    })

    shap <- shiny::reactive(scenario_shapley(lab, nd(), input$model))
    output$why <- plotly::renderPlotly({
      sh <- shap()
      ph <- sh$contributions
      ord <- order(-abs(ph))
      lab_x <- c("Average run", unname(PRETTY[names(ph)[ord]]), "This input")
      y <- c(sh$baseline, unname(ph[ord]), sh$prediction)
      txt <- c(fmt_ms(sh$baseline), sprintf("%+.1f ms", ph[ord]), fmt_ms(sh$prediction))
      plotly::plot_ly(type = "waterfall", orientation = "h", y = factor(lab_x, levels = lab_x), x = y,
                      measure = c("absolute", rep("relative", length(ph)), "total"),
                      text = txt, textposition = "outside", textfont = list(color = VIZ$ink, size = 11),
                      cliponaxis = FALSE, connector = list(line = list(color = VIZ$axis, width = 1)),
                      increasing = list(marker = list(color = VIZ$div_pos)),
                      decreasing = list(marker = list(color = VIZ$div_neg)),
                      totals = list(marker = list(color = VIZ$neutral)),
                      hovertemplate = "%{y}: %{text}<extra></extra>") |>
        viz_layout(y = list(title = NULL, showgrid = FALSE, autorange = "reversed", tickfont = list(color = VIZ$ink2, size = 11)),
                   x = list(title = "Response time (ms)", rangemode = "tozero"),
                   legend = FALSE, margin = list(l = 10, r = 40, t = 16, b = 10))
    })
    output$why_note <- shiny::renderUI({
      sh <- shap()
      top <- names(sort(-abs(sh$contributions)))[1]
      htmltools::tagList(
      fig_cap(sprintf("%s adds the most, %+.1f ms; all bars sum to %s.", PRETTY[[top]], sh$contributions[[top]], fmt_ms(sh$prediction))),
      howto(sprintf("Red bars push this input slower, blue faster; together they add up exactly to the prediction (%s).",
                    fmt_ms(sh$prediction)),
            sprintf("Starting from the average prediction over 100 real runs (%s), each bar is one indicator's Shapley contribution. ",
                    fmt_ms(sh$baseline)),
            "Shapley values describe the model, not proven causes: the indicators move together, so credit is shared. ",
            paste0("More packets at the same number of open connections means requests are finishing faster (by Little's law, ",
                   "connections = request rate x response time), so packet rate can push the prediction down.")))
    })

    output$headroom <- plotly::renderPlotly({
      h <- head()
      cv <- h$curve
      cv$pct <- 100 * cv$scale
      hov <- sprintf("%s of current traffic<br>Forecast: %s (95%% up to %s)<br>CPU %s<extra></extra>",
                     fmt_pct(cv$pct, 0), fmt_ms(cv$response), fmt_ms(cv$upper), fmt_pct(cv$CPU_Usage, 0))
      shapes <- list(hline(input$sla, VIZ$critical, 1.5))
      ann <- list(list(x = 0, xref = "paper", y = input$sla, yref = "y", xanchor = "left", yanchor = "bottom",
                       text = sprintf("SLA %s", fmt_sla(input$sla)), showarrow = FALSE, font = list(color = VIZ$ink2, size = 11)))
      if (any(cv$scale == 1)) {
        ann <- c(ann, list(ref_label("Now", x = 100, y = 1, yref = "paper", xanchor = "center")))
      }
      if (!is.na(h$scale_upper) && !isTRUE(h$unreachable)) {
        shapes <- c(shapes, list(vline(100 * h$scale_upper, VIZ$s3, 1.5, "dash")))
        ann <- c(ann, list(ref_label(headroom_text(h)$value, x = 100 * h$scale_upper, y = 0.97, yref = "paper", yanchor = "top",
                                     xanchor = if (h$scale_upper > 1.25) "right" else "left", font = list(color = VIZ$ink))))
      }
      st <- lab$stable
      beyond <- cv$scale > 1 & (cv$Packet_Rate > max(st$Packet_Rate) | cv$Bandwidth > max(st$Bandwidth))
      if (any(beyond)) {
        bx <- 100 * min(cv$scale[beyond])
        shapes <- c(shapes, list(vline(bx, VIZ$ink2, 1, "dot")))
        ann <- c(ann, list(ref_label("beyond data", x = bx, y = 0.86, yref = "paper", xanchor = "right", yanchor = "top")))
      }
      sat_x <- 100 * h$saturation_scale
      if (is.finite(sat_x) && sat_x <= 160) {
        shapes <- c(shapes, list(list(type = "rect", xref = "x", yref = "paper", x0 = sat_x, x1 = 160, y0 = 0, y1 = 1,
                                      fillcolor = "rgba(220,60,61,0.10)", line = list(width = 0))))
        ann <- c(ann, list(ref_label("CPU<br>saturated", x = min(sat_x + 2, 150), y = 0.7, yref = "paper", yanchor = "top")))
      }
      plotly::plot_ly(cv, x = ~pct) |>
        plotly::add_ribbons(ymin = ~lower, ymax = ~upper, name = "95% conformal band", hoverinfo = "skip",
                            fillcolor = viz_band(ROLE$model)$fillcolor, line = list(width = 0)) |>
        plotly::add_lines(y = ~response, name = "Forecast", line = viz_line(ROLE$model),
                          text = hov, hovertemplate = "%{text}") |>
        viz_layout(x = list(title = "Traffic (% of current)", range = c(30, 160), ticksuffix = "%"),
                   y = list(title = "Response time (ms)", rangemode = "tozero"), legend = FALSE,
                   shapes = shapes, annotations = ann, hover = "x unified",
                   margin = list(l = 10, r = 16, t = 28, b = 10))
    })
    output$headroom_note <- shiny::renderUI({
      h <- head()
      ht <- headroom_text(h)
      htmltools::tagList(
      fig_cap(if (.n_words(ht$sentence) <= 20) ht$sentence else sprintf("Headroom to the SLA: %s.", ht$value)),
      howto(htmltools::strong(ht$sentence),
            paste0("The line is the forecast and the shaded band its 95% conformal interval. Left of 100% is a rate limit, right of it a ",
                   "heavier attack. Scaling all traffic moves packet rate and bandwidth in proportion, and CPU by the utilisation law ",
                   "(CPU load = arrival rate x work per request). Past the 'beyond data' label the scaled traffic exceeds every ",
                   "observed run, so the curve and band are model-based extrapolations without a coverage guarantee."),
            paste0("This uses the forecast-track GAM, which leaves out active connections: connections are a consequence of ",
                   "slowness (Little's law), so a model that uses them cannot answer a what-if about traffic. Its numbers ",
                   "therefore differ slightly from the prediction above.")))
    })

    breaking <- shiny::reactive(breaking_point(lab$full_fits$packet$theta, lab$full_fits$packet$smear, input$sla))
    output$packet_note <- shiny::renderUI({
      bp <- unlist(breaking())
      bp <- bp[is.finite(bp) & bp > 0]
      if (!length(bp)) return(NULL)
      at <- names(bp)[which.min(bp)]
      fig_cap(sprintf("The %s reaches the SLA first, at %s packets/s.", lc(ATTACK_LABELS[[at]]), format(round(bp[[at]]), big.mark = ",")))
    })
    output$packet <- plotly::renderPlotly({
      runs <- lab$runs
      grid <- lab$packet_grid
      bp <- breaking()
      p <- plotly::plot_ly()
      for (at in names(ATTACK_LABELS)) {
        st <- runs[runs$Attack_Type == at & !runs$Saturated, ]
        sat <- runs[runs$Attack_Type == at & runs$Saturated, ]
        hov <- paste0(ATTACK_LABELS[[at]], "<br>Packet rate: %{x:,.0f} packets/s<br>Response time: %{y:.1f} ms<extra></extra>")
        p <- p |>
          plotly::add_markers(data = st, x = ~Packet_Rate, y = ~Response_Time, name = ATTACK_LABELS[[at]],
                              legendgroup = at, hovertemplate = hov,
                              marker = viz_marker(ATTACK_COLORS[[at]], opacity = 0.8)) |>
          plotly::add_markers(data = sat, x = ~Packet_Rate, y = ~Response_Time, legendgroup = at,
                              showlegend = FALSE, hovertemplate = sub("<extra>", " (saturated)<extra>", hov),
                              marker = list(symbol = "circle-open", color = ATTACK_COLORS[[at]], size = 8,
                                            line = list(width = 1.5, color = ATTACK_COLORS[[at]]))) |>
          plotly::add_lines(data = grid[grid$Attack_Type == at, ], x = ~Packet_Rate, y = ~Response_Time,
                            legendgroup = at, showlegend = FALSE, hoverinfo = "skip",
                            line = viz_line(ATTACK_COLORS[[at]]))
      }
      p <- p |>
        plotly::add_markers(x = nd()$Packet_Rate, y = pred(), name = "Your input",
                            marker = list(symbol = "diamond", size = 14, color = VIZ$ink, line = list(color = VIZ$surface, width = 2)),
                            hovertemplate = "Your input: %{x:,.0f} packets/s, %{y:.1f} ms<extra></extra>")
      shapes <- list(hline(input$sla, VIZ$critical, 1.5))
      ann <- list(ref_label(sprintf("SLA %s", fmt_sla(input$sla)), x = 0, y = log10(input$sla), xref = "paper"))
      k <- 0
      for (at in names(bp)) {
        if (bp[[at]] > 0) {
          beyond <- bp[[at]] > lab$observed_max_pr[[at]]
          shapes <- c(shapes, list(vline(bp[[at]], ATTACK_COLORS[[at]], 1, "dash")))
          ann <- c(ann, list(ref_label(sprintf("reaches SLA (fitted%s)", if (beyond) ", beyond data" else ""),
                                       x = bp[[at]], y = 0.98 - 0.07 * k, yref = "paper", yanchor = "top", xanchor = "right",
                                       font = list(color = ATTACK_COLORS[[at]], size = 11))))
          k <- k + 1
        }
      }
      p |> viz_layout(x = list(title = "Packet rate (packets/s)", tickformat = ",.0f"),
                      y = log_axis("Response time (ms, log scale)"),
                      shapes = shapes, annotations = ann,
                      margin = list(l = 10, r = 16, t = 36, b = 10))
    })

    list(scenario = nd, sla = shiny::reactive(input$sla), model = shiny::reactive(input$model),
         attack = shiny::reactive(input$attack))
  })
}
