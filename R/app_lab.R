TRACK_LABELS <- c(monitor = "Monitoring: how slow is the server now?",
                  forecast = "Forecasting: how slow will it get?")

track_specs <- function(track) if (track == "monitor") MONITOR_SPECS else FORECAST_SPECS

fmt_p <- function(p) ifelse(p < 1e-4, "< 0.0001", sprintf("%.4f", p))

lowess_df <- function(x, y) {
  lw <- stats::lowess(x, y, f = 0.3, iter = 0)
  data.frame(x = lw$x, y = lw$y)
}

modellab_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_head("Model lab", "Ten models. One scoreboard, tested on heavier load.", course = "Sections 6 to 8"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        open = list(desktop = "open", mobile = "closed"), width = 320, title = "Model ladder",
        shiny::radioButtons(ns("track"), "Track",
                            choices = stats::setNames(names(TRACK_LABELS), TRACK_LABELS)),
        shiny::selectInput(ns("stress_model"), "Stress-test model", choices = NULL)
      ),
      bslib::layout_columns(
        col_widths = c(7, 5),
        bslib::card(
          bslib::card_header("Error inside vs beyond the training range"),
          plotly::plotlyOutput(ns("dumbbell"), height = "400px"),
          shiny::uiOutput(ns("dumbbell_note")),
          shiny::uiOutput(ns("track_note"))
        ),
        bslib::card(
          bslib::card_header("Stress test: predicted vs measured"),
          plotly::plotlyOutput(ns("stress"), height = "400px"),
          shiny::uiOutput(ns("stress_note"))
        )
      ),
      bslib::card(
        bslib::card_header("Cross-validation and stress test"),
        DT::DTOutput(ns("table"), fill = FALSE),
        howto("RMSE and MAE in ms. Bias = predicted minus measured; negative means too optimistic about heavy load.",
              paste0("'Tied with best' marks models whose cross-validated RMSE is within one standard error of the best, so they are ",
                     "statistically tied with it (the standard error is computed across the 10 folds within each repeat, then averaged)."),
              paste0("The random forest is a machine-learning benchmark: strong inside the data, but trees cannot predict beyond the ",
                     "largest response time they were trained on, so it under-predicts heavy load in the stress test."),
              paste0("Rung numbers are shared by both tracks, so the forecasting ladder skips rungs that have no forecasting ",
                     "version; 4b and 4c are the two operational-law variants."))
      ),
      page_section("Interval coverage",
        bslib::card(
          DT::DTOutput(ns("coverage"), fill = FALSE),
          shiny::uiOutput(ns("coverage_note"))
        ),
        note = sprintf("%d random splits", lab$coverage_split_seeds))
    )
  )
}

modellab_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    results <- shiny::reactive({
      cvs <- lab$cv_summary[[input$track]]
      ex <- lab$extrap[[input$track]]$metrics
      out <- merge(cvs, ex[c("model", "rmse", "mape", "bias")], by = "model", all.x = TRUE,
                   suffixes = c("", "_ex"))
      specs <- if (input$track == "monitor") MONITOR_SPECS else FORECAST_SPECS
      out$rung <- vapply(out$model, function(m) specs[[m]]$rung %||% NA_real_, numeric(1))
      out[order(out$rung), ]
    })

    shiny::observeEvent(input$track, {
      r <- results()
      r <- r[is.finite(r$mape_ex), ]
      r <- r[order(r$mape_ex), ]
      shiny::updateSelectInput(session, "stress_model", choices = stats::setNames(r$model, r$label),
                               selected = r$model[1])
    })

    output$track_note <- shiny::renderUI({
      if (input$track == "monitor") {
        howto("Monitoring models use all four indicators and are very accurate.",
              paste0("By Little's law (connections = request rate x response time), active connections is a symptom of ",
                     "slowness, so it is only known once the server is already slow."))
      } else {
        howto("Forecasting models leave out active connections; they are less accurate.",
              paste0("Connections only rise once the server is slow. Lower accuracy is the price of answering 'how slow will it ",
                     "get?'. The operational-law models also use the request rate from the access log."))
      }
    })

    output$dumbbell_note <- shiny::renderUI({
      cut <- lab$extrap[[input$track]]$cpu_cut
      r <- results()
      r <- r[is.finite(r$mape_ex), ]
      b <- r[which.min(r$mape_ex), ]
      htmltools::tagList(
      if (nrow(b) == 1) fig_cap(sprintf("%s stays closest on unseen heavy load: stress MAPE %.1f%%, cross-validation %.1f%%.",
                                        b$label, b$mape_ex, b$mape)),
      howto("MAPE on a log scale. Grey dots: cross-validation. Green diamonds: stress test on heavier load.",
            sprintf(paste0("Grey dots: 10-fold cross-validation, repeated 5 times, on all %d steady-state runs. Green diamonds: each model is ",
                           "trained only on runs below %d%% CPU and asked to predict the heavier runs it has never seen."),
                    nrow(lab$stable), cut)))
    })

    output$coverage_note <- shiny::renderUI({
      cs <- lab$coverage_splits
      hi <- cs[cs$band == "High load (CPU > 80%)", ]
      lab_of <- function(m) MONITOR_SPECS[[m]]$label
      ch <- hi[hi$model == lab$champion & hi$method == "Conformal", ]
      howto(sprintf("Mean and 10th-percentile coverage over %d random re-splits of the same runs.", lab$coverage_split_seeds),
            sprintf(paste0("One split is one draw of luck: the high-load band holds only about %.0f test runs. The whole interval ",
                           "study is repeated on random re-splits of the same %d runs (they overlap, so they show split-to-split ",
                           "variation, not independent replications). '10th pct' is the 10th percentile of coverage across splits."),
                    mean(hi$mean_n), sum(lab$split_sizes)),
            paste0("A conformal interval is built from the model's errors on a held-out calibration set; it guarantees at least 95% ",
                   "coverage on average over all runs (Lei et al. 2018) if new runs resemble the calibration runs, but not inside ",
                   "each load band. Bootstrap intervals refit the model on resampled runs."),
            if (nrow(ch) == 1) sprintf("Under heavy load the %s with conformal intervals has mean coverage %.1f%%; a bad split (10th percentile) drops to %.1f%%.",
                                       lab_of(lab$champion), 100 * ch$mean_coverage, 100 * ch$p10_coverage))
    })

    output$dumbbell <- plotly::renderPlotly({
      r <- results()
      r <- r[order(-ifelse(is.finite(r$mape_ex), r$mape_ex, r$mape)), ]
      r$label <- factor(r$label, levels = r$label)
      seg <- r[is.finite(r$mape_ex), ]
      p <- plotly::plot_ly()
      for (i in seq_len(nrow(seg))) {
        p <- p |> plotly::add_segments(x = seg$mape[i], xend = seg$mape_ex[i], y = seg$label[i], yend = seg$label[i],
                                       line = viz_line(rgba(VIZ$neutral, 0.6), 2), showlegend = FALSE, hoverinfo = "skip")
      }
      p |>
        plotly::add_markers(data = r, x = ~mape, y = ~label, name = "Cross-validation",
                            marker = viz_marker(ROLE$context),
                            hovertemplate = "%{y}<br>Cross-validation MAPE: %{x:.1f}%<extra></extra>") |>
        plotly::add_markers(data = seg, x = ~mape_ex, y = ~label, name = "Stress test (unseen heavy load)",
                            marker = viz_marker(ROLE$model, size = 10, symbol = "diamond"),
                            hovertemplate = "%{y}<br>Stress-test MAPE: %{x:.1f}%<extra></extra>") |>
        viz_layout(x = log_axis("MAPE (%, log scale)", ticks = c(1, 2, 5, 10, 20, 50, 100, 200, 500)),
                   y = list(title = NULL, showgrid = FALSE))
    })

    output$stress <- plotly::renderPlotly({
      shiny::req(input$stress_model)
      pts <- lab$extrap[[input$track]]$points
      pts <- pts[pts$model == input$stress_model, ]
      shiny::req(nrow(pts) > 0)
      lims <- range(c(pts$Response_Time, pts$prediction), na.rm = TRUE)
      lims <- c(max(lims[1] * 0.8, 1), lims[2] * 1.25)
      plotly::plot_ly() |>
        plotly::add_lines(x = lims, y = lims, line = viz_line(VIZ$axis, 1), hoverinfo = "skip",
                          showlegend = FALSE) |>
        plotly::add_markers(data = pts, x = ~Response_Time, y = ~prediction, text = ~CPU_Usage,
                            marker = viz_marker(ROLE$model),
                            hovertemplate = "Measured: %{x:.1f} ms<br>Predicted: %{y:.1f} ms<br>CPU: %{text:.1f}%<extra></extra>",
                            showlegend = FALSE) |>
        viz_layout(x = log_axis("Measured response time (ms, log scale)", range = log10(lims)),
                   y = log_axis("Predicted (ms, log scale)", range = log10(lims)), legend = FALSE,
                   annotations = list(ref_label("perfect prediction", lims[2], lims[2], xanchor = "right")))
    })

    output$stress_note <- shiny::renderUI({
      shiny::req(input$stress_model)
      m <- lab$extrap[[input$track]]$metrics
      m <- m[m$model == input$stress_model, ]
      shiny::req(nrow(m) == 1)
      ex <- lab$extrap[[input$track]]
      htmltools::tagList(
        fig_cap(sprintf("%s on %d heavier runs: MAPE %.1f%%, bias %+.1f ms.", m$label, ex$n_test, m$mape, m$bias)),
        howto(sprintf("Trained on %d runs below %d%% CPU, then tested on %d heavier runs.", ex$n_train, ex$cpu_cut, ex$n_test),
              "Below the diagonal: under-prediction (the model thinks the server is faster than it is)."))
    })

    output$table <- DT::renderDT({
      r <- results()
      df <- data.frame(
        Rung = rung_label(r$rung), Model = r$label,
        `CV RMSE` = sprintf("%.2f ± %.2f", r$rmse, r$rmse_se),
        `CV MAE` = sprintf("%.2f", r$mae), `CV MAPE` = sprintf("%.1f%%", r$mape),
        `Tied with best` = ifelse(r$within_1se, "Yes", ""),
        `Stress RMSE` = ifelse(is.finite(r$rmse_ex), sprintf("%.1f", r$rmse_ex), "not run"),
        `Stress MAPE` = ifelse(is.finite(r$mape_ex), sprintf("%.1f%%", r$mape_ex), "not run"),
        `Stress bias` = ifelse(is.finite(r$bias), sprintf("%+.1f", r$bias), ""),
        check.names = FALSE)
      dark_table(df, page_length = 12, ordering = TRUE,
                 columnDefs = list(list(className = "dt-right", targets = c(2, 3, 4, 6, 7, 8))))
    })

    output$coverage <- DT::renderDT({
      cs <- lab$coverage_splits
      keep <- c("All test runs", "High load (CPU > 80%)")
      cs <- cs[cs$band %in% keep, ]
      wide <- do.call(rbind, lapply(split(cs, paste(cs$model, cs$method)), function(x) {
        a <- x[x$band == keep[1], ]
        h <- x[x$band == keep[2], ]
        data.frame(Model = MONITOR_SPECS[[x$model[1]]]$label, Interval = x$method[1],
                   `All runs: mean` = fmt_pct(100 * a$mean_coverage), `All runs: 10th pct` = fmt_pct(100 * a$p10_coverage),
                   `High load: mean` = fmt_pct(100 * h$mean_coverage), `High load: 10th pct` = fmt_pct(100 * h$p10_coverage),
                   `Median width` = sprintf("%.1f ms", a$median_width), check.names = FALSE)
      }))
      wide <- wide[order(match(wide$Model, vapply(INTERVAL_MODELS, function(m) MONITOR_SPECS[[m]]$label, "")),
                         match(wide$Interval, c("Classical", "Bootstrap", "Conformal"))), ]
      dark_table(wide, page_length = 9, ordering = FALSE,
                 columnDefs = list(list(className = "dt-right", targets = 2:6)))
    })
  })
}

diagnostics_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  choices <- stats::setNames(names(lab$diagnostics), vapply(lab$diagnostics, function(d) d$label, character(1)))
  shiny::tagList(
    page_head("Diagnostics", "Does the straight-line model deserve trust?", course = "Section 6"),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        open = list(desktop = "open", mobile = "closed"), width = 300, title = "Regression diagnostics",
        shiny::radioButtons(ns("model"), "Model", choices = choices),
        shiny::uiOutput(ns("fit_stats"))
      ),
      bslib::card(
        bslib::card_header("Assumption checker"),
        basics_style(),
        shiny::uiOutput(ns("assumptions")),
        howto("Checks for models fitted by ordinary least squares.",
              "Read the assumption tests for the selected model: where a test is rejected, the ladder needed a richer model or robust (HC3) standard errors.",
              "Green passes, amber needs a look, red fails. Each light has an icon and a word.",
              "Amber is p below 0.05 and red is p below 0.001, because with this many runs even tiny departures are rejected. The VIF cut-offs are 5 and 10. These checks always use the steady-state multiple regression; the selected model is read in the tests and plots below.")
      ),
      bslib::card(
        bslib::card_header("Assumption tests"),
        shiny::uiOutput(ns("tests"))
      ),
      grid_main(
        bslib::card(bslib::card_header("Residuals vs fitted"), plotly::plotlyOutput(ns("rvf"), height = "340px"),
                    howto("Curve: missed nonlinearity. Funnel: non-constant variance.", "A flat cloud around zero shows no sign of a wrong shape.")),
        bslib::card(bslib::card_header("Variance inflation factors"), plotly::plotlyOutput(ns("vif"), height = "340px"),
                    howto("VIF above 5 (10 is severe) means a predictor is largely explained by the others.",
                         "That inflates the uncertainty of its coefficient. Packet rate and bandwidth carry almost the same information. Polynomial terms are grouped (generalised VIF)."))
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        bslib::card(bslib::card_header("Normal Q-Q"), plotly::plotlyOutput(ns("qq"), height = "220px"),
                    howto("Bending at the ends means heavy tails.", "Points near the line are consistent with normal errors. Classical prediction intervals ignore heavy tails.")),
        bslib::card(bslib::card_header("Scale-location"), plotly::plotlyOutput(ns("sl"), height = "220px"),
                    howto("A rising trend means the error spread grows with the prediction (heteroscedasticity).")),
        bslib::card(bslib::card_header("Residuals vs leverage"), plotly::plotlyOutput(ns("lev"), height = "220px"),
                    howto("Amber: Cook's distance above 4/n.", "Runs with high leverage and large residuals pull the fit."))
      ),
      bslib::card(bslib::card_header("Coefficients: OLS vs HC3"), DT::DTOutput(ns("coefs"), fill = FALSE),
                  howto("HC3 standard errors stay valid when the variance is not constant; where they are much larger, OLS p-values overstate the evidence."))
    )
  )
}

diagnostics_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    dg <- shiny::reactive(lab$diagnostics[[input$model]])

    output$fit_stats <- shiny::renderUI({
      d <- dg()
      htmltools::div(class = "fit-stats",
        htmltools::div(htmltools::span("R²"), htmltools::strong(sprintf("%.3f", d$r2))),
        htmltools::div(htmltools::span("Adjusted R²"), htmltools::strong(sprintf("%.3f", d$adj_r2))),
        if (input$model == "loglin") note("R² is on the log scale, so it is not comparable with the other two."))
    })

    output$assumptions <- shiny::renderUI(assumption_checker_ui(basics_assumptions(lab)))

    output$tests <- shiny::renderUI({
      t <- dg()$tests
      rows <- lapply(seq_len(nrow(t)), function(i) {
        bad <- t$p_value[i] < 0.05
        htmltools::tags$tr(
          htmltools::tags$td(t$test[i]),
          htmltools::tags$td(class = "num", sprintf("%.3f", t$statistic[i])),
          htmltools::tags$td(class = "num", fmt_p(t$p_value[i])),
          htmltools::tags$td(htmltools::tags$span(class = "status-chip",
            style = sprintf("--chip:%s", if (bad) VIZ$warn else VIZ$good),
            bsicons::bs_icon(if (bad) "exclamation-triangle-fill" else "check-circle-fill"),
            if (bad) "Rejected" else "Not rejected")),
          htmltools::tags$td(class = "meaning", if (bad) t$meaning_if_small[i] else "No evidence of a problem (5% level)."))
      })
      htmltools::tags$table(class = "table table-sm diag-table",
        htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Test"), htmltools::tags$th(class = "num", "Statistic"),
          htmltools::tags$th(class = "num", "p-value"), htmltools::tags$th("Result"), htmltools::tags$th("What it means"))),
        htmltools::tags$tbody(rows))
    })

    trend_plot <- function(x, y, xlab, ylab, ref = NULL) {
      lw <- lowess_df(x, y)
      p <- plotly::plot_ly() |>
        plotly::add_markers(x = x, y = y, marker = viz_marker(ROLE$context, opacity = 0.7),
                            hovertemplate = paste0(xlab, ": %{x:.2f}<br>", ylab, ": %{y:.2f}<extra></extra>")) |>
        plotly::add_lines(x = lw$x, y = lw$y, line = viz_line(ROLE$model, 2), hoverinfo = "skip")
      ann <- list(ref_label("trend", utils::tail(lw$x, 1), utils::tail(lw$y, 1)))
      viz_layout(p, x = list(title = xlab), y = list(title = ylab), legend = FALSE,
                 shapes = if (!is.null(ref)) list(hline(ref, VIZ$axis, 1)) else list(), annotations = ann)
    }

    output$rvf <- plotly::renderPlotly({
      pt <- dg()$points
      trend_plot(pt$fitted, pt$resid, "Fitted value", "Residual", ref = 0)
    })
    output$sl <- plotly::renderPlotly({
      pt <- dg()$points
      trend_plot(pt$fitted, pt$sqrt_abs_std, "Fitted value", "√|standardised residual|")
    })
    output$qq <- plotly::renderPlotly({
      pt <- dg()$points
      lim <- range(c(pt$theoretical, pt$std_resid))
      plotly::plot_ly() |>
        plotly::add_lines(x = lim, y = lim, line = viz_line(VIZ$axis, 1), hoverinfo = "skip") |>
        plotly::add_markers(x = pt$theoretical, y = pt$std_resid,
                            marker = viz_marker(ROLE$context, opacity = 0.7),
                            hovertemplate = "Expected: %{x:.2f}<br>Observed: %{y:.2f}<extra></extra>") |>
        viz_layout(x = list(title = "Expected under normality"), y = list(title = "Standardised residual"), legend = FALSE)
    })
    output$lev <- plotly::renderPlotly({
      pt <- dg()$points
      infl <- pt$cooks > 4 / nrow(pt)
      plotly::plot_ly() |>
        plotly::add_markers(x = pt$leverage[!infl], y = pt$std_resid[!infl], name = "Typical run",
                            marker = viz_marker(ROLE$context, opacity = 0.7),
                            hovertemplate = "Leverage: %{x:.3f}<br>Std. residual: %{y:.2f}<extra></extra>") |>
        plotly::add_markers(x = pt$leverage[infl], y = pt$std_resid[infl], name = "Influential (Cook's D > 4/n)",
                            text = signif(pt$cooks[infl], 3),
                            marker = viz_marker(VIZ$warn),
                            hovertemplate = "Leverage: %{x:.3f}<br>Std. residual: %{y:.2f}<br>Cook's D: %{text}<extra></extra>") |>
        viz_layout(x = list(title = "Leverage"), y = list(title = "Standardised residual"),
                   shapes = list(hline(0, VIZ$axis, 1)))
    })

    output$vif <- plotly::renderPlotly({
      v <- dg()$vif
      shiny::req(!is.null(v))
      nm <- vapply(names(v), function(n) {
        g <- poly_term_group(n)
        if (g %in% names(PRETTY)) PRETTY[[g]] else n
      }, character(1))
      df <- data.frame(name = nm, vif = unname(v))
      df <- df[order(df$vif), ]
      df$name <- factor(df$name, levels = df$name)
      xmax <- max(df$vif, 10) * 1.2
      plotly::plot_ly(df, x = ~vif, y = ~name, type = "bar", orientation = "h",
                      marker = list(color = ROLE$context), text = ~sprintf("%.1f", vif), textposition = "outside",
                      textfont = list(color = VIZ$ink), cliponaxis = FALSE,
                      hovertemplate = "%{y}: VIF %{x:.2f}<extra></extra>") |>
        viz_layout(x = list(title = "VIF", range = c(0, xmax)), y = list(title = NULL, showgrid = FALSE),
                   legend = FALSE, bargap = 0.6,
                   shapes = list(vline(5, VIZ$warn, 1), vline(10, VIZ$critical, 1)),
                   annotations = list(
                     ref_label("5", 5, 1, yref = "paper", xanchor = "center"),
                     ref_label("10", 10, 1, yref = "paper", xanchor = "center")))
    })

    output$coefs <- DT::renderDT({
      cf <- dg()$coefs
      df <- data.frame(Term = cf$term, Estimate = signif(cf$estimate, 4),
                       `SE (OLS)` = signif(cf$se_ols, 3), `SE (HC3)` = signif(cf$se_hc3, 3),
                       `HC3 / OLS` = sprintf("%.2f", cf$se_hc3 / cf$se_ols),
                       `p (OLS)` = fmt_p(cf$p_ols), `p (HC3)` = fmt_p(cf$p_hc3), check.names = FALSE)
      dark_table(df, page_length = 15,
                 columnDefs = list(list(className = "dt-right", targets = 1:6)))
    })
  })
}

drivers_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_head("Drivers", "Which indicator moves response time most?", course = "Section 8"),
    grid_main(
      bslib::card(
        bslib::card_header("Importance of each indicator (LMG)"),
        plotly::plotlyOutput(ns("lmg"), height = "300px"),
        shiny::uiOutput(ns("lmg_note"))
      ),
      bslib::card(
        bslib::card_header("Correlations"),
        plotly::plotlyOutput(ns("cor"), height = "300px"),
        howto(sprintf("Pearson correlation on the steady-state runs; packet rate vs bandwidth r = %.2f.",
                      stats::cor(lab$stable$Packet_Rate, lab$stable$Bandwidth)),
              sprintf(paste0("Packet rate vs response time: |r| = %.2f. A flood of cheap requests and a trickle of expensive ",
                             "ones can hurt the server equally."),
                      abs(stats::cor(lab$stable$Packet_Rate, lab$stable$Response_Time))))
      )
    ),
    page_section("Principal components",
      grid_2(
        bslib::card(bslib::card_header("Variance explained"), plotly::plotlyOutput(ns("pca_var"), height = "260px")),
        bslib::card(bslib::card_header("Loadings"), plotly::plotlyOutput(ns("pca_load"), height = "260px"))
      ),
      shiny::uiOutput(ns("pca_note")))
  )
}

drivers_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    output$lmg <- plotly::renderPlotly({
      im <- lab$importance
      im <- im[order(im$share), ]
      im$name <- factor(PRETTY[im$predictor], levels = PRETTY[im$predictor])
      plotly::plot_ly(im, x = ~100 * share, y = ~name, type = "bar", orientation = "h",
                      marker = list(color = ROLE$context),
                      error_x = list(type = "data", symmetric = FALSE, array = ~100 * (upper - share),
                                     arrayminus = ~100 * (share - lower), color = VIZ$ink2, thickness = 1.5, width = 4),
                      customdata = ~sprintf("%.1f%% to %.1f%%", 100 * lower, 100 * upper),
                      hovertemplate = "%{y}: %{x:.1f}% of explained variation<br>95%% CI %{customdata}<extra></extra>") |>
        plotly::add_text(x = ~100 * upper + 1.2, y = ~name, text = ~sprintf("%.0f%%", 100 * share),
                         textposition = "middle right", textfont = list(color = VIZ$ink, size = 12),
                         hoverinfo = "skip", cliponaxis = FALSE) |>
        viz_layout(x = list(title = "Share of R² (%)", range = c(0, 75)), y = list(title = NULL, showgrid = FALSE),
                   legend = FALSE, bargap = 0.6)
    })
    output$lmg_note <- shiny::renderUI({
      im <- lab$importance[order(-lab$importance$share), ]
      htmltools::tagList(
      fig_cap(sprintf("%s carries %.0f%% of the explained variation, %s %.0f%%.",
                      PRETTY[[im$predictor[1]]], 100 * im$share[1], PRETTY[[im$predictor[2]]], 100 * im$share[2])),
      howto(sprintf("The four indicators explain %.1f%% of the variation in log response time.", 100 * lab$importance$r2_total[1]),
            paste0("LMG splits R² between correlated predictors by averaging over the orders in which they could enter the ",
                   "model (a Shapley value). Whiskers are 95% bootstrap intervals from 200 resamples."),
            "Share of explained variation in log response time, per indicator."))
    })

    output$cor <- plotly::renderPlotly({
      vars <- c(PREDICTORS, "Response_Time")
      cm <- stats::cor(lab$stable[vars])
      labs <- c(PRETTY[PREDICTORS], Response_Time = "Response time")
      txt <- matrix(sprintf("%.2f", cm), nrow(cm))
      plotly::plot_ly(x = unname(labs[vars]), y = unname(labs[vars]), z = cm, type = "heatmap",
                      zmin = -1, zmax = 1, xgap = 2, ygap = 2,
                      colorscale = list(c(0, VIZ$div_neg), c(0.5, VIZ$div_mid), c(1, VIZ$div_pos)),
                      text = txt, texttemplate = "%{text}", textfont = list(color = "#ffffff", size = 12),
                      colorbar = list(title = list(text = "r", font = list(color = VIZ$ink2)), tickfont = list(color = VIZ$ink2),
                                      thickness = 10, outlinewidth = 0),
                      hovertemplate = "%{y} vs %{x}: r = %{z:.2f}<extra></extra>") |>
        viz_layout(x = list(title = NULL, showgrid = FALSE), y = list(title = NULL, showgrid = FALSE, autorange = "reversed"),
                   legend = FALSE)
    })

    output$pca_var <- plotly::renderPlotly({
      v <- lab$collinearity$pca_var
      df <- data.frame(pc = names(v), var = 100 * unname(v))
      plotly::plot_ly(df, x = ~pc, y = ~var, type = "bar", marker = list(color = ROLE$context),
                      text = ~sprintf("%.0f%%", var), textposition = "outside", textfont = list(color = VIZ$ink),
                      cliponaxis = FALSE, hovertemplate = "%{x}: %{y:.1f}% of the variance<extra></extra>") |>
        viz_layout(x = list(title = NULL, showgrid = FALSE), y = list(title = "Variance explained (%)", range = c(0, 85)),
                   legend = FALSE, bargap = 0.6)
    })
    output$pca_load <- plotly::renderPlotly({
      L <- lab$collinearity$pca_loadings[, 1:2]
      s <- if (sum(L[, 1]) < 0) -1 else 1
      df <- data.frame(name = PRETTY[rownames(L)], pc1 = s * L[, 1], pc2 = L[, 2])
      df$name <- factor(df$name, levels = rev(df$name))
      plotly::plot_ly(df) |>
        plotly::add_bars(x = ~pc1, y = ~name, orientation = "h", name = "PC1 (overall load)",
                         marker = list(color = ROLE$model), hovertemplate = "%{y}: PC1 loading %{x:.2f}<extra></extra>") |>
        plotly::add_bars(x = ~pc2, y = ~name, orientation = "h", name = "PC2 (request mix)",
                         marker = list(color = ROLE$neutral), hovertemplate = "%{y}: PC2 loading %{x:.2f}<extra></extra>") |>
        viz_layout(x = list(title = "Loading", range = c(-1, 1), zeroline = TRUE), y = list(title = NULL, showgrid = FALSE),
                   barmode = "group", bargap = 0.6)
    })
    output$pca_note <- shiny::renderUI({
      v <- lab$collinearity$pca_var
      htmltools::tagList(
      fig_cap(sprintf("The first component explains %.0f%% of the variance, the second %.0f%%.", 100 * v[1], 100 * v[2])),
      howto(sprintf("The first component explains %.0f%% of the variance, the second %.0f%%.", 100 * v[1], 100 * v[2]),
            "All four indicators largely measure one hidden quantity: how loaded the server is.",
            "The second component separates traffic volume (packets, bandwidth) from server strain (CPU, connections), which separates a cheap flood from an expensive one in these data.",
            "This shared signal is why individual coefficients are unstable while predictions stay accurate."))
    })
  })
}

littles_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  shiny::tagList(
    page_head("Little's law", "Connections, arrival rate and response time are one identity.", course = "Section 9"),
    page_section("L = λ × W",
      htmltools::p("Logs give a regression: log W = β₀ + β₁ log L + β₂ log λ. Theory: β₁ = 1, β₂ = −1. ",
                   "Fitting it checks the simulator's bookkeeping."),
      howto("Average requests in a system (L) = arrival rate (λ) × time each stays (W).",
            "L is the active connections, λ the requests per second, W the response time. It holds for any stable queue, whatever the arrival pattern or service times (Little 1961).",
            "Active connections is therefore tied to response time by an identity. The law gives no causal direction on its own; reading connections as a consequence of slowness is an interpretation.")),
    grid_2(
      bslib::card(bslib::card_header("All requests"), plotly::plotlyOutput(ns("all"), height = "320px"),
                  shiny::uiOutput(ns("all_note"))),
      bslib::card(bslib::card_header("Legitimate users only"), plotly::plotlyOutput(ns("legit"), height = "320px"),
                  shiny::uiOutput(ns("legit_note")))
    ),
    bslib::card(bslib::card_header("Estimated coefficients vs theory"), DT::DTOutput(ns("coefs"), fill = FALSE),
                shiny::uiOutput(ns("coefs_note")))
  )
}

littles_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    law_plot <- function(res) {
      pt <- res$points
      lim <- range(c(pt$x, pt$y))
      plotly::plot_ly() |>
        plotly::add_lines(x = lim, y = lim, line = viz_line(VIZ$axis, 1), hoverinfo = "skip") |>
        plotly::add_markers(x = pt$x, y = pt$y,
                            marker = viz_marker(ROLE$context, opacity = 0.75),
                            hovertemplate = "log L − log λ: %{x:.2f}<br>log W: %{y:.2f}<extra></extra>") |>
        viz_layout(x = list(title = "log L − log λ (predicted log W)"),
                   y = list(title = "Measured log W (seconds)"), legend = FALSE,
                   annotations = list(ref_label("W = L / λ", lim[2], lim[2], xanchor = "right")))
    }
    law_note <- function(res, legit = FALSE) {
      cf <- res$coefs
      if (!legit) {
        fig_cap(if (res$r2 > 0.999) sprintf("Slopes %.2f and %.2f: the simulator obeys the law (R² %.4f).", cf$estimate[2], cf$estimate[3], res$r2)
                else sprintf("Slopes %.2f and %.2f, R² %.4f: close to theory, but looser.", cf$estimate[2], cf$estimate[3], res$r2))
      } else {
        all_r2 <- lab$littles$all$r2
        fig_cap(if (res$r2 < all_r2 - 0.001)
                  sprintf("Attackers hold connections the legitimate users never see: R² falls to %.4f from %.4f.", res$r2, all_r2)
                else sprintf("Legitimate users alone obey the law too: slopes %.2f and %.2f.", cf$estimate[2], cf$estimate[3]))
      }
    }
    output$all <- plotly::renderPlotly(law_plot(lab$littles$all))
    output$legit <- plotly::renderPlotly(law_plot(lab$littles$legit))
    output$all_note <- shiny::renderUI(law_note(lab$littles$all))
    output$legit_note <- shiny::renderUI(law_note(lab$littles$legit, legit = TRUE))
    output$coefs_note <- shiny::renderUI({
      r <- lab$littles$all
      dev <- max(abs(r$coefs$estimate[2:3] - c(1, -1)))
      howto(sprintf("The joint F-test asks whether both slopes equal theory exactly; with %d runs even tiny deviations are significant.", nrow(lab$stable)),
            sprintf(paste0("Here R² = %.4f and the largest slope deviation is %.3f: statistically significant if the joint p is small, ",
                           "yet too small to matter in practice. Significance is not practical importance."), r$r2, dev),
            paste0("L, λ and W are measured over the same windows, so the law holds almost by construction: the test checks the ",
                   "simulator's bookkeeping and does not discover anything about real servers."))
    })
    output$coefs <- DT::renderDT({
      rows <- lapply(c("all", "legit"), function(k) {
        r <- lab$littles[[k]]
        data.frame(Sample = c(all = "All requests", legit = "Legitimate only")[[k]], Term = r$coefs$term,
                   Estimate = sprintf("%.4f", r$coefs$estimate),
                   `95% CI` = sprintf("%.4f to %.4f", r$coefs$lower, r$coefs$upper),
                   Theory = c("0", "1", "-1"), `Joint test p` = c(fmt_p(r$joint_p), "", ""), check.names = FALSE)
      })
      dark_table(do.call(rbind, rows), page_length = 6, ordering = FALSE,
                 columnDefs = list(list(className = "dt-right", targets = 2:5)))
    })
  })
}
