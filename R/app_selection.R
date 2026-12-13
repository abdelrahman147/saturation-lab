.selection_cache <- new.env(parent = emptyenv())
selection_cached <- function(lab) {
  key <- paste(nrow(lab$stable), sum(lab$stable$Response_Time))
  if (!identical(.selection_cache$key, key)) {
    .selection_cache$value <- selection_results(lab$stable)
    .selection_cache$key <- key
  }
  .selection_cache$value
}

sel_pred_colors <- function() c(Packet_Rate = VIZ$s1, Bandwidth = VIZ$s2, Active_Connections = VIZ$s3, CPU_Usage = VIZ$warn)
SEL_METHODS <- c(ridge = "Ridge", lasso = "Lasso", elastic_net = "Elastic net")

selection_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    page_head("Selection and shrinkage", "Which predictors earn their place?", course = "Section 7"),
    bslib::card(
      bslib::card_header("Where the server saturates",
        shiny::radioButtons(ns("scale"), NULL, inline = TRUE,
                            choices = c("Response time (ms)" = "ms", "Log of response time" = "log"))),
      plotly::plotlyOutput(ns("knee"), height = "380px"),
      fig_cap(shiny::textOutput(ns("lead"), inline = TRUE)),
      shiny::uiOutput(ns("knee_stats")),
      shiny::uiOutput(ns("knee_howto"))
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("All 15 subsets",
          shiny::radioButtons(ns("sub_scale"), NULL, inline = TRUE,
                              choices = c("Log of response time" = "log", "Response time (ms)" = "ms"))),
        htmltools::div(style = "max-height:320px;overflow:auto;", shiny::uiOutput(ns("subsets"))),
        shiny::uiOutput(ns("subsets_howto"))
      ),
      bslib::card(
        bslib::card_header("Mallows' Cp by size"),
        plotly::plotlyOutput(ns("cp"), height = "320px"),
        shiny::uiOutput(ns("cp_howto"))
      )
    ),
    bslib::card(
      bslib::card_header("Shrinkage paths",
        shiny::radioButtons(ns("method"), NULL, inline = TRUE,
                            choices = c("Ridge" = "ridge", "Lasso" = "lasso", "Elastic net" = "elastic_net"), selected = "lasso")),
      plotly::plotlyOutput(ns("paths"), height = "340px"),
      shiny::uiOutput(ns("paths_howto"))
    )
  )
}

selection_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    res <- shiny::reactive(selection_cached(lab))
    st <- lab$stable
    nm <- function(v) paste(PRETTY[v], collapse = ", ")
    scale_in <- function() input$scale %||% "ms"
    method_in <- function() input$method %||% "lasso"
    fmt_p_boot <- function(f) {
      if (is.na(f$p_boot)) "n/a"
      else if (f$p_boot <= 1 / (f$boot + 1) + 1e-12) sprintf("< %.3f", 1 / (f$boot + 1))
      else sprintf("%.3f", f$p_boot)
    }

    output$lead <- shiny::renderText({
      r <- res(); k <- r$knee$ms
      sprintf("On %d steady-state runs the response time bends at %.1f%% CPU (95%% CI %.1f to %.1f).",
              r$n, k$knee, k$ci[1], k$ci[2])
    })

    output$knee <- plotly::renderPlotly({
      sc <- scale_in(); f <- res()$knee[[sc]]
      y <- if (sc == "ms") st$Response_Time else log(st$Response_Time)
      seg <- knee_segments(f, range(st$CPU_Usage))
      ylab <- if (sc == "ms") "Response time (ms)" else "Log of response time"
      plotly::plot_ly() |>
        plotly::add_markers(x = st$CPU_Usage, y = y, name = "Runs", marker = viz_marker(ROLE$observed, size = 6, opacity = 0.5),
                            hovertemplate = "CPU %{x:.1f}%<br>%{y:.3g}<extra></extra>") |>
        plotly::add_lines(x = seg$before$x, y = seg$before$y, name = "Broken-stick fit", line = viz_line(ROLE$model, 3),
                          hoverinfo = "skip", legendgroup = "fit") |>
        plotly::add_lines(x = seg$after$x, y = seg$after$y, name = "Broken-stick fit", line = viz_line(ROLE$model, 3),
                          hoverinfo = "skip", legendgroup = "fit", showlegend = FALSE) |>
        viz_layout(x = list(title = "CPU usage (%)"), y = list(title = ylab),
                   shapes = list(
                     utils::modifyList(list(type = "rect", xref = "x", yref = "paper", x0 = f$ci[1], x1 = f$ci[2],
                                            y0 = 0, y1 = 1, layer = "below"), viz_band(ROLE$context, 0.28)),
                     vline(f$knee, color = VIZ$ink, dash = "dash")),
                   annotations = list(ref_label(sprintf("knee %.1f%% (CI %.1f to %.1f)", f$knee, f$ci[1], f$ci[2]),
                                                x = f$knee, y = 1, yref = "paper", xanchor = "right", yanchor = "top", xshift = -6)))
    })

    output$knee_stats <- shiny::renderUI({
      f <- res()$knee[[scale_in()]]; s <- f$slopes
      u <- if (scale_in() == "ms") "ms per CPU point" else "log units per CPU point"
      htmltools::tagList(
        stat_ledger(
          stat_item("Knee", htmltools::span(class = "num", sprintf("%.1f%% CPU", f$knee)),
                    sprintf("95%% CI %.1f to %.1f", f$ci[1], f$ci[2])),
          stat_item("Slope before", htmltools::span(class = "num", sprintf("%.3f", s$slope[1])),
                    sprintf("SE %.3f, %s", s$se[1], u)),
          stat_item("Slope after", htmltools::span(class = "num", sprintf("%.3f", s$slope[2])),
                    sprintf("SE %.3f, %s", s$se[2], u)),
          stat_item("Bootstrap p", htmltools::span(class = "num", fmt_p_boot(f)),
                    sprintf("naive p %s", fmt_p(f$p_naive)))),
        fig_cap(sprintf("Slope change is zero: F = %.1f on (%d, %d) df. R\u00b2 %.3f for a line, %.3f broken.",
                        f$F, f$df[1], f$df[2], f$r2_line, f$r2_broken)))
    })

    output$knee_howto <- shiny::renderUI({
      a <- res()$knee$ms; b <- res()$knee$log
      howto(sprintf("The knee is at %.1f%% CPU on the ms scale and %.1f%% on the log scale, so where it sits depends on the scale.", a$knee, b$knee),
            "Dashed line: the estimated knee. Shaded band: the 95% profile-likelihood interval, every knee position whose fit is not significantly worse than the best.",
            sprintf("Sample: the %d steady-state runs (saturated runs are excluded), both attack types pooled. Fitting the saturated runs as well, or each attack type alone, moves the knee. %d of these runs have CPU at 100%%.",
                    nrow(st), sum(st$CPU_Usage >= 100)),
            sprintf("The two intervals do not overlap (ms %.1f to %.1f, log %.1f to %.1f). A knee is a statement about the shape of the curve on one scale, not a property of the server alone.",
                    a$ci[1], a$ci[2], b$ci[1], b$ci[2]),
            sprintf("The F test compares the broken stick with a straight line. Because the knee is estimated, F does not follow an F distribution under the null, so quote the bootstrap p-value (%d simulations from the straight-line fit, constant error variance assumed). The slope SEs treat the knee as known, so they are slightly too small.", a$boot))
    })

    sub <- shiny::reactive(res()$subsets[[input$sub_scale %||% "log"]])
    output$subsets <- shiny::renderUI({
      d <- sub()
      cell <- function(txt, best) htmltools::tags$td(class = if (best) "num best" else "num", if (best) paste0(txt, " ✓") else txt)
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(
          htmltools::tags$th("Predictors"), htmltools::tags$th(class = "num", "p"), htmltools::tags$th(class = "num", "Adj. R²"),
          htmltools::tags$th(class = "num", "AIC"), htmltools::tags$th(class = "num", "BIC"), htmltools::tags$th(class = "num", "Cp"))),
        htmltools::tags$tbody(lapply(seq_len(nrow(d)), function(i) htmltools::tags$tr(
          htmltools::tags$td(paste(PRETTY[strsplit(d$model[i], " + ", fixed = TRUE)[[1]]], collapse = ", ")),
          htmltools::tags$td(class = "num", d$p[i]),
          cell(sprintf("%.3f", d$adj_r2[i]), d$best_adj_r2[i]), cell(fmt_num(d$aic[i], 1), d$best_aic[i]),
          cell(fmt_num(d$bic[i], 1), d$best_bic[i]), cell(fmt_num(d$cp[i], 1), d$best_cp[i])))))
    })

    output$subsets_howto <- shiny::renderUI({
      d <- sub(); stp <- res()$steps[[input$sub_scale %||% "log"]]
      pick <- function(col) d$model[d[[col]]]
      picks <- unique(c(pick("best_adj_r2"), pick("best_aic"), pick("best_bic"), pick("best_cp")))
      short <- if (length(picks) == 1) sprintf("All four criteria pick the same model: %s.", nm(strsplit(picks, " + ", fixed = TRUE)[[1]]))
               else "The four criteria do not all pick the same model; see the ticks."
      cnt <- function(s) sprintf("%d of %d", length(s$selected), length(PREDICTORS))
      howto(short,
            "Ticks mark the best model under each criterion. p counts the intercept. Rows are sorted by BIC.",
            "Higher adjusted R² and lower AIC, BIC and Cp are better. Cp = RSS / s² - n + 2p, with s² from the full model, so the full model has Cp = p by construction. A good smaller model has Cp close to or below p.",
            sprintf("step() from the full model, in both directions, keeps %s predictors by AIC and %s by BIC. Forward selection from the empty model keeps %s and adds them in the order: %s.",
                    cnt(stp$both_aic), cnt(stp$both_bic), cnt(stp$forward_aic), nm(stp$forward_aic$selected)),
            "Selection uses the same data it is judged on, so p-values after selection are optimistic. The cross-validation on the Model lab is the out-of-sample check.")
    })

    output$cp <- plotly::renderPlotly({
      d <- sub()
      txt <- vapply(strsplit(d$model, " + ", fixed = TRUE), function(v) paste(PRETTY[v], collapse = ", "), "")
      best <- d$best_cp
      plotly::plot_ly() |>
        plotly::add_lines(x = c(1.7, 5.3), y = c(1.7, 5.3), name = "Cp = p", line = viz_line(ROLE$context, 1.5, "dash"), hoverinfo = "skip") |>
        plotly::add_markers(x = d$p[!best], y = d$cp[!best], name = "Other models", text = txt[!best],
                            marker = viz_marker(ROLE$neutral, 8, 0.8),
                            hovertemplate = "%{text}<br>p = %{x}, Cp = %{y:.1f}<extra></extra>") |>
        plotly::add_markers(x = d$p[best], y = d$cp[best], name = "Best by Cp", text = txt[best],
                            marker = viz_marker(ROLE$model, 11),
                            hovertemplate = "%{text}<br>p = %{x}, Cp = %{y:.1f}<extra></extra>") |>
        viz_layout(x = list(title = "Parameters p (with intercept)", tickvals = 2:5, range = c(1.6, 5.4)),
                   y = list(title = "Cp (log scale)", type = "log"))
    })

    output$cp_howto <- shiny::renderUI({
      d <- sub(); full <- d[d$k == length(PREDICTORS), ]
      three <- d[d$k == length(PREDICTORS) - 1, ]; three <- three[which.min(three$cp), ]
      howto(sprintf("The full model has Cp = %.1f at p = %d; the best model with one predictor fewer has Cp = %.1f.", full$cp, full$p, three$cp),
            "Points near or under the dashed line are models with little bias. Points far above it leave out something that matters.",
            "The vertical axis is logarithmic because the weakest models score in the thousands.")
    })

    output$paths <- plotly::renderPlotly({
      s <- res()$shrink$fits[[method_in()]]
      p <- plotly::plot_ly()
      for (v in PREDICTORS) {
        p <- plotly::add_lines(p, x = log(s$lambda), y = s$path[v, ], name = PRETTY[[v]], line = viz_line(sel_pred_colors()[[v]], 2.5),
                               hovertemplate = paste0(PRETTY[[v]], "<br>log λ %{x:.2f}, coefficient %{y:.3f}<extra></extra>"))
      }
      viz_layout(p, x = list(title = "log λ (more shrinkage to the right)"), y = list(title = "Standardised coefficient"),
                 shapes = list(hline(0, color = VIZ$axis), vline(log(s$lambda_1se), color = VIZ$ink, dash = "dash"),
                               vline(log(s$lambda_min), color = VIZ$ink2, dash = "dot")),
                 annotations = list(
                   ref_label("λ 1se", x = log(s$lambda_1se), y = 1, yref = "paper", xanchor = "left", yanchor = "top", xshift = 4),
                   ref_label("λ min", x = log(s$lambda_min), y = 1, yref = "paper", xanchor = "right", yanchor = "top", xshift = -4)))
    })

    output$paths_howto <- shiny::renderUI({
      r <- res()$shrink; s <- r$fits[[method_in()]]; las <- r$fits$lasso
      drop_las <- setdiff(PREDICTORS, las$survivors_1se)
      howto(sprintf("At λ 1se the lasso keeps %d of %d predictors (%s)%s.", length(las$survivors_1se), length(PREDICTORS),
                    nm(las$survivors_1se), if (length(drop_las)) sprintf(" and drops %s", nm(drop_las)) else ", so it drops none"),
            "Each line is one predictor's coefficient as the penalty grows to the right. Dashed: λ 1se, the largest penalty within one standard error of the best cross-validated error. Dotted: λ min, the penalty with the lowest error.",
            sprintf("%s: λ min = %.4f, λ 1se = %.4f; survivors at λ min: %s. Chosen by 10-fold cross-validation (seed 2024) on %d runs, predictors standardised, response on the log scale.",
                    SEL_METHODS[[method_in()]], s$lambda_min, s$lambda_1se, nm(s$survivors_min), r$n),
            sprintf("Packet rate and bandwidth are strongly correlated. Least squares gives them %.3f and %.3f; the lasso at λ 1se shrinks them to %.3f and %.3f.",
                    r$ols[["Packet_Rate"]], r$ols[["Bandwidth"]], las$coef_1se[["Packet_Rate"]], las$coef_1se[["Bandwidth"]]))
    })
  })
}
