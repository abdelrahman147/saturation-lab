logistic_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    page_head("Logistic regression", "Will the run saturate? Which attack is it?", course = "Section 10"),
    shiny::uiOutput(ns("lead")),
    bslib::layout_columns(
      col_widths = c(4, 8),
      bslib::card(
        shiny::radioButtons(ns("model"), "Question", choices = c("Will the run saturate?" = "saturated",
                                                                 "Which attack is it?" = "attack")),
        shiny::sliderInput(ns("threshold"), "Decision threshold", min = 0.05, max = 0.95, value = 0.5, step = 0.05),
        shiny::uiOutput(ns("fit_stats"))
      ),
      bslib::card(
        bslib::card_header("Odds ratios"),
        plotly::plotlyOutput(ns("forest"), height = "320px"),
        shiny::uiOutput(ns("forest_note"))
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("ROC curve"),
        plotly::plotlyOutput(ns("roc"), height = "320px"),
        shiny::uiOutput(ns("roc_note"))
      ),
      bslib::card(
        bslib::card_header("Confusion matrix"),
        htmltools::div(style = "min-height:320px;", shiny::uiOutput(ns("confusion"))),
        shiny::uiOutput(ns("confusion_note"))
      )
    ),
    bslib::card(
      bslib::card_header("Coefficients"),
      shiny::uiOutput(ns("coefs"))
    )
  )
}

logistic_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    models <- logistic_models(lab)
    mod <- shiny::reactive({
      m <- input$model
      models[[if (is.null(m) || !m %in% names(models)) "saturated" else m]]
    })
    thr <- shiny::reactive({
      t <- input$threshold
      if (is.null(t)) 0.5 else t
    })
    cm <- shiny::reactive(confusion_at(mod()$y, mod()$cv_probs, thr()))
    pct <- function(x) if (is.na(x)) "n/a" else fmt_pct(100 * x, 1)
    or_fmt <- function(x) ifelse(x >= 1000, ">1,000", ifelse(x < 0.001, "<0.001", formatC(x, format = "g", digits = 3)))

    output$lead <- shiny::renderUI({
      a <- models$saturated
      fig_cap(sprintf("Traffic alone predicts saturation: cross-validated AUC %.2f on %d runs (%d saturated).",
                      a$cv_auc, a$n, a$n_pos))
    })

    output$fit_stats <- shiny::renderUI({
      m <- mod()
      num <- function(x) htmltools::span(class = "num", x)
      stat_ledger(
        stat_item("Cross-validated AUC", num(sprintf("%.3f", m$cv_auc)), sprintf("%d runs, %d positive", m$n, m$n_pos)),
        stat_item("McFadden R\u00b2", num(sprintf("%.3f", m$mcfadden))),
        stat_item("Likelihood-ratio test", num(sprintf("\u03c7\u00b2(%d) = %.1f", m$lrt$df, m$lrt$statistic)), fmt_p(m$lrt$p_value)))
    })

    output$forest <- plotly::renderPlotly({
      m <- mod(); o <- if (is.null(m$ridge)) m$odds else m$ridge
      o <- o[order(o$odds_ratio), ]
      lo <- o$lo; hi <- o$hi
      rng <- log10(c(min(lo) / 1.5, max(hi) * 1.5))
      ticks <- if (diff(rng) <= 2.5) sort(c(1, outer(c(1, 2, 5), 10^(floor(rng[1]):ceiling(rng[2]))))) else 10^seq(floor(rng[1]), ceiling(rng[2]), by = if (diff(rng) > 14) 4 else 2)
      ticks <- ticks[ticks >= 10^rng[1] & ticks <= 10^rng[2]]
      hov <- sprintf("%s<br>Odds ratio %s (95%% CI %s to %s)<extra></extra>", o$label,
                     or_fmt(o$odds_ratio), or_fmt(o$lo), or_fmt(o$hi))
      plotly::plot_ly(x = o$odds_ratio, y = factor(o$label, levels = o$label), type = "scatter", mode = "markers",
                      marker = viz_marker(ROLE$model, size = 9), hovertemplate = hov,
                      error_x = list(type = "data", symmetric = FALSE, array = hi - o$odds_ratio,
                                     arrayminus = o$odds_ratio - lo, color = ROLE$model, thickness = 1.5, width = 4)) |>
        viz_layout(x = list(title = "Odds ratio (log scale)", type = "log", tickvals = ticks,
                            ticktext = ifelse(ticks >= 1e5 | ticks < 1e-3, formatC(ticks, format = "e", digits = 0), format(ticks, scientific = FALSE, trim = TRUE, big.mark = ",")),
                            range = rng),
                   y = list(title = ""), legend = FALSE,
                   shapes = list(vline(1, color = VIZ$ink2, dash = "dash")))
    })

    output$forest_note <- shiny::renderUI({
      m <- mod()
      o <- if (is.null(m$ridge)) m$odds else m$ridge
      big <- which.max(abs(log(o$odds_ratio)))
      take <- sprintf("%s has the largest effect: odds ratio %s per 1 SD.", sub(" \\(per 1 SD\\)", "", o$label[big]), or_fmt(o$odds_ratio[big]))
      sep <- if (m$separation) "Quasi-separation: R warned of fitted probabilities of 0 or 1, so the classes are almost perfectly split and the plain glm odds ratios (table below) are unstable. The plot shows ridge-penalised odds ratios (glmnet, penalty by cross-validation) with 95% percentile-bootstrap intervals (300 resamples)." else NULL
      howto(take,
            "Each dot is the multiplicative change in the odds of the outcome for a one standard deviation rise in that predictor, holding the others fixed. The bar is a 95% Wald interval. An interval that crosses the dashed line at 1 means no detectable effect.",
            if (m$id == "saturated") sprintf("Packet rate and bandwidth are strongly correlated (r = %.2f), so their odds ratios pull in opposite directions and should be read together, not one by one. The model's predictions are stable; the individual coefficients are not.", stats::cor(lab$runs$Packet_Rate, lab$runs$Bandwidth)),
            if (is.null(m$ridge)) "For the attack-type term the odds ratio compares the expensive-query flood with the GET flood.",
            sep)
    })

    output$roc <- plotly::renderPlotly({
      m <- mod(); r <- m$roc; c0 <- cm()
      hov <- sprintf("Threshold %s<br>False positive rate %.2f<br>True positive rate %.2f<extra></extra>",
                     ifelse(is.finite(r$threshold), sprintf("%.2f", r$threshold), "above 1"), r$fpr, r$tpr)
      plotly::plot_ly() |>
        plotly::add_lines(x = c(0, 1), y = c(0, 1), line = viz_line(VIZ$axis, 1, "dash"), hoverinfo = "skip", showlegend = FALSE) |>
        plotly::add_lines(x = r$fpr, y = r$tpr, line = viz_line(ROLE$model, 2.5), hovertemplate = hov, showlegend = FALSE) |>
        plotly::add_markers(x = 1 - c0$specificity, y = c0$sensitivity, marker = viz_marker(VIZ$ink, size = 10),
                            hovertemplate = sprintf("At threshold %.2f<extra></extra>", c0$threshold), showlegend = FALSE) |>
        viz_layout(x = list(title = "False positive rate", range = c(-0.02, 1.02)),
                   y = list(title = "True positive rate", range = c(-0.02, 1.02), scaleanchor = "x"), legend = FALSE)
    })

    output$roc_note <- shiny::renderUI({
      m <- mod()
      howto(sprintf("Cross-validated AUC %.3f (in-sample %.3f); the dashed diagonal is guessing.", m$cv_auc, m$apparent_auc),
            "Each point on the curve is one threshold. Moving right accepts more false alarms; moving up catches more true cases. AUC is the chance that a random positive run scores higher than a random negative one.",
            "The curve uses out-of-fold predictions from 10-fold cross-validation, so it is not flattered by fitting and scoring the same runs. The white dot is the current threshold.")
    })

    output$confusion <- shiny::renderUI({
      m <- mod(); c0 <- cm()
      cell <- function(v, good) htmltools::tags$td(class = if (good) "num best" else "num", v)
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th(""),
          htmltools::tags$th(class = "num", paste("Predicted", m$negative)), htmltools::tags$th(class = "num", paste("Predicted", m$positive)))),
        htmltools::tags$tbody(
          htmltools::tags$tr(htmltools::tags$td(paste("Actual", m$negative)), cell(c0$tn, TRUE), cell(c0$fp, FALSE)),
          htmltools::tags$tr(htmltools::tags$td(paste("Actual", m$positive)), cell(c0$fn, FALSE), cell(c0$tp, TRUE))))
    })

    output$confusion_note <- shiny::renderUI({
      m <- mod(); c0 <- cm()
      howto(sprintf("At threshold %.2f: accuracy %s, sensitivity %s, specificity %s.", c0$threshold,
                    pct(c0$accuracy), pct(c0$sensitivity), pct(c0$specificity)),
            sprintf("A run is called %s when its predicted probability is at least the threshold. Sensitivity is the share of %s runs caught; specificity is the share of %s runs correctly cleared.",
                    m$positive, m$positive, m$negative),
            "Lower the threshold to catch more positives at the cost of more false alarms.")
    })

    output$coefs <- shiny::renderUI({
      m <- mod(); o <- m$odds
      b <- stats::coef(m$fit)[-1]; se <- summary(m$fit)$coefficients[-1, 2]
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(lapply(c("Term", "Coefficient", "Std. error", "Odds ratio", "95% CI", "p-value", if (!is.null(m$ridge)) "Ridge odds ratio"), function(h)
          htmltools::tags$th(class = if (h == "Term") NULL else "num", h)))),
        htmltools::tags$tbody(lapply(seq_len(nrow(o)), function(i) htmltools::tags$tr(
          htmltools::tags$td(o$label[i]), htmltools::tags$td(class = "num", sprintf("%.2f", b[[o$term[i]]])),
          htmltools::tags$td(class = "num", sprintf("%.2f", se[[o$term[i]]])),
          htmltools::tags$td(class = "num", or_fmt(o$odds_ratio[i])),
          htmltools::tags$td(class = "num", sprintf("%s to %s", or_fmt(o$lo[i]), or_fmt(o$hi[i]))),
          htmltools::tags$td(class = "num", fmt_p(o$p_value[i])),
          if (!is.null(m$ridge)) htmltools::tags$td(class = "num", sprintf("%s (%s to %s)", or_fmt(m$ridge$odds_ratio[i]),
                                                                           or_fmt(m$ridge$lo[i]), or_fmt(m$ridge$hi[i])))))))
    })
  })
}
