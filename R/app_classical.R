classical_short_answer <- function(x) {
  if (.n_words(x) <= 9) return(x)
  pos <- gregexpr("[:;,(]", x)[[1]]
  pos <- pos[pos > 6]
  if (!length(pos)) return(x)
  paste0(sub("[[:space:][:punct:]]+$", "", substr(x, 1, pos[1] - 1)), ".")
}

classical_ui <- function(id, lab) {
  ns <- shiny::NS(id)
  ct <- lab$classical
  bc <- ct$boxcox
  contains <- function(ci, v) ci[1] <= v && v <= ci[2]
  bc_claim <- {
    ivs <- list(linear = bc$mlr$ci, polynomial = bc$poly$ci)
    inc <- function(v) names(ivs)[vapply(ivs, contains, logical(1), v = v)]
    desc <- function(v, what) {
      w <- inc(v)
      if (!length(w)) sprintf("Neither interval contains %s.", what)
      else if (length(w) == 2) sprintf("Both intervals contain %s.", what)
      else sprintf("Only the %s model's interval contains %s.", w, what)
    }
    paste(desc(1, "1 (no transformation)"), desc(0, "0 (log)"))
  }
  sl <- ct$slopes
  dif <- sl$slope_query - sl$slope_get
  k <- which.max(abs(dif))
  slope_claim <- sprintf("The slope for %s differs most (%s vs %s ms per unit): under the expensive-query flood each unit costs %s time.",
                         lc(PRETTY[[sl$predictor[k]]]), formatC(sl$slope_get[k], format = "g", digits = 3),
                         formatC(sl$slope_query[k], format = "g", digits = 3), if (dif[k] > 0) "more" else "less")
  full_answers <- htmltools::tags$ul(lapply(seq_len(nrow(ct$ftests)), function(i)
    htmltools::tags$li(htmltools::tags$strong(ct$ftests$question[i]), " ", ct$ftests$verdict[i])))
  htmltools::tagList(
    page_head("Classical toolkit", "Textbook checks on the steady-state runs.", course = "Sections 5 to 7"),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Nested F-tests"),
        shiny::uiOutput(ns("ftests")),
        fig_cap("H0: the smaller model is enough. H1: the extra terms explain real variation."),
        howto("Each test compares a smaller model with a bigger one that contains it.",
              "(Kutner et al. 2005, section 7.3.) A small p-value is evidence that the extra terms explain variation beyond noise. Reject H0 when F is above F critical.",
              full_answers)
      ),
      bslib::card(
        bslib::card_header("Fit criteria"),
        shiny::uiOutput(ns("criteria")),
        fig_cap("Lower AIC, BIC and leave-one-out error are better; gaps under 2 are ties."),
        howto("Fit is on the ms scale.",
              "Leave-one-out RMSE predicts each run from a model fitted without it. The log-linear model's AIC and BIC are adjusted for the log transformation (its Jacobian), so they can be compared with the models fitted in ms.",
              sprintf("The Gamma GLM explains %s of the deviance.", fmt_pct(100 * ct$gamma_dev_explained)))
      )
    ),
    bslib::layout_columns(
      col_widths = c(5, 7),
      bslib::card(
        bslib::card_header("Box-Cox power transformation"),
        shiny::plotOutput(ns("boxcox"), height = "320px"),
        fig_cap(sprintf("Best power %.2f for the linear model (95%% CI %.2f to %.2f), %.2f for the polynomial (%.2f to %.2f).",
                        bc$mlr$lambda_hat, bc$mlr$ci[1], bc$mlr$ci[2], bc$poly$lambda_hat, bc$poly$ci[1], bc$poly$ci[2])),
        howto(bc_claim,
              "The log scale used by several rungs is a practical, interpretable compromise.")
      ),
      bslib::card(
        bslib::card_header("Component + residual plots"),
        shiny::plotOutput(ns("crplots"), height = "320px"),
        fig_cap("Dashed: straight-line effect. Curve: smooth of the residuals."),
        howto("Where the smooth bends away from the line, a straight line is the wrong shape.",
              "This is why the polynomial and GAM rungs exist (Fox & Weisberg 2019).")
      )
    ),
    grid_main(
      bslib::card(
        bslib::card_header("Influential runs"),
        shiny::plotOutput(ns("cooks"), height = "300px"),
        shiny::uiOutput(ns("influence_note"))
      ),
      bslib::card(
        bslib::card_header("Robust checks"),
        shiny::uiOutput(ns("robust")),
        howto("HC3 errors allow non-constant variance; Huber down-weights large residuals.",
              "The error spread changes with load (see Diagnostics). If a coefficient changes a lot when influential runs are dropped or down-weighted, those runs are driving it.")
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Attack type: one set of slopes?"),
        shiny::uiOutput(ns("slopes")),
        fig_cap(sprintf("Adding the attack type and its interactions cuts the residual sum of squares from %s to %s.",
                        fmt_num(ct$rss[["mlr"]]), fmt_num(ct$rss[["inter"]]))),
        howto("A single pooled model averages two different traffic mixes.")
      ),
      bslib::card(
        bslib::card_header("Biggest slope difference"),
        htmltools::p(class = "viz-note", slope_claim),
        howto("The slope gap is the difference between the two attacks.")
      )
    )
  )
}

classical_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    ct <- lab$classical

    output$ftests <- shiny::renderUI({
      f <- ct$ftests
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Question"), htmltools::tags$th(class = "num", "F"),
                                                 htmltools::tags$th(class = "num", "df"),
                                                 htmltools::tags$th(class = "num", "F critical (5%)"),
                                                 htmltools::tags$th(class = "num", "p-value"),
                                                 htmltools::tags$th("Decision"),
                                                 htmltools::tags$th("Answer"))),
        htmltools::tags$tbody(lapply(seq_len(nrow(f)), function(i) {
          f_crit <- stats::qf(0.95, f$df1[i], f$df2[i])
          reject <- f$F[i] > f_crit
          htmltools::tags$tr(
            htmltools::tags$td(f$question[i]), htmltools::tags$td(class = "num", sprintf("%.1f", f$F[i])),
            htmltools::tags$td(class = "num", sprintf("%d, %d", f$df1[i], f$df2[i])),
            htmltools::tags$td(class = "num", sprintf("%.2f", f_crit)),
            htmltools::tags$td(class = "num", fmt_p(f$p_value[i])),
            htmltools::tags$td(htmltools::tags$span(class = "status-chip",
              style = sprintf("--chip:%s", if (reject) GAUGE$ok else GAUGE$risk),
              bsicons::bs_icon(if (reject) "check-circle-fill" else "dash-circle-fill", a11y = "deco"),
              if (reject) "Reject H0" else "Keep H0")),
            htmltools::tags$td(class = "meaning", title = f$verdict[i], classical_short_answer(f$verdict[i])))
        })))
    })

    output$criteria <- shiny::renderUI({
      cr <- ct$criteria
      best <- function(x) which.min(x)
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(lapply(c("Model", "Params", "Adj. R²", "AIC", "BIC", "LOO RMSE"), function(h)
          htmltools::tags$th(class = if (h == "Model") NULL else "num", h)))),
        htmltools::tags$tbody(lapply(seq_len(nrow(cr)), function(i) htmltools::tags$tr(
          htmltools::tags$td(cr$model[i]), htmltools::tags$td(class = "num", cr$parameters[i]),
          htmltools::tags$td(class = "num", if (is.na(cr$adj_r2[i])) "—" else sprintf("%.3f", cr$adj_r2[i])),
          htmltools::tags$td(class = if (i == best(cr$aic)) "num best" else "num", fmt_num(cr$aic[i])),
          htmltools::tags$td(class = if (i == best(cr$bic)) "num best" else "num", fmt_num(cr$bic[i])),
          htmltools::tags$td(class = if (i == best(cr$loo_rmse)) "num best" else "num", sprintf("%.2f ms", cr$loo_rmse[i]))))))
    })

    output$boxcox <- shiny::renderPlot({
      d <- rbind(cbind(ct$boxcox$mlr$profile, model = "Multiple linear regression", cut = ct$boxcox$mlr$cutoff),
                 cbind(ct$boxcox$poly$profile, model = sprintf("Polynomial (degree %d)", ct$poly_degree), cut = ct$boxcox$poly$cutoff))
      d <- d[d$lambda >= -1.2 & d$lambda <= 1.2, ]
      d$rel <- d$loglik - stats::ave(d$loglik, d$model, FUN = max)
      d$cut_rel <- d$cut - stats::ave(d$loglik, d$model, FUN = max)
      ggplot2::ggplot(d, ggplot2::aes(lambda, rel)) +
        ggplot2::geom_vline(xintercept = c(0, 1), colour = VIZ$axis, linetype = "dotted") +
        ggplot2::geom_text(data = data.frame(x = c(0, 1), y = c(-Inf, Inf), v = c(-0.6, 1.6), label = c("log", "none")),
                           ggplot2::aes(x = x, y = y, vjust = v, label = label),
                           inherit.aes = FALSE, colour = VIZ$ink2, hjust = -0.1, size = GG_MM) +
        ggplot2::geom_hline(ggplot2::aes(yintercept = cut_rel), colour = ROLE$context, linetype = "solid", linewidth = 0.5) +
        ggplot2::geom_line(colour = VIZ$s1, linewidth = 1) +
        ggplot2::scale_y_continuous(labels = scales::label_comma(), n.breaks = 4) +
        ggplot2::facet_wrap(~model, ncol = 1, scales = "free_y") +
        ggplot2::labs(x = "Power λ (response timeˡ)", y = "Profile log-likelihood (relative)") +
        theme_viz()
    }, bg = VIZ$surface, res = 96)

    output$crplots <- shiny::renderPlot({
      d <- ct$partial
      d$predictor <- factor(PRETTY[d$predictor], levels = PRETTY[PREDICTORS])
      d$Attack <- ATTACK_LABELS[d$Attack_Type]
      ggplot2::ggplot(d, ggplot2::aes(x, partial)) +
        ggplot2::geom_point(ggplot2::aes(colour = Attack), size = 2, alpha = 0.7) +
        ggplot2::geom_line(ggplot2::aes(y = line), colour = VIZ$ink2, linetype = "dashed", linewidth = 0.6) +
        ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = VIZ$ink, linewidth = 1, span = 0.75) +
        ggplot2::scale_x_continuous(labels = scales::label_comma()) +
        ggplot2::scale_y_continuous(labels = scales::label_comma()) +
        ggplot2::scale_colour_manual(values = unname(ATTACK_COLORS), breaks = unname(ATTACK_LABELS)) +
        ggplot2::facet_wrap(~predictor, scales = "free_x", nrow = 1) +
        gg_legend_marks() +
        ggplot2::labs(x = NULL, y = "Component + residual (ms)") +
        theme_viz()
    }, bg = VIZ$surface, res = 96)

    output$cooks <- shiny::renderPlot({
      d <- ct$influence
      d$i <- seq_len(nrow(d))
      cut <- ct$cutoffs[["cooks"]]
      top <- d[order(-d$cooks), ][1:5, ]
      d$Attack <- ATTACK_LABELS[d$Attack_Type]
      ggplot2::ggplot(d, ggplot2::aes(i, cooks)) +
        ggplot2::geom_segment(ggplot2::aes(xend = i, yend = 0, colour = Attack), linewidth = 0.6) +
        ggplot2::geom_hline(yintercept = cut, colour = VIZ$warn, linetype = "dashed") +
        ggplot2::annotate("text", x = Inf, y = cut, label = "4 / n", colour = VIZ$warn, hjust = 1.1, vjust = -0.5, size = GG_MM) +
        ggplot2::geom_text(data = top, ggplot2::aes(label = paste("run", Run_ID)), colour = VIZ$ink, size = GG_MM, vjust = -0.5, check_overlap = TRUE) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.12))) +
        ggplot2::scale_colour_manual(values = unname(ATTACK_COLORS), breaks = unname(ATTACK_LABELS)) +
        ggplot2::scale_x_continuous(labels = scales::label_comma()) +
        gg_legend_marks() +
        ggplot2::labs(x = "Run (steady state, in data order)", y = "Cook's distance") +
        theme_viz()
    }, bg = VIZ$surface, res = 96)

    output$influence_note <- shiny::renderUI({
      o <- ct$outliers
      fc <- ct$flag_counts
      note(sprintf("%d of %d runs exceed Cook's 4/n rule of thumb and %d have a |DFBETAS| above 2/√n. ", fc[["cooks"]], ct$n, fc[["dfbetas"]]),
           if (nrow(o)) sprintf("Bonferroni outlier test (studentized residuals): %s. ",
                                paste(sprintf("run %s (p = %s)", o$Run_ID, signif(o$bonferroni_p, 2)), collapse = ", ")),
           {
             inf <- ct$influence
             cpu <- lab$stable$CPU_Usage[match(inf$Run_ID[inf$cooks > ct$cutoffs[["cooks"]]], lab$stable$Run_ID)]
             sprintf("All flagged runs are heavy-load runs: CPU %.0f%% to %.0f%% (median %.0f%%), where a straight line fits worst. ",
                     min(cpu), max(cpu), stats::median(cpu))
           },
           "They are simulated runs, so they are kept; the robust checks on the right show how much they move the estimates.")
    })

    output$robust <- shiny::renderUI({
      r <- ct$robust
      nm <- c("(Intercept)" = "Intercept", PRETTY[PREDICTORS])
      fmt <- function(x) formatC(x, format = "g", digits = 3)
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(lapply(c("Term", "OLS", "SE (OLS)", "SE (HC3)", "Huber", "Without influential"), function(h)
          htmltools::tags$th(class = if (h == "Term") NULL else "num", h)))),
        htmltools::tags$tbody(lapply(seq_len(nrow(r)), function(i) htmltools::tags$tr(
          htmltools::tags$td(nm[[r$term[i]]]),
          htmltools::tags$td(class = "num", fmt(r$ols[i])), htmltools::tags$td(class = "num", fmt(r$se_ols[i])),
          htmltools::tags$td(class = "num", fmt(r$se_hc3[i])), htmltools::tags$td(class = "num", fmt(r$huber[i])),
          htmltools::tags$td(class = "num", fmt(r$without_influential[i]))))))
    })

    output$slopes <- shiny::renderUI({
      s <- ct$slopes
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(lapply(c("Predictor", "Slope, HTTP GET flood (ms per unit)", "Slope, expensive-query flood (ms per unit)", "p-value for the difference"), function(h)
          htmltools::tags$th(class = if (h == "Predictor") NULL else "num", h)))),
        htmltools::tags$tbody(lapply(seq_len(nrow(s)), function(i) htmltools::tags$tr(
          htmltools::tags$td(PRETTY[[s$predictor[i]]]),
          htmltools::tags$td(class = "num", formatC(s$slope_get[i], format = "g", digits = 3)),
          htmltools::tags$td(class = "num", formatC(s$slope_query[i], format = "g", digits = 3)),
          htmltools::tags$td(class = "num", fmt_p(s$p_difference[i]))))))
    })
  })
}
