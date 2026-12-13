.basics_cache <- new.env(parent = emptyenv())
basics_results <- function(lab) {
  if (is.null(.basics_cache$res)) .basics_cache$res <- course_inference(lab$stable)
  .basics_cache$res
}

basics_matrix_table <- function(M, digits = 4) {
  cell <- function(v) formatC(v, format = "g", digits = digits, big.mark = ",")
  htmltools::tags$table(class = "table diag-table",
    htmltools::tags$thead(htmltools::tags$tr(
      htmltools::tags$th(""), lapply(colnames(M), function(h) htmltools::tags$th(class = "num", h)))),
    htmltools::tags$tbody(lapply(seq_len(nrow(M)), function(i) htmltools::tags$tr(
      htmltools::tags$td(rownames(M)[i]),
      lapply(seq_len(ncol(M)), function(j) htmltools::tags$td(class = "num", cell(M[i, j])))))))
}

basics_term_label <- function(x) ifelse(x == "(Intercept)", "Intercept", PRETTY[x])
basics_g <- function(x, digits = 3) formatC(x, format = "g", digits = digits)

basics_style <- function() htmltools::tags$style(htmltools::HTML("
.es-table td.verdict-cell, .al-table td.meaning { white-space: normal; }
.es-table .ci, .es-table .sub { color: var(--bs-secondary-color, #6b7280); font-size: .875em; }
.es-verdicts { list-style: none; padding: 0; margin: .6rem 0 0; }
.es-verdicts li { padding: .15rem 0; }
.es-verdicts li.biggest { font-weight: 600; }
.al { display: inline-flex; align-items: center; gap: .35rem; padding: .1rem .55rem; border-radius: 999px;
      font-weight: 600; font-size: .875em; white-space: nowrap; border: 1px solid var(--al, #888);
      color: var(--al-ink, inherit); background: var(--al-bg, transparent); }
.al-ok { --al: var(--ok, #2FA163); --al-bg: var(--ok-tint, rgba(47,161,99,.14)); --al-ink: var(--ok-ink, inherit); }
.al-watch { --al: var(--risk, #F4C20D); --al-bg: var(--risk-tint, rgba(244,194,13,.16)); }
.al-fail { --al: var(--breach, #F2701A); --al-bg: var(--breach-tint, rgba(242,112,26,.16)); }
.al-table td.fix { min-width: 14rem; }
.al-table td.stat { white-space: nowrap; }
.al-table .test { color: var(--bs-secondary-color, #6b7280); font-size: .875em; display: block; }
.al-summary { display: flex; gap: .6rem; flex-wrap: wrap; margin-bottom: .6rem; }
.fitted-eq { font-size: 1.0625rem; font-weight: 600; }
"))

basics_light <- function(status) {
  s <- switch(status, ok = list("Pass", "check-circle-fill"), watch = list("Watch", "exclamation-triangle-fill"),
              fail = list("Fail", "x-octagon-fill"))
  htmltools::tags$span(class = paste("al", paste0("al-", status)), bsicons::bs_icon(s[[2]], a11y = "deco"), s[[1]])
}

basics_decision_chip <- function(reject) {
  htmltools::tags$span(class = paste("al", if (reject) "al-ok" else "al-watch"),
    bsicons::bs_icon(if (reject) "check-circle-fill" else "dash-circle-fill", a11y = "deco"),
    if (reject) "Reject H0" else "Keep H0")
}

basics_effect_table <- function(es) {
  sp <- function(x) htmltools::tags$span(x)
  num <- function(...) htmltools::tags$td(class = "num", ...)
  htmltools::tags$table(class = "table diag-table es-table",
    htmltools::tags$thead(htmltools::tags$tr(
      htmltools::tags$th("Predictor"), htmltools::tags$th(class = "num", "Effect in real units (95% CI)"),
      htmltools::tags$th(class = "num", "Standardized β"), htmltools::tags$th(class = "num", "Partial R²"),
      htmltools::tags$th(class = "num", "t vs t_crit"), htmltools::tags$th("Decision"), htmltools::tags$th(class = "num", "p-value"))),
    htmltools::tags$tbody(lapply(seq_len(nrow(es)), function(i) htmltools::tags$tr(
      htmltools::tags$td(basics_term_label(es$term[i])),
      num(sp(basics_g(es$estimate[i])), htmltools::tags$br(),
          htmltools::tags$span(class = "ci", sprintf("%s to %s", basics_g(es$lower[i]), basics_g(es$upper[i])))),
      num(sp(sprintf("%.2f", es$beta[i]))),
      num(sp(sprintf("%.3f", es$partial_r2[i]))),
      num(sp(sprintf("%.2f", es$t[i])), htmltools::tags$span(class = "sub", " vs "), sp(sprintf("±%.2f", es$t_crit[i]))),
      htmltools::tags$td(basics_decision_chip(es$reject[i])),
      num(sp(fmt_p(es$p[i])))))))
}

basics_verdicts <- function(es) {
  sp <- function(x) htmltools::tags$span(x)
  htmltools::tags$ul(class = "es-verdicts", lapply(seq_len(nrow(es)), function(i) {
    e <- es[i, ]
    ci <- if (e$lower < 0) sprintf("%s to %s", basics_g(e$lower), basics_g(e$upper)) else sprintf("%s–%s", basics_g(e$lower), basics_g(e$upper))
    htmltools::tags$li(class = if (e$biggest) "biggest",
      sp(sprintf("Each extra %s %s", e$unit, e$direction)), sp(sprintf(" %s ms ", basics_g(abs(e$estimate)))),
      sp("(95% CI "), sp(ci), sp(")"),
      sp(if (!e$reject) ", not distinguishable from zero." else if (e$biggest) ", the biggest effect." else "."))
  }))
}

assumption_checker_ui <- function(a) {
  ex <- attr(a, "extra")
  cnt <- table(factor(a$status, c("ok", "watch", "fail")))
  htmltools::tagList(
    htmltools::div(class = "al-summary",
      lapply(c("ok", "watch", "fail"), function(s) htmltools::span(basics_light(s), htmltools::tags$strong(unname(cnt[s]))))),
    htmltools::tags$table(class = "table diag-table al-table",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Assumption"), htmltools::tags$th("Light"),
        htmltools::tags$th(class = "num", "Statistic"), htmltools::tags$th(class = "num", "p-value"),
        htmltools::tags$th("What it means"), htmltools::tags$th("The fix we used"))),
      htmltools::tags$tbody(lapply(seq_len(nrow(a)), function(i) {
        stat <- if (a$assumption[i] == "Influential points") sprintf("%d runs", a$statistic[i]) else sprintf("%.*f", if (a$assumption[i] == "Normal residuals") 3 else 2, a$statistic[i])
        if (a$assumption[i] == "Constant variance") stat <- sprintf("%.1f", a$statistic[i])
        extra <- if (a$assumption[i] == "Constant variance")
          htmltools::tags$span(class = "test", sprintf("White: %.1f, p %s", ex[[i]]$white, fmt_p(ex[[i]]$white_p)))
        else if (a$assumption[i] == "Normal residuals") htmltools::tags$span(class = "test", sprintf("Q-Q: skew %.2f, excess kurtosis %.1f", ex[[i]]$skew, ex[[i]]$kurtosis))
        htmltools::tags$tr(
          htmltools::tags$td(htmltools::tags$strong(a$assumption[i]), htmltools::tags$span(class = "test", a$test[i])),
          htmltools::tags$td(basics_light(a$status[i])),
          htmltools::tags$td(class = "num stat", stat, extra),
          htmltools::tags$td(class = "num", if (is.na(a$p[i])) "n/a" else fmt_p(a$p[i])),
          htmltools::tags$td(class = "meaning", a$meaning[i]),
          htmltools::tags$td(class = "meaning fix", a$fix[i]))
      }))))
}

basics_assumptions <- function(lab) {
  if (is.null(.basics_cache$assume)) .basics_cache$assume <- course_assumptions(lab$stable)
  .basics_cache$assume
}

basics_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    page_head("Regression basics", "The course's steps, done by hand, checked against lm().",
              course = "Sections 1 to 5"),
    basics_style(),
    page_section("Fitted model",
      htmltools::p(class = "fitted-eq num", shiny::textOutput(ns("equation"), inline = TRUE)),
      htmltools::p(class = "num", shiny::textOutput(ns("r2_line"), inline = TRUE))),
    page_section("Effects and tests",
      bslib::card(
        bslib::card_header("Effect sizes before p-values"),
        shiny::uiOutput(ns("effects")),
        shiny::uiOutput(ns("effect_verdicts")),
        howto("Read the size of the effect first, then ask whether it is distinguishable from zero.",
              "The coefficient is in real units. The standardized beta puts the predictors on one scale (b times sd(x) over sd(y)). The partial R² is t² / (t² + df): the share of the variation left over by the other predictors that this one explains. The p-value comes last.")
      ),
      grid_main(
        bslib::card(
          bslib::card_header("t-tests and confidence intervals"),
          htmltools::p(class = "hypotheses", htmltools::span("H0: βj = 0"), " vs ", htmltools::span("H1: βj ≠ 0")),
          shiny::uiOutput(ns("coef")),
          shiny::uiOutput(ns("coef_note")),
          howto("Reject H0: β_j = 0 when |t| is above t_crit.",
                "t = b_j / SE(b_j), with n − p − 1 degrees of freedom. The 95% interval is b_j ± t_crit · SE(b_j); it excludes 0 exactly when the test rejects.")
        ),
        bslib::card(
          bslib::card_header("ANOVA and the overall F-test"),
          htmltools::p(class = "hypotheses", htmltools::span("H0: β1 = β2 = β3 = β4 = 0"), " vs ", htmltools::span("H1: at least one βj ≠ 0")),
          shiny::uiOutput(ns("anova")),
          shiny::uiOutput(ns("compare")),
          howto("Reject H0 (all slopes are 0) when F is above F_crit.",
                "SST = SSR + SSE. MSR = SSR / p, MSE = SSE / (n − p − 1), F = MSR / MSE. R² = SSR / SST; adjusted R² divides each sum of squares by its degrees of freedom.")
        ))),
    page_section("Matrix form",
      bslib::card(
        bslib::card_header("Matrix form: b = (X′X)⁻¹ X′Y"),
        shiny::uiOutput(ns("matrix")),
        fig_cap(shiny::textOutput(ns("matrix_line"), inline = TRUE)),
        howto("The normal equations (X′X) b = X′Y are solved with solve(), then compared with lm().",
              "X has a column of ones for the intercept and one column per predictor.")
      )),
    page_section("Bands and checks",
      grid_main(
        bslib::card(
          bslib::card_header("Confidence band vs prediction band"),
          plotly::plotlyOutput(ns("bands"), height = "340px"),
          fig_cap(shiny::textOutput(ns("bands_line"), inline = TRUE)),
          howto("The prediction band is wider: individual runs scatter far more than the mean moves.",
                "The confidence band covers the average response at each CPU usage; the other predictors are held at their means. The prediction band covers one new run, so it adds the run-to-run scatter (MSE).")
        ),
        bslib::card(
          bslib::card_header("Simple regression: packet rate alone"),
          plotly::plotlyOutput(ns("simple"), height = "340px"),
          shiny::uiOutput(ns("simple_table")),
          fig_cap(shiny::textOutput(ns("simple_line"), inline = TRUE)),
          howto("Significant and useful are different questions.",
                "Significant means the slope is unlikely to be exactly 0. Useful means the line explains much of the variation (R²).")
        )),
      grid_2(
        bslib::card(
          bslib::card_header("More assumption checks"),
          shiny::uiOutput(ns("diag")),
          howto("Durbin–Watson near 2 means no autocorrelation.",
                "Durbin–Watson checks independence in data order. The White test is the Breusch–Pagan test with squares and cross-products of the predictors. The condition number is the square root of the largest over the smallest eigenvalue of the standardised predictors; above about 30 signals harmful collinearity.")
        ),
        bslib::card(
          bslib::card_header("Weighted least squares"),
          shiny::uiOutput(ns("wls")),
          fig_cap(shiny::textOutput(ns("wls_line"), inline = TRUE)),
          howto("Each run is weighted by 1 / spread².",
                "The error spread is modelled from the fitted value and each run is weighted by 1 / spread². This repairs the unequal variance, not the curvature.")
        )))
  )
}

basics_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    r <- basics_results(lab)
    th <- function(h, num = TRUE) htmltools::tags$th(class = if (num) "num", h)
    td <- function(x, num = TRUE, cls = NULL) htmltools::tags$td(class = paste(c(if (num) "num", cls), collapse = " "), x)

    es <- course_effect_sizes(lab$stable)
    output$effects <- shiny::renderUI(basics_effect_table(es))
    output$effect_verdicts <- shiny::renderUI(basics_verdicts(es))

    output$coef <- shiny::renderUI({
      tab <- r$coef$table
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(th("Term", FALSE), th("b_j"), th("SE(b_j)"), th("|t|"),
                                                 th(sprintf("t_crit (df %d)", r$coef$df)), th("Decision", FALSE), th("p-value"), th("95% CI"))),
        htmltools::tags$tbody(lapply(seq_len(nrow(tab)), function(i) htmltools::tags$tr(
          td(basics_term_label(tab$term[i]), FALSE), td(basics_g(tab$estimate[i])), td(basics_g(tab$se[i])),
          td(sprintf("%.2f", abs(tab$t[i]))), td(sprintf("%.2f", tab$t_crit[i])),
          td(if (tab$reject[i]) "Reject H0" else "Fail to reject", FALSE, if (tab$reject[i]) "best"),
          td(fmt_p(tab$p[i])), td(sprintf("%s to %s", basics_g(tab$lower[i]), basics_g(tab$upper[i])))))))
    })
    output$coef_note <- shiny::renderUI(htmltools::tagList(
      note(r$coef$sentence), lapply(unname(r$coef$sentences), function(s) htmltools::tags$p(class = "viz-note", s))))
    output$equation <- shiny::renderText(course_equation(lab$stable))
    output$r2_line <- shiny::renderText(course_r2_line(lab$stable))

    output$anova <- shiny::renderUI({
      a <- r$anova
      htmltools::tagList(
        htmltools::tags$table(class = "table diag-table",
          htmltools::tags$thead(htmltools::tags$tr(th("Source", FALSE), th("SS"), th("df"), th("MS"))),
          htmltools::tags$tbody(lapply(seq_len(nrow(a$table)), function(i) htmltools::tags$tr(
            td(c("Regression (SSR)", "Error (SSE)", "Total (SST)")[i], FALSE), td(fmt_num(a$table$ss[i])), td(a$table$df[i]),
            td(if (is.na(a$table$ms[i])) "" else sprintf("%s (%s)", fmt_num(a$table$ms[i], 1), c("MSR", "MSE")[i])))))),
        htmltools::tags$table(class = "table diag-table",
          htmltools::tags$tbody(
            htmltools::tags$tr(td("F = MSR / MSE", FALSE), td(sprintf("%.1f on (%d, %d) df", a$F, a$df1, a$df2))),
            htmltools::tags$tr(td("F_crit (α = 0.05)", FALSE), td(sprintf("%.2f", a$F_crit))),
            htmltools::tags$tr(td("Decision", FALSE), td(if (a$reject) "Reject H0" else "Fail to reject", FALSE, if (a$reject) "best")),
            htmltools::tags$tr(td("p-value", FALSE), td(fmt_p(a$p))),
            htmltools::tags$tr(td("R², adjusted R²", FALSE), td(sprintf("%.3f, %.3f", a$r2, a$adj_r2))),
            htmltools::tags$tr(td("S.E. of the regression", FALSE), td(sprintf("%.2f ms", a$sigma))))))
    })
    output$compare <- shiny::renderUI({
      cmp <- course_model_compare(lab$stable)
      htmltools::tagList(htmltools::tags$small(class = "text-secondary", "Compare models by S.E. and R²"),
        htmltools::tags$table(class = "table diag-table",
          htmltools::tags$thead(htmltools::tags$tr(th("Model", FALSE), th("S.E. (ms)"), th("R²"), th("Adjusted R²"))),
          htmltools::tags$tbody(lapply(seq_len(nrow(cmp)), function(i) htmltools::tags$tr(
            td(cmp$model[i], FALSE), td(sprintf("%.2f", cmp$se[i])), td(sprintf("%.3f", cmp$r2[i])), td(sprintf("%.3f", cmp$adj_r2[i])))))),
        note("A smaller S.E. and a higher adjusted R² mean a better fit; the weighted fit trades a little overall fit for correct standard errors."))
    })

    output$matrix <- shiny::renderUI({
      m <- r$matrix
      nm <- c("Intercept", unname(PRETTY[PREDICTORS]))
      XtX <- m$XtX; dimnames(XtX) <- list(nm, nm)
      XtY <- m$XtY; dimnames(XtY) <- list(nm, "X′Y")
      b <- m$b; dimnames(b) <- list(nm, "b")
      bslib::layout_columns(col_widths = c(7, 2, 3),
        htmltools::div(htmltools::tags$small(class = "text-secondary", "X′X"), basics_matrix_table(XtX)),
        htmltools::div(htmltools::tags$small(class = "text-secondary", "X′Y"), basics_matrix_table(XtY)),
        htmltools::div(htmltools::tags$small(class = "text-secondary", "b = (X′X)⁻¹ X′Y"), basics_matrix_table(b)))
    })
    output$matrix_line <- shiny::renderText(
      sprintf("The matrix solution on %d runs matches lm(): largest absolute difference %.1e.", r$matrix$n, r$matrix$max_diff))

    output$bands <- plotly::renderPlotly({
      g <- r$bands$grid
      d <- lab$stable
      plotly::plot_ly() |>
        plotly::add_ribbons(data = g, x = ~x, ymin = ~pi_lwr, ymax = ~pi_upr, name = "95% prediction band",
                            fillcolor = rgba(ROLE$context, 0.18), line = list(width = 0), hoverinfo = "skip") |>
        plotly::add_ribbons(data = g, x = ~x, ymin = ~ci_lwr, ymax = ~ci_upr, name = "95% confidence band",
                            fillcolor = rgba(ROLE$model, 0.45), line = list(width = 0), hoverinfo = "skip") |>
        plotly::add_markers(data = d, x = ~CPU_Usage, y = ~Response_Time, name = "Runs",
                            marker = viz_marker(ROLE$observed, size = 5, opacity = 0.35, ring = 0),
                            hovertemplate = "CPU %{x:.0f}%<br>%{y:.1f} ms<extra></extra>") |>
        plotly::add_lines(data = g, x = ~x, y = ~fit, name = "Fitted mean", line = viz_line(ROLE$model, 2.5),
                          hovertemplate = "CPU %{x:.0f}%<br>mean %{y:.1f} ms<extra></extra>") |>
        viz_layout(x = list(title = "CPU usage (%)"), y = list(title = "Response time (ms)"))
    })
    output$bands_line <- shiny::renderText(
      sprintf("At average CPU, the confidence band is %.1f ms wide and the prediction band %.1f ms.",
              r$bands$ci_width_mid, r$bands$pi_width_mid))

    output$simple <- plotly::renderPlotly({
      s <- r$simple
      plotly::plot_ly() |>
        plotly::add_markers(data = lab$stable, x = ~Packet_Rate, y = ~Response_Time, name = "Runs",
                            marker = viz_marker(ROLE$observed, size = 5, opacity = 0.35, ring = 0),
                            hovertemplate = "%{x:,.0f} pkt/s<br>%{y:.1f} ms<extra></extra>") |>
        plotly::add_lines(data = s$fit, x = ~x, y = ~y, name = "Least-squares line", line = viz_line(ROLE$model, 2.5)) |>
        viz_layout(x = list(title = "Packet rate (pkt/s)"), y = list(title = "Response time (ms)"))
    })
    output$simple_table <- shiny::renderUI({
      s <- r$simple
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(th("Slope b₁ (ms per pkt/s)"), th("t"), th("p-value"), th("r"), th("R²"))),
        htmltools::tags$tbody(htmltools::tags$tr(td(basics_g(s$slope)), td(sprintf("%.2f", s$t)), td(fmt_p(s$p)),
                                                 td(sprintf("%.3f", s$r)), td(fmt_pct(100 * s$r2)))))
    })
    output$simple_line <- shiny::renderText({
      s <- r$simple
      mt <- r$coef$table$t[r$coef$table$term == s$x]
      sprintf("Alone, packet rate is %s (t = %.2f, p = %s), explaining %s; with the other three predictors, t = %.1f.",
              s$verdict, s$t, fmt_p(s$p), fmt_pct(100 * s$r2), mt)
    })

    output$diag <- shiny::renderUI({
      dg <- r$diag
      rows <- list(
        list("Durbin–Watson", sprintf("%.2f", dg$dw), fmt_p(dg$dw_p), if (dg$dw_p < 0.05) "Autocorrelated" else "No autocorrelation"),
        list("Breusch–Pagan", sprintf("%.1f (df %d)", dg$bp, dg$bp_df), fmt_p(dg$bp_p), if (dg$bp_p < 0.05) "Unequal variance" else "Equal variance"),
        list("White", sprintf("%.1f (df %d)", dg$white, dg$white_df), fmt_p(dg$white_p), if (dg$white_p < 0.05) "Unequal variance" else "Equal variance"),
        list("Condition number", sprintf("%.1f", dg$condition_number), "", if (dg$condition_number > 30) "Harmful collinearity" else "Below 30"))
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(th("Check", FALSE), th("Statistic"), th("p-value"), th("Reading", FALSE))),
        htmltools::tags$tbody(lapply(rows, function(x) htmltools::tags$tr(td(x[[1]], FALSE), td(x[[2]]), td(x[[3]]), td(x[[4]], FALSE, "meaning")))))
    })

    output$wls <- shiny::renderUI({
      w <- r$wls
      tab <- w$table
      htmltools::tags$table(class = "table diag-table",
        htmltools::tags$thead(htmltools::tags$tr(th("Term", FALSE), th("SE (OLS)"), th("SE (WLS)"), th("p (OLS)"), th("p (WLS)"))),
        htmltools::tags$tbody(lapply(seq_len(nrow(tab)), function(i) htmltools::tags$tr(
          td(basics_term_label(tab$term[i]), FALSE), td(basics_g(tab$se_ols[i])), td(basics_g(tab$se_wls[i])),
          td(fmt_p(tab$p_ols[i])), td(fmt_p(tab$p_wls[i]))))))
    })
    output$wls_line <- shiny::renderText({
      w <- r$wls
      sprintf("Breusch–Pagan falls from %.1f (p %s) to %.2f (p %s) after weighting.",
              w$bp_before, fmt_p(w$bp_before_p), w$bp_after, fmt_p(w$bp_after_p))
    })
  })
}
