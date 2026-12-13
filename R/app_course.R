COURSE_TABS <- c(
  overview = "Overview", console = "Attack console", live = "Live attack", analyst = "AI analyst",
  modellab = "Model lab", classical = "Classical toolkit", diagnostics = "Diagnostics",
  drivers = "Drivers", littles = "Little's law", data = "Data and method",
  basics = "Regression basics", logistic = "Logistic regression", selection = "Selection and shrinkage",
  study = "Study"
)

course_facts <- function(lab) {
  cr <- lab$classical$criteria
  mlr <- cr[cr$model == "Multiple linear regression", , drop = FALSE]
  if (!nrow(mlr)) mlr <- cr[1, , drop = FALSE]
  d <- lab$stable
  n <- nrow(d)
  k <- length(PREDICTORS)
  df <- n - k - 1
  r2 <- mlr$r2
  sse <- lab$classical$rss[["mlr"]]
  sst <- sse / (1 - r2)
  ssr <- sst - sse
  co <- lab$diagnostics$mlr$coefs
  tcrit <- qt(0.975, df)
  slopes <- co[co$term != "(Intercept)", , drop = FALSE]
  slopes$t <- slopes$estimate / slopes$se_ols
  slopes$lo <- slopes$estimate - tcrit * slopes$se_ols
  slopes$hi <- slopes$estimate + tcrit * slopes$se_ols
  pick <- function(term) slopes[slopes$term == term, , drop = FALSE]
  r <- stats::cor(d$Packet_Rate, d$Response_Time)
  t_simple <- r * sqrt(n - 2) / sqrt(1 - r^2)
  ft <- lab$classical$ftests
  ft_row <- function(pattern) ft[grepl(pattern, ft$question), , drop = FALSE][1, ]
  shapiro <- lab$diagnostics$mlr$tests[grepl("^Shapiro", lab$diagnostics$mlr$tests$test), , drop = FALSE]
  vif <- lab$diagnostics$mlr$vif
  mon <- lab$cv_summary$monitor
  list(
    n = n, k = k, df = df, r2 = r2, ssr = ssr, sse = sse, sst = sst,
    se_reg = sqrt(sse / df), f = (ssr / k) / (sse / df), f_crit = qf(0.95, k, df),
    t_crit = tcrit, t_crit_simple = qt(0.975, n - 2),
    r2_simple = r^2, t_simple = t_simple,
    cpu = pick("CPU_Usage"), conn = pick("Active_Connections"),
    slopes_sig = sum(slopes$lo > 0 | slopes$hi < 0), slopes_n = nrow(slopes),
    loo_mlr = cr$loo_rmse[cr$model == "Multiple linear regression"][1],
    loo_poly = cr$loo_rmse[grepl("^Polynomial", cr$model)][1],
    r2_poly = cr$r2[grepl("^Polynomial", cr$model)][1],
    poly_degree = lab$classical$poly_degree,
    f_curve = ft_row("^Is curvature")$F,
    f_band = ft_row("^Does bandwidth add anything, given")$F,
    p_band = ft_row("^Does bandwidth add anything, given")$p_value,
    shapiro_w = shapiro$statistic[1],
    mape_mlr = mon["mlr", "mape"],
    vif_max = max(vif), vif_name = names(vif)[which.max(vif)],
    n_runs = nrow(lab$runs)
  )
}

COURSE_QUESTS <- c(s1 = "s1", s2 = "s2", s3 = "s3", s3ci = "s3", s4 = "s4", s5 = "s5", s6 = "s6",
                   rev_ss = "revision", rev_cmp = "revision", rev_anova = "revision",
                   a1 = "s3", a2 = "revision", a3 = "s3")

course_p <- function(p) if (is.na(p)) "n/a" else if (p < 0.001) "p < 0.001" else sprintf("p = %.2f", p)

COURSE_LECTURES <- data.frame(
  key = c("s1", "s2", "s3", "s3ci", "s4", "s5", "s6", "rev_ss", "rev_cmp", "rev_anova", "a1", "a2", "a3"),
  lecture = c("Section 1", "Section 2", "Section 3", "Section 3", "Section 4", "Section 5", "Section 6",
              "Revision", "Revision", "Revision", "Assignment 1", "Assignment 2", "Assignment 3"),
  topic = c("Line of regression, R\u00b2 = SSR/SST", "S.E of the regression and of coefficients",
            "t-test: |t| > t_critical \u2192 reject H0", "95% confidence interval for a slope",
            "Multiple regression: b = (X'X)\u207b\u00b9 X'Y", "t for each coefficient, against t_critical",
            "Overall F-test: F > F_critical \u2192 reject H0", "SST = SSR + SSE",
            "Which model is better? R\u00b2 up, S.E down", "anova(model1, model2): does a new variable help?",
            "Residuals: random scatter around 0", "Is the model accurate? R\u00b2 and S.E",
            "Confidence interval or t-test?"),
  tab = c("basics", "basics", "basics", "basics", "basics", "basics", "basics", "basics", "modellab", "classical",
          "diagnostics", "modellab", "basics"),
  stringsAsFactors = FALSE)

course_beyond <- function() {
  why <- function(key, name, why, tab) data.frame(key = key, name = name, why = why, tab = tab, stringsAsFactors = FALSE)
  rbind(
    why("x_gam", "GAM", "Bends with load where a straight line cannot.", "modellab"),
    why("x_gamma", "Gamma GLM", "Keeps times positive and spread growing with the mean.", "classical"),
    why("x_conf", "Conformal intervals", "Interval coverage checked on held-out runs.", "console"),
    why("x_shap", "Shapley values", "Shows which input pushed this prediction up.", "drivers"),
    why("x_logit", "Logistic regression", "Predicts whether a run saturates, with odds ratios.", "logistic"),
    why("x_knee", "Segmented knee", "Finds the load where response time bends.", "selection"),
    why("x_lasso", "Lasso", "Drops weak inputs when predictors are correlated.", "selection"),
    why("x_ewma", "EWMA early warning", "Raises the alarm before users feel the breach.", "live"),
    why("x_ai", "AI analyst", "Answers in words; code checks every number.", "analyst"),
    why("x_sim", "Queueing simulator", "Known mechanism, so every model can be tested.", "data"))
}

course_rows <- function(lab) {
  f <- course_facts(lab)
  lec <- function(key, lecture, topic, tab, value, label) {
    st <- COURSE_LECTURES[COURSE_LECTURES$key == key, , drop = FALSE]
    data.frame(key = key, lecture = st$lecture, topic = st$topic, tab = st$tab, value = value, label = label,
               quest = unname(COURSE_QUESTS[key]), stringsAsFactors = FALSE)
  }
  decision <- function(t, crit) if (abs(t) > crit) "reject H0" else "keep H0"
  lectures <- rbind(
    lec("s1", "Section 1", "Line of regression, R² = SSR/SST", "basics",
        fmt_pct(100 * f$r2_simple), "R², Packet_Rate alone"),
    lec("s2", "Section 2", "S.E of the regression and of coefficients", "basics",
        sprintf("%.2f ms", f$se_reg), sprintf("S.E of the regression, df = %d", f$df)),
    lec("s3", "Section 3", "t-test: |t| > t_critical → reject H0", "basics",
        sprintf("t = %.1f vs %.2f", f$t_simple, f$t_crit_simple),
        sprintf("Packet_Rate alone: %s", decision(f$t_simple, f$t_crit_simple))),
    lec("s3ci", "Section 3", "95% confidence interval for a slope", "basics",
        sprintf("%.2f to %.2f", f$conn$lo, f$conn$hi), "ms per active connection"),
    lec("s4", "Section 4", "Multiple regression: b = (X'X)⁻¹ X'Y", "basics",
        fmt_pct(100 * f$r2), sprintf("R², %d predictors, n = %d", f$k, f$n)),
    lec("s5", "Section 5", "t for each coefficient, against t_critical", "basics",
        sprintf("t = %.1f vs %.2f", f$cpu$t, f$t_crit), sprintf("CPU_Usage: %s", decision(f$cpu$t, f$t_crit))),
    lec("s6", "Section 6", "Overall F-test: F > F_critical → reject H0", "basics",
        sprintf("F = %s vs %.1f", fmt_num(f$f, 1), f$f_crit), sprintf("df = %d and %d", f$k, f$df)),
    lec("rev_ss", "Revision", "SST = SSR + SSE", "basics",
        fmt_num(f$sse), sprintf("SSE, of SST %s (ms²)", fmt_num(f$sst))),
    lec("rev_cmp", "Revision", "Which model is better? R² up, S.E down", "modellab",
        sprintf("%.1f → %.1f ms", f$loo_mlr, f$loo_poly), "leave-one-out error, linear to polynomial"),
    lec("rev_anova", "Revision", "anova(model1, model2): does a new variable help?", "classical",
        sprintf("F = %.2f", f$f_band), sprintf("bandwidth, %s", course_p(f$p_band))),
    lec("a1", "Assignment 1", "Residuals: random scatter around 0", "diagnostics",
        sprintf("W = %.2f", f$shapiro_w), "Shapiro-Wilk on the residuals"),
    lec("a2", "Assignment 2", "Is the model accurate? R² and S.E", "modellab",
        fmt_pct(f$mape_mlr, 0), "cross-validated error of the linear model at heavy load"),
    lec("a3", "Assignment 3", "Confidence interval or t-test?", "basics",
        sprintf("%d of %d", f$slopes_sig, f$slopes_n), "slopes whose 95% CI excludes 0")
  )

  req <- function(key, requirement, detail, tab, ok) {
    data.frame(key = key, requirement = requirement, detail = detail, tab = tab, ok = ok, stringsAsFactors = FALSE)
  }
  has <- function(fn) exists(fn, mode = "function")
  brief <- rbind(
    req("b_mlr", "Multiple linear regression", sprintf("R² %.3f on %d predictors", f$r2, f$k), "basics",
        !is.null(lab$diagnostics$mlr)),
    req("b_poly", "Polynomial regression", sprintf("degree %d, R² %.3f", f$poly_degree, f$r2_poly), "classical",
        !is.null(lab$diagnostics$poly)),
    req("b_pred", "Predicted response time", "with three 95% intervals", "console", has("console_server")),
    req("b_load", "Expected server load", "load, headroom and SLA verdict", "console", has("console_server")),
    req("b_chart", "Packet_Rate vs Response_Time chart", "one curve per attack type", "overview", has("overview_server")),
    req("b_vif", "VIF with car", sprintf("highest %.1f, %s", f$vif_max, f$vif_name), "diagnostics",
        length(lab$diagnostics$mlr$vif) > 0),
    req("b_csv", "CSV dataset", sprintf("%s runs, download and upload", fmt_num(f$n_runs)), "data",
        is.data.frame(lab$runs) && nrow(lab$runs) > 0),
    req("b_shiny", "Shiny interface", "one app, one tab per question", "overview", has("overview_ui"))
  )

  beyond <- course_beyond()
  list(lectures = lectures, brief = brief, beyond = beyond, facts = f)
}

course_css <- "
.cmap { display: flex; flex-direction: column; gap: var(--gap); }
.cmap-list { display: flex; flex-direction: column; border-top: 1px solid var(--rule-strong); }
.cmap-row { display: flex; flex-wrap: wrap; align-items: center; gap: var(--sp-2) var(--sp-4); min-height: 3.25rem;
  padding: var(--sp-2) 0; border-bottom: 1px solid var(--rule); }
.cmap-row .shiny-input-container { margin: 0; width: auto; }
.cmap-row .form-check { margin: 0; min-height: 0; }
.cmap-main { display: flex; flex-direction: column; flex: 1 1 18rem; min-width: 0; }
.cmap-topic { font-weight: 600; color: var(--ink); }
.cmap-tag { color: var(--ink2); font-size: var(--fs-small); }
.cmap-why { color: var(--ink3); font-size: var(--fs-note); }
.cmap-val { flex: 0 1 15rem; min-width: 8rem; min-height: 2.4rem; }
.cmap-num { display: block; font-size: 0.95rem; font-weight: 700; white-space: nowrap; }
.cmap-numlab { display: block; color: var(--ink2); font-size: var(--fs-small); line-height: 1.3; }
.cmap-chip { display: inline-flex; align-items: center; border: 1px solid var(--rule-strong); border-radius: 999px;
  padding: 0.15rem 0.75rem; font-size: var(--fs-small); font-weight: 600; color: var(--ink2); white-space: nowrap; text-decoration: none; }
.cmap-chip:hover, .cmap-chip:focus-visible { color: var(--enamel); border-color: var(--enamel); }
.cmap-practise { font-size: var(--fs-small); white-space: nowrap; }
.cmap-row .status-chip { font-size: 0.74rem; padding: 0.08rem 0.5rem; }
.cmap-slot { min-height: calc(8 * 3.25rem); }
.cmap-slot:has(> .shiny-html-output:empty) { background-image: repeating-linear-gradient(to bottom, transparent 0, transparent calc(3.25rem - 1px), var(--rule) calc(3.25rem - 1px), var(--rule) 3.25rem); }
"

course_open_chip <- function(ns, key, tab, what) {
  shiny::actionLink(ns(paste0("go_", key)), COURSE_TABS[[tab]], class = "cmap-chip",
                    `aria-label` = sprintf("Open %s: %s", COURSE_TABS[[tab]], what))
}

course_lecture_row <- function(ns, r, value) {
  htmltools::tags$div(
    class = "cmap-row",
    shiny::checkboxInput(ns(paste0("tick_", r$key)),
                         htmltools::span(class = "visually-hidden", paste("Done:", r$topic)), value = FALSE),
    htmltools::tags$div(class = "cmap-main",
                        htmltools::span(class = "cmap-tag", r$lecture),
                        htmltools::span(class = "cmap-topic", r$topic)),
    htmltools::span(class = "cmap-val", value),
    course_open_chip(ns, r$key, r$tab, r$topic),
    shiny::actionLink(ns(paste0("pr_", r$key)), "Practise", class = "cmap-practise",
                      `aria-label` = sprintf("Practise %s in the Study tab", r$topic)))
}

course_beyond_list <- function(ns) {
  d <- course_beyond()
  htmltools::tags$div(class = "cmap-list", lapply(seq_len(nrow(d)), function(i) {
    r <- d[i, ]
    htmltools::tags$div(
      class = "cmap-row",
      htmltools::tags$div(class = "cmap-main", htmltools::span(class = "cmap-topic", r$name),
                          htmltools::span(class = "cmap-why", r$why)),
      course_open_chip(ns, r$key, r$tab, r$name))
  }))
}

course_ui <- function(id) {
  ns <- shiny::NS(id)
  lec <- COURSE_LECTURES
  htmltools::tags$div(
    class = "cmap",
    page_head("Course map", "Tick each lecture, then open where it lives."),
    page_section(
      "In the lectures",
      htmltools::tags$div(class = "cmap-list", lapply(seq_len(nrow(lec)), function(i) {
        course_lecture_row(ns, lec[i, ], shiny::uiOutput(ns(paste0("val_", lec$key[i])), inline = TRUE))
      })),
      note = shiny::uiOutput(ns("progress"), inline = TRUE)),
    page_section("In the project brief",
                 htmltools::tags$div(class = "cmap-slot", shiny::uiOutput(ns("brief")))),
    page_section("Beyond the course", course_beyond_list(ns)),
    htmltools::tags$style(htmltools::HTML(course_css))
  )
}

course_met_chip <- function(ok) {
  if (isTRUE(ok)) {
    htmltools::tags$span(class = "status-chip", style = sprintf("--chip:%s", VIZ$good),
                         htmltools::tags$span(`aria-hidden` = "true", "✓"), "Met")
  } else {
    htmltools::tags$span(class = "status-chip", style = sprintf("--chip:%s", VIZ$critical),
                         bsicons::bs_icon("x-octagon-fill", a11y = "deco"), "Missing")
  }
}

course_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rows <- course_rows(lab)

    output$lectures <- shiny::renderUI({
      d <- rows$lectures
      htmltools::tags$div(class = "cmap-list", lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        course_lecture_row(ns, r, htmltools::tagList(htmltools::span(class = "cmap-num num", r$value),
                                                     htmltools::span(class = "cmap-numlab", r$label)))
      }))
    })
    for (key in rows$lectures$key) local({
      r <- rows$lectures[rows$lectures$key == key, , drop = FALSE]
      output[[paste0("val_", key)]] <- shiny::renderUI(htmltools::tagList(
        htmltools::span(class = "cmap-num num", r$value), htmltools::span(class = "cmap-numlab", r$label)))
    })

    output$brief <- shiny::renderUI({
      d <- rows$brief
      htmltools::tags$div(class = "cmap-list", lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        htmltools::tags$div(
          class = "cmap-row",
          course_met_chip(r$ok),
          htmltools::tags$div(class = "cmap-main", htmltools::span(class = "cmap-topic", r$requirement),
                              htmltools::span(class = "cmap-why", r$detail)),
          course_open_chip(ns, r$key, r$tab, r$requirement))
      }))
    })

    output$beyond <- shiny::renderUI(course_beyond_list(ns))

    ticked <- shiny::reactive({
      keys <- rows$lectures$key
      sum(vapply(keys, function(k) isTRUE(input[[paste0("tick_", k)]]), logical(1)))
    })
    output$progress <- shiny::renderUI({
      htmltools::span(class = "cmap-progress", sprintf("%d of %d ticked", ticked(), nrow(rows$lectures)))
    })

    go <- shiny::reactiveVal(NULL)
    count <- 0L
    targets <- stats::setNames(
      c(rows$lectures$tab, rows$brief$tab, rows$beyond$tab),
      c(rows$lectures$key, rows$brief$key, rows$beyond$key))
    for (key in names(targets)) local({
      k <- key
      shiny::observeEvent(input[[paste0("go_", k)]], {
        count <<- count + 1L
        go(list(tab = targets[[k]], n = count))
      }, ignoreInit = TRUE)
    })

    for (key in rows$lectures$key) local({
      k <- key
      q <- rows$lectures$quest[rows$lectures$key == k]
      shiny::observeEvent(input[[paste0("pr_", k)]], {
        count <<- count + 1L
        go(list(tab = "study", n = count, quest = q))
      })
    })

    list(go = go, ticked = ticked)
  })
}
