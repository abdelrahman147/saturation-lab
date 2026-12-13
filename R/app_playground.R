PLAYGROUND_X <- "CPU_Usage"
PLAYGROUND_Y <- "Response_Time"

playground_five <- function() data.frame(x = 1:5, y = c(2, 3, 5, 7, 9))

playground_pool <- function(lab) {
  st <- lab$stable
  d <- data.frame(x = st[[PLAYGROUND_X]], y = st[[PLAYGROUND_Y]])
  d <- d[stats::complete.cases(d) & is.finite(d$x) & is.finite(d$y), , drop = FALSE]
  d$x <- round(d$x, 1); d$y <- round(d$y, 1)
  rownames(d) <- NULL
  d
}

playground_sample <- function(pool, n = 12, seed = 11) {
  n <- max(8L, min(30L, as.integer(n), nrow(pool)))
  old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  set.seed(seed)
  pool[sort(sample.int(nrow(pool), n)), , drop = FALSE]
}

playground_ols <- function(x, y) {
  n <- length(x); xbar <- mean(x); ybar <- mean(y)
  Sxx <- sum((x - xbar)^2); Sxy <- sum((x - xbar) * (y - ybar)); Syy <- sum((y - ybar)^2)
  b1 <- Sxy / Sxx; b0 <- ybar - b1 * xbar
  yhat <- b0 + b1 * x
  SSE <- sum((y - yhat)^2); SSR <- sum((yhat - ybar)^2); SST <- Syy
  df <- n - 2L; s <- sqrt(SSE / df); se_b1 <- s / sqrt(Sxx)
  list(n = n, b0 = b0, b1 = b1, SSR = SSR, SSE = SSE, SST = SST, R2 = SSR / SST,
       s = s, se_b1 = se_b1, t = b1 / se_b1, df = df, tcrit = stats::qt(0.975, df))
}

playground_influence <- function(x, y) {
  f <- playground_ols(x, y); n <- f$n
  Sxx <- sum((x - mean(x))^2)
  h <- 1 / n + (x - mean(x))^2 / Sxx
  e <- y - (f$b0 + f$b1 * x)
  D <- e^2 / (2 * f$s^2) * h / (1 - h)^2
  list(h = h, D = D, cut = 4 / n, influential = D > 4 / n)
}

playground_matrix <- function(x, y) {
  X <- cbind(1, x); colnames(X) <- c("1", "x")
  XtX <- crossprod(X); inv <- solve(XtX); Xty <- crossprod(X, y)
  list(X = X, XtX = XtX, inv = inv, Xty = Xty, b = inv %*% Xty)
}

playground_tcrit <- function(df = 1:60, alpha = 0.05) stats::qt(1 - alpha / 2, df)

playground_config <- function(lab, n = 12, seed = 11) {
  pool <- playground_pool(lab)
  smp <- playground_sample(pool, n, seed)
  list(
    server = list(xlab = "CPU %", ylab = "Response time (ms)", x = PLAYGROUND_X, y = PLAYGROUND_Y),
    five = as.list(playground_five()),
    pool = list(x = pool$x, y = pool$y),
    sample = list(x = smp$x, y = smp$y),
    tcrit = round(playground_tcrit(), 4)
  )
}

playground_cfg_tag <- function(cfg) {
  json <- jsonlite::toJSON(cfg, auto_unbox = TRUE, digits = NA, null = "null")
  htmltools::tags$script(type = "application/json", class = "pg-cfg", htmltools::HTML(as.character(json)))
}

pg_btn <- function(label, act, class = "", ...) {
  htmltools::tags$button(type = "button", class = paste("pg-btn", class), `data-act` = act, label, ...)
}
pg_v <- function(key, init = "", class = "") htmltools::tags$span(class = paste("pg-v", class), `data-v` = key, init)
pg_sym <- function(...) htmltools::tags$span(class = "pg-sym", ...)

pg_stat <- function(sym, word, key) {
  htmltools::tags$div(class = "pg-stat",
    htmltools::tags$div(class = "pg-stat-k", sym),
    pg_v(key),
    htmltools::tags$div(class = "pg-stat-w", word))
}

pg_challenge <- function(id, text, xp, now) {
  htmltools::tags$li(class = "pg-ch", `data-ch` = id,
    htmltools::tags$span(class = "pg-tick", `aria-hidden` = "true",
      htmltools::HTML('<svg viewBox="0 0 24 24"><path d="M5 12.5l4.5 4.5L19 7.5"/></svg>')),
    htmltools::tags$div(class = "pg-ch-body",
      htmltools::tags$p(class = "pg-ch-txt", text),
      htmltools::tags$p(class = "pg-ch-now", now)),
    htmltools::tags$span(class = "pg-xp", htmltools::tags$span(class = "pg-plus", "+"), pg_v(paste0("xp_", id), xp), htmltools::tags$span(" XP")))
}

PG_STAGE_SVG <- '
<svg class="pg-svg" viewBox="0 0 720 500" role="group" aria-label="Scatter plot with the least-squares line. Drag a point to refit.">
  <defs><clipPath id="pgPlotClip"><rect x="62" y="20" width="636" height="430"/></clipPath></defs>
  <g class="pg-g-grid"></g>
  <g clip-path="url(#pgPlotClip)">
    <line class="pg-mean-line"/>
    <g class="pg-g-sq"></g>
    <g class="pg-g-res"></g>
    <line class="pg-fit"/>
  </g>
  <g class="pg-g-pts"></g>
  <g class="pg-tip" style="display:none" pointer-events="none"><rect class="pg-tip-bg" rx="6"/><text class="pg-tip-tx" text-anchor="middle"></text></g>
  <text class="pg-eq" x="80" y="46"></text>
  <text class="pg-xl" text-anchor="middle"></text>
  <text class="pg-yl" text-anchor="middle"></text>
</svg>'

PG_DIAL_SVG <- '
<svg class="pg-dial-svg" viewBox="-14 0 236 116" aria-hidden="true">
  <path class="pg-arc-track" d="M20 100 A80 80 0 0 1 180 100"/>
  <path class="pg-arc" d="M20 100 A80 80 0 0 1 180 100" stroke-dasharray="251.33" stroke-dashoffset="251.33"/>
  <line class="pg-goal" x1="162.8" y1="79.6" x2="189.4" y2="71"/>
  <text class="pg-goal-tx" x="194" y="68">0.9</text>
</svg>'

PG_BAR_SVG <- '
<svg class="pg-bar-svg" viewBox="0 0 300 30" aria-hidden="true" preserveAspectRatio="none">
  <defs><clipPath id="pgBarClip"><rect x="1.5" y="1.5" width="297" height="27" rx="7"/></clipPath></defs>
  <g clip-path="url(#pgBarClip)">
    <rect class="pg-bar-ssr" x="0" y="0" width="0" height="30"/>
    <rect class="pg-bar-sse" x="0" y="0" width="300" height="30"/>
    <line class="pg-bar-div" x1="0" x2="0" y1="0" y2="30"/>
  </g>
  <rect class="pg-bar-out" x="1.5" y="1.5" width="297" height="27" rx="7"/>
</svg>'

playground_ui <- function(id) {
  ns <- shiny::NS(id)
  tg <- htmltools::tags
  sw <- function(cls, label, checked = FALSE) {
    tg$label(class = "pg-switch", tg$input(type = "checkbox", class = cls, checked = if (checked) NA),
             tg$span(class = "pg-sw-tr"), tg$span(label))
  }
  say <- function(key, text) tg$span(class = "pg-say", `data-say` = key, hidden = NA, text)
  mxbox <- function(key, sym, dim = NULL) tg$div(class = "pg-mxbox",
    tg$div(class = "pg-mx-cap", sym, dim), tg$div(class = "pg-mx-body", `data-mx` = key))

  htmltools::tagList(
    page_head("Regression playground", "Drag a point. Watch the line answer."),
    tg$style(htmltools::HTML(playground_css())),
    tg$div(id = ns("root"), class = "pg", `data-pg` = "1",
      shiny::uiOutput(ns("cfg"), container = function(...) tg$div(class = "pg-cfg-host", ...)),
      tg$div(class = "pg-grid",
        tg$section(class = "pg-card pg-stage",
          tg$div(class = "pg-bar",
            tg$div(class = "pg-seg", role = "group",
              tg$button(type = "button", class = "pg-btn", `data-act` = "ds", `data-ds` = "five", `aria-pressed` = "true", "Five points"),
              tg$button(type = "button", class = "pg-btn", `data-act` = "ds", `data-ds` = "server", `aria-pressed` = "false", "Server runs")),
            tg$div(class = "pg-switches", sw("pg-t-sq", "Residual squares", TRUE), sw("pg-t-inf", "Show influence"))),
          tg$figure(class = "pg-fig",
            tg$div(class = "pg-plot", htmltools::HTML(PG_STAGE_SVG)),
            tg$ul(class = "pg-legend",
              tg$li(tg$i(class = "lg-line"), "Fitted line"),
              tg$li(tg$i(class = "lg-mean"), "Mean of y"),
              tg$li(tg$i(class = "lg-res"), "Residual"),
              tg$li(tg$i(class = "lg-sq"), "Squared error")),
            tg$figcaption(class = "pg-cap", tg$span(class = "pg-fignum", "Fig. 1"),
              "Each rose square has the area of one squared error. Least squares makes their total as small as it can.")),
          tg$div(class = "pg-tools",
            pg_btn("Add point", "add"), pg_btn("Add outlier", "outlier", "is-primary"),
            pg_btn("Shuffle", "shuffle"), pg_btn("Reset", "reset"),
            tg$button(type = "button", class = "pg-btn pg-btn-mx", `data-act` = "matrix", `aria-pressed` = "false",
              tg$span(class = "pg-mx-show", "Show me the matrix"), tg$span(class = "pg-mx-hide", hidden = NA, "Hide the matrix"))),
          tg$p(class = "pg-hint",
            tg$span("Drag any point."), tg$span("Click empty space to add one."), tg$span("Double-click a point to remove it.")),
          tg$p(class = "pg-status", `aria-live` = "polite", say("max", "Up to 30 points."), say("min", "Keep at least 3 points."))),

        tg$aside(class = "pg-side",
          tg$section(class = "pg-card pg-dial",
            tg$div(class = "pg-dial-wrap", htmltools::HTML(PG_DIAL_SVG),
              tg$div(class = "pg-dial-read", tg$span(class = "pg-r2-lbl", "R²"), pg_v("r2", "", "pg-r2-num"))),
            tg$p(class = "pg-dial-cap", tg$span(class = "pg-fignum", "Fig. 2"), "Share of the spread in y that the line explains.")),
          tg$section(class = "pg-card pg-ss",
            tg$div(class = "pg-ss-head", tg$span(class = "pg-ss-eq", "SST = SSR + SSE"), tg$span(class = "pg-ss-bal", "Always balanced")),
            tg$div(class = "pg-ss-bar", htmltools::HTML(PG_BAR_SVG)),
            tg$div(class = "pg-ss-rows",
              tg$div(class = "pg-ss-row", tg$i(class = "sw sw-ssr"), tg$span(class = "pg-ss-n", "SSR"), pg_v("ssr"), pg_v("ssrp", "", "pg-pct")),
              tg$div(class = "pg-ss-row", tg$i(class = "sw sw-sse"), tg$span(class = "pg-ss-n", "SSE"), pg_v("sse"), pg_v("ssep", "", "pg-pct")),
              tg$div(class = "pg-ss-row pg-ss-tot", tg$i(class = "sw sw-sst"), tg$span(class = "pg-ss-n", "SST"), pg_v("sst"))),
            tg$p(class = "pg-dial-cap", tg$span(class = "pg-fignum", "Fig. 3"), "Total spread = explained + left over.")),
          tg$section(class = "pg-card pg-coef",
            tg$div(class = "pg-stats",
              pg_stat(htmltools::HTML("b<sub>0</sub>"), "Intercept", "b0"),
              pg_stat(htmltools::HTML("b<sub>1</sub>"), "Slope", "b1"),
              pg_stat("S.E", "Error of the fit", "s"),
              pg_stat("t", "For the slope", "t")),
            tg$div(class = "pg-test",
              tg$div(class = "pg-cmp",
                tg$div(tg$span(class = "pg-cmp-k", "|t|"), pg_v("at")),
                tg$span(class = "pg-vs", "vs"),
                tg$div(tg$span(class = "pg-cmp-k", "t critical"), pg_v("tcrit"))),
              tg$div(class = "pg-verdict",
                tg$strong(class = "pg-v-rej", hidden = NA, "Reject H0"),
                tg$strong(class = "pg-v-keep", hidden = NA, "Keep H0"),
                tg$strong(class = "pg-v-na", hidden = NA, "Need more spread in x"),
                tg$span(class = "pg-v-rej", hidden = NA, "The slope is probably not zero."),
                tg$span(class = "pg-v-keep", hidden = NA, "A zero slope is still possible.")),
              tg$p(class = "pg-df", "n =", pg_v("n"), tg$span(class = "pg-sep", "·"), "df =", pg_v("df"), tg$span(class = "pg-sep", "·"), "5% two-sided"))),
          tg$section(class = "pg-card pg-infl", hidden = NA,
            tg$h3("Leverage and Cook’s distance"),
            tg$p(class = "pg-ipick", tg$span(class = "pg-ipick-a", "The point you moved last."), tg$span(class = "pg-ipick-b", "The most influential point.")),
            tg$div(class = "pg-stats",
              pg_stat("h", "Leverage", "ih"),
              pg_stat("D", "Cook’s D", "id")),
            tg$div(class = "pg-verdict pg-iverdict",
              tg$strong(class = "pg-v-hot", hidden = NA, "Influential"),
              tg$strong(class = "pg-v-cool", hidden = NA, "Not influential"),
              tg$span("Flagged when D is above 4/n.")),
            tg$p(class = "pg-df", "4/n =", pg_v("icut"), tg$span(class = "pg-sep", "·"), "flagged:", pg_v("icnt"))))),

      tg$section(class = "pg-card pg-matrix", hidden = NA,
        tg$h3("The same fit as matrices"),
        tg$div(class = "pg-mxrow",
          mxbox("X", "X", tg$span(class = "pg-dim", "(", pg_v("n"), "× 2)")),
          mxbox("Y", "Y"),
          mxbox("XtX", htmltools::HTML("X′X")),
          mxbox("inv", htmltools::HTML("(X′X)<sup>−1</sup>")),
          mxbox("Xty", htmltools::HTML("X′Y")),
          mxbox("b", htmltools::HTML("b = (X′X)<sup>−1</sup> X′Y"))),
        tg$p(class = "pg-cap", tg$span(class = "pg-fignum", "Fig. 4"),
             "Column one of X is all ones. The last matrix is the same b₀ and b₁ as above.")),

      tg$section(class = "pg-chal",
        tg$h3("Challenges"),
        tg$ul(class = "pg-chs",
          pg_challenge("r2", "Make R² above 0.9", "15", tg$span("Now R² =", pg_v("c_r2"))),
          pg_challenge("b1", "Make b1 negative", "10", tg$span("Now b1 =", pg_v("c_b1"))),
          pg_challenge("t", "Make |t| fall below t_critical (keep H0)", "20",
                       tg$span("Now |t| =", pg_v("c_t"), tg$span(class = "pg-sep", "·"), "t critical =", pg_v("c_tc")))))
    ),
    tg$script(src = "playground.js", defer = NA)
  )
}

playground_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    cfg <- playground_config(lab)
    output$cfg <- shiny::renderUI(playground_cfg_tag(cfg))
    shiny::outputOptions(output, "cfg", suspendWhenHidden = FALSE)
    invisible(list(config = cfg))
  })
}

playground_css <- function() {
  r"---(
.pg {
  --pg-ink: var(--ink, #2B1A14); --pg-ink2: var(--ink2, #5C463B);
  --pg-cream: var(--cream, #F7EBD6); --pg-plate: var(--plate, #FFF7E6); --pg-plate2: var(--plate2, #FFFBF2);
  --pg-enamel: var(--enamel, #2A5BB0); --pg-rosy: var(--rosy, #F4A3BE); --pg-steam: var(--steam, #9CC6EC);
  --pg-rule: var(--rule, #E3D3B3); --pg-grid: var(--grid, #EADDC2);
  --pg-ease: cubic-bezier(.23, 1, .32, 1); --pg-dir: 1;
  color: var(--pg-ink); font-family: var(--font-text, "Figtree", system-ui, sans-serif);
  display: flex; flex-direction: column; gap: var(--sp-5, 24px);
}
html[dir=rtl] .pg { --pg-dir: -1; }
.pg [hidden] { display: none !important; }
.pg *, .pg *::before, .pg *::after { box-sizing: border-box; }
.pg h2, .pg h3, .pg p, .pg ul { margin: 0; padding: 0; }
.pg ul { list-style: none; }

.pg-card { background: var(--pg-plate); border: 1.5px solid var(--pg-rule); border-radius: var(--radius-lg, 18px);
  box-shadow: var(--lip, 0 2px 0 rgba(43, 26, 20, .14)); padding: var(--sp-4, 16px) var(--sp-4, 16px) var(--sp-5, 24px); }
.pg-card h3 { font-size: 1rem; font-weight: 800; margin-block-end: 0.6rem; }

.pg-grid { display: grid; grid-template-columns: minmax(0, 1fr) 21.5rem; gap: var(--sp-5, 24px); align-items: start; }
.pg-side { display: grid; gap: var(--sp-5, 24px); }
@media (max-width: 1020px) { .pg-grid { grid-template-columns: minmax(0, 1fr); } }

/* the stage */
.pg-bar { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 0.7rem 1.2rem; margin-block-end: 0.85rem; }
.pg-switches { display: flex; flex-wrap: wrap; gap: 0.6rem 1.3rem; }
.pg-seg { display: inline-flex; }
.pg-seg .pg-btn { border-radius: 0; }
.pg-seg .pg-btn:first-child { border-start-start-radius: 999px; border-end-start-radius: 999px; }
.pg-seg .pg-btn:last-child { border-start-end-radius: 999px; border-end-end-radius: 999px; margin-inline-start: -2px; }
.pg-seg .pg-btn[aria-pressed=true] { background: var(--pg-ink); color: var(--pg-plate); }
.pg-seg .pg-btn:disabled { opacity: 0.45; cursor: not-allowed; transform: none; }

.pg-fig { margin: 0; }
.pg-plot { border: 2px solid var(--pg-ink); border-radius: 10px; background: var(--pg-plate2); overflow: hidden; }
.pg-svg { display: block; inline-size: 100%; block-size: auto; direction: ltr; touch-action: none;
  user-select: none; -webkit-user-select: none; -webkit-tap-highlight-color: transparent; }
.pg-gl { stroke: var(--pg-grid); stroke-width: 1; }
.pg-ax { stroke: var(--pg-ink); stroke-width: 2; stroke-linecap: square; }
.pg-tk { fill: var(--pg-ink2); font-size: 12.5px; font-weight: 600; font-variant-numeric: tabular-nums; }
.pg-xl, .pg-yl { fill: var(--pg-ink); font-size: 13.5px; font-weight: 700; }
.pg-mean-line { stroke: var(--pg-steam); stroke-width: 3; stroke-dasharray: 8 6; }
.pg-fit { stroke: var(--pg-enamel); stroke-width: 4.5; stroke-linecap: round; }
.pg-sq { fill: var(--pg-rosy); fill-opacity: 0.62; stroke: var(--pg-ink); stroke-opacity: 0.5; stroke-width: 1; }
.pg-rs { stroke: var(--pg-ink); stroke-width: 1.75; }
.pg-pt { cursor: grab; outline: none; }
.pg-pt.is-drag { cursor: grabbing; }
.pg-hit { fill: transparent; }
.pg-in { transition: transform 170ms var(--pg-ease); }
.pg-pt:hover .pg-in, .pg-pt.is-drag .pg-in { transform: scale(1.2); }
.pg-pt.is-new .pg-in { animation: pg-pop 460ms var(--pg-ease) both; }
@keyframes pg-pop { from { transform: scale(0); opacity: 0; } to { transform: scale(1); opacity: 1; } }
.pg-sh { fill: var(--pg-ink); }
.pg-dot { fill: var(--pg-enamel); stroke: var(--pg-plate); stroke-width: 2.5; }
.pg-pt:focus-visible .pg-dot { stroke: var(--pg-ink); }
.pg-ring { fill: none; stroke: var(--pg-ink); stroke-width: 2; stroke-dasharray: 4 3; opacity: 0; transition: opacity 160ms linear; }
.pg-pt.is-hot .pg-ring { opacity: 1; }
.pg-eq { fill: var(--pg-ink); font-size: 17px; font-weight: 800; font-variant-numeric: tabular-nums; paint-order: stroke; stroke: var(--pg-plate2); stroke-width: 5px; stroke-linejoin: round; }
.pg-tip-bg { fill: var(--pg-ink); }
.pg-tip-tx { fill: var(--pg-plate); font-size: 12.5px; font-weight: 700; font-variant-numeric: tabular-nums; }

.pg-legend { display: flex; flex-wrap: wrap; gap: 0.3rem 1.2rem; margin-block: 0.7rem 0.2rem; font-size: 0.8125rem; font-weight: 600; color: var(--pg-ink2); }
.pg-legend li { display: inline-flex; align-items: center; gap: 0.45rem; }
.pg-legend i { display: inline-block; inline-size: 1.6rem; block-size: 0; border-block-start: 4px solid var(--pg-enamel); border-radius: 2px; }
.pg-legend .lg-mean { border-block-start: 3px dashed var(--pg-steam); }
.pg-legend .lg-res { inline-size: 0; block-size: 0.95rem; border-block-start: 0; border-inline-start: 2px solid var(--pg-ink); margin-inline: 0.7rem; }
.pg-legend .lg-sq { inline-size: 0.95rem; block-size: 0.95rem; border: 1px solid color-mix(in srgb, var(--pg-ink) 50%, transparent); background: var(--pg-rosy); border-radius: 1px; }
.pg-cap, .pg-dial-cap { font-size: 0.8125rem; color: var(--pg-ink2); line-height: 1.4; }
.pg-cap { margin-block-start: 0.5rem; }
.pg-fignum { display: inline-block; font-weight: 800; color: var(--pg-ink); margin-inline-end: 0.55em; padding-inline-end: 0.55em;
  border-inline-end: 1.5px solid var(--pg-ink2); line-height: 1.1; }

/* buttons: a lip you can press */
.pg-tools { display: flex; flex-wrap: wrap; gap: 0.6rem; margin-block-start: 1rem; }
.pg-btn { font: inherit; font-weight: 700; font-size: 0.875rem; line-height: 1.2; color: var(--pg-ink); background: var(--pg-plate);
  border: 2px solid var(--pg-ink); border-radius: 999px; padding: 0.5rem 1.1rem; min-block-size: 2.5rem; cursor: pointer;
  box-shadow: 0 3px 0 var(--pg-ink); transition: transform 110ms var(--pg-ease); touch-action: manipulation; }
.pg-btn:hover { transform: translateY(-1px); box-shadow: 0 4px 0 var(--pg-ink); }
.pg-btn:active { transform: translateY(3px); box-shadow: 0 0 0 var(--pg-ink); }
.pg-btn:focus-visible, .pg-switch input:focus-visible + .pg-sw-tr { outline: 3px solid var(--pg-steam); outline-offset: 2px; }
.pg-btn.is-primary { background: var(--pg-enamel); color: var(--pg-plate); }
.pg-btn[aria-pressed=true]:not(.pg-seg .pg-btn) { background: var(--pg-steam); }
.pg-seg .pg-btn:hover { transform: none; box-shadow: 0 3px 0 var(--pg-ink); }
.pg-seg .pg-btn:active { transform: translateY(2px); box-shadow: 0 1px 0 var(--pg-ink); }

.pg-switch { display: inline-flex; align-items: center; gap: 0.55rem; font-weight: 700; font-size: 0.875rem; cursor: pointer; user-select: none; }
.pg-switch input { position: absolute; opacity: 0; inline-size: 1px; block-size: 1px; margin: 0; }
.pg-sw-tr { position: relative; flex: none; inline-size: 2.5rem; block-size: 1.45rem; border: 2px solid var(--pg-ink); border-radius: 99px;
  background: var(--pg-plate); box-shadow: 0 2px 0 var(--pg-ink); }
.pg-sw-tr::after { content: ""; position: absolute; inset-block-start: 50%; inset-inline-start: 3px; inline-size: 0.8rem; block-size: 0.8rem;
  margin-block-start: -0.4rem; border-radius: 50%; background: var(--pg-ink); transition: transform 220ms var(--pg-ease); }
.pg-switch input:checked + .pg-sw-tr { background: var(--pg-enamel); }
.pg-switch input:checked + .pg-sw-tr::after { transform: translateX(calc(1.03rem * var(--pg-dir))); background: var(--pg-plate); }

.pg-hint { display: flex; flex-wrap: wrap; gap: 0.15rem 1rem; margin-block-start: 0.9rem; font-size: 0.8125rem; color: var(--pg-ink2); }
.pg-hint span:first-child { font-weight: 800; color: var(--pg-ink); }
.pg-status { min-block-size: 1.2rem; margin-block-start: 0.3rem; font-size: 0.8125rem; font-weight: 700; color: var(--pg-ink); }

/* the dial */
.pg-dial { padding-block-end: 0.8rem; }
.pg-dial-wrap { position: relative; max-inline-size: 14rem; margin-inline: auto; }
.pg-dial-svg { display: block; inline-size: 100%; block-size: auto; direction: ltr; }
.pg-arc-track { fill: none; stroke: var(--pg-rule); stroke-width: 16; }
.pg-arc { fill: none; stroke: var(--pg-enamel); stroke-width: 16; }
.pg-goal { stroke: var(--pg-ink); stroke-width: 3; }
.pg-goal-tx { fill: var(--pg-ink); font-size: 11px; font-weight: 800; }
.pg-dial-read { position: absolute; inset-inline: 0; inset-block-end: 3%; display: grid; justify-items: center; line-height: 1; }
.pg-r2-lbl { font-size: 0.8125rem; font-weight: 800; color: var(--pg-ink2); letter-spacing: 0.04em; margin-block-end: 0.1rem; }
.pg-v.pg-r2-num { font-family: var(--font-display, "Bagel Fat One", "Figtree", sans-serif); font-size: 3.6rem; font-weight: 400; line-height: 0.95; color: var(--pg-ink); }
.pg-dial-cap { margin-block-start: 0.5rem; }

/* SST = SSR + SSE */
.pg-ss-head { display: flex; justify-content: space-between; align-items: baseline; gap: 0.5rem; margin-block-end: 0.55rem; }
.pg-ss-eq { font-weight: 800; font-size: 0.95rem; }
.pg-ss-bal { font-size: 0.75rem; font-weight: 700; color: var(--pg-ink2); }
.pg-ss-bar { margin-block-end: 0.6rem; }
.pg-bar-svg { display: block; inline-size: 100%; block-size: 1.9rem; direction: ltr; }
.pg-bar-ssr { fill: var(--pg-enamel); }
.pg-bar-sse { fill: var(--pg-steam); }
.pg-bar-div { stroke: var(--pg-ink); stroke-width: 2.5; }
.pg-bar-out { fill: none; stroke: var(--pg-ink); stroke-width: 3; }
.pg-ss-rows { display: grid; gap: 0.2rem; }
.pg-ss-row { display: grid; grid-template-columns: 0.85rem 2.6rem 1fr auto; align-items: baseline; gap: 0.5rem; font-size: 0.875rem; }
.pg-ss-row .pg-v { justify-self: end; }
.pg-ss-n { font-weight: 800; }
.pg-ss-tot { border-block-start: 1.5px solid var(--pg-ink); padding-block-start: 0.25rem; margin-block-start: 0.1rem; }
.pg-ss-row .sw { display: block; inline-size: 0.85rem; block-size: 0.85rem; border: 2px solid var(--pg-ink); border-radius: 3px; align-self: center; }
.sw-ssr { background: var(--pg-enamel); } .sw-sse { background: var(--pg-steam); } .sw-sst { background: var(--pg-plate); }
.pg-pct { color: var(--pg-ink2); font-size: 0.75rem; min-inline-size: 2.4rem; text-align: end; }
.pg-ss .pg-dial-cap { margin-block-start: 0.7rem; }

/* numbers */
.pg-v { font-variant-numeric: tabular-nums; direction: ltr; unicode-bidi: isolate; display: inline-block; font-weight: 800; }
.pg-v sup { font-size: 0.65em; line-height: 0; }
.pg-stats { display: grid; grid-template-columns: 1fr 1fr; gap: 0.6rem; }
.pg-stat { display: grid; align-content: start; gap: 0.05rem; border: 2px solid var(--pg-ink); border-radius: 10px; background: var(--pg-plate2); padding: 0.45rem 0.65rem 0.5rem; }
.pg-stat-k { font-weight: 800; font-size: 0.875rem; color: var(--pg-ink2); line-height: 1.1; }
.pg-stat .pg-v { font-size: 1.4rem; line-height: 1.15; }
.pg-stat-w { font-size: 0.75rem; color: var(--pg-ink2); font-weight: 600; }
.pg-test { margin-block-start: 0.8rem; display: grid; gap: 0.65rem; }
.pg-cmp { display: flex; align-items: center; justify-content: space-between; gap: 0.5rem; }
.pg-cmp > div { display: grid; }
.pg-cmp-k { font-size: 0.75rem; font-weight: 700; color: var(--pg-ink2); }
.pg-cmp .pg-v { font-size: 1.5rem; }
.pg-vs { font-size: 0.8125rem; font-weight: 800; color: var(--pg-ink2); }
.pg-verdict { display: grid; gap: 0.1rem; border: 2px solid var(--pg-ink); border-radius: 12px; padding: 0.55rem 0.8rem; background: var(--pg-plate2); box-shadow: 0 3px 0 var(--pg-ink); }
.pg-verdict strong { font-size: 1.15rem; font-weight: 800; letter-spacing: -0.01em; }
.pg-verdict span { font-size: 0.8125rem; font-weight: 600; }
.pg-verdict.is-rej { background: var(--pg-enamel); color: var(--pg-plate); }
.pg-df { font-size: 0.8125rem; color: var(--pg-ink2); font-weight: 600; display: flex; flex-wrap: wrap; gap: 0.3rem; align-items: baseline; }
.pg-df .pg-v { color: var(--pg-ink); }
.pg-sep { color: var(--pg-ink2); }
.pg-ipick { font-size: 0.8125rem; color: var(--pg-ink2); font-weight: 600; margin-block-end: 0.6rem; }
.pg-iverdict { margin-block-start: 0.65rem; }
.pg-infl .pg-df { margin-block-start: 0.6rem; }

/* the matrix panel */
.pg-matrix { margin-block-start: 0; }
.pg-mxrow { display: flex; flex-wrap: wrap; gap: 1.2rem 2rem; align-items: flex-start; direction: ltr; }
.pg-mxbox { display: grid; gap: 0.4rem; }
.pg-mx-cap { font-weight: 800; font-size: 0.9rem; }
.pg-mx-cap .pg-dim { margin-inline-start: 0.5rem; }
.pg-dim { font-weight: 600; font-size: 0.75rem; color: var(--pg-ink2); display: inline-flex; gap: 0.25rem; align-items: baseline; }
.pg-dim .pg-v { font-weight: 700; }
.pg-mx { position: relative; display: inline-block; padding: 0.3rem 0.75rem; }
.pg-mx::before, .pg-mx::after { content: ""; position: absolute; inset-block: 0; inline-size: 0.45rem; border: 2px solid var(--pg-ink); }
.pg-mx::before { left: 0; border-right: 0; } .pg-mx::after { right: 0; border-left: 0; }
.pg-mx-in { display: grid; gap: 0.1rem 1rem; font-variant-numeric: tabular-nums; font-size: 0.9rem; font-weight: 600; }
.pg-mx-in .n { text-align: end; white-space: nowrap; }
.pg-mx-in sup { font-size: 0.65em; line-height: 0; }
.pg-dots { text-align: center !important; color: var(--pg-ink2); }
.pg-mxbox:last-child .pg-mx-in { font-weight: 800; color: var(--pg-enamel); }

/* challenges */
.pg-chal { margin-block-start: 0; }
.pg-chal h3 { font-size: 1rem; font-weight: 800; margin-block-end: 0.7rem; }
.pg-chs { display: grid; grid-template-columns: minmax(0, 1fr); gap: 0; background: var(--pg-plate); border: 1.5px solid var(--pg-rule);
  border-radius: var(--radius-lg, 18px); box-shadow: var(--lip, 0 2px 0 rgba(43, 26, 20, .14)); overflow: hidden; }
.pg-ch + .pg-ch { border-block-start: 1px solid var(--pg-rule); }
.pg-ch { display: grid; grid-template-columns: auto 1fr auto; gap: 0.8rem; align-items: center; background: transparent;
  padding: 0.8rem 1.1rem; }
.pg-ch.is-done { background: var(--pg-plate2); }
.pg-tick { display: grid; place-items: center; inline-size: 2.1rem; block-size: 2.1rem; border: 2px solid var(--pg-ink); border-radius: 8px; background: var(--pg-cream);
  box-shadow: 0 2px 0 var(--pg-ink); }
.pg-tick svg { inline-size: 1.4rem; block-size: 1.4rem; fill: none; stroke: var(--pg-plate); stroke-width: 3.2; stroke-linecap: round; stroke-linejoin: round;
  opacity: 0; transform: scale(0.3); transition: transform 320ms var(--pg-ease), opacity 160ms linear; }
.pg-ch.is-done .pg-tick { background: var(--pg-enamel); }
.pg-ch.is-done .pg-tick svg { opacity: 1; transform: none; }
.pg-ch-txt { font-weight: 800; font-size: 0.95rem; line-height: 1.25; }
.pg-ch-now { margin-block-start: 0.2rem; font-size: 0.8125rem; color: var(--pg-ink2); font-weight: 600; display: flex; flex-wrap: wrap; gap: 0.3rem; align-items: baseline; }
.pg-ch-now .pg-v { color: var(--pg-ink); }
.pg-ch.is-met .pg-ch-now .pg-v { color: var(--pg-enamel); }
.pg-xp { display: inline-flex; align-items: baseline; gap: 0.1rem; font-size: 0.8125rem; font-weight: 800; border: 2px solid var(--pg-ink); border-radius: 99px; padding: 0.12rem 0.55rem; background: var(--pg-plate2); white-space: nowrap; }
.pg-xp .pg-v { font-size: inherit; }
.pg-ch.is-done .pg-xp { background: var(--pg-ink); color: var(--pg-plate); }

@media (max-width: 640px) {
  .pg-tk { font-size: 22px; } .pg-xl, .pg-yl { font-size: 24px; } .pg-eq { font-size: 26px; stroke-width: 7px; }
  .pg-tip-tx { font-size: 22px; }
  .pg-card { padding: 0.8rem; }
}
@media (prefers-reduced-motion: reduce) {
  .pg *, .pg *::before, .pg *::after { transition: none !important; animation: none !important; }
}
)---"
}
