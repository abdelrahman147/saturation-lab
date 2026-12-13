RESEARCH_TEAM_NAMES <- c("Member 1", "Member 2", "Member 3", "Member 4", "Member 5")

RESEARCH_TABS <- c(
  basics = "Regression basics", classical = "Classical toolkit", diagnostics = "Diagnostics",
  modellab = "Model lab", selection = "Selection and shrinkage", logistic = "Logistic regression",
  console = "Attack console", live = "Live attack", data = "Data and method", course = "Course map"
)

.rs_num <- function(x, cls = NULL) htmltools::tags$span(class = paste(c("num", cls), collapse = " "), x)
.rs_p <- function(p) if (is.na(p)) "n/a" else if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)

.rs_cite <- function(papers, ...) {
  keys <- c(...)
  txt <- vapply(keys, function(k) {
    r <- papers[startsWith(papers$short, k), , drop = FALSE]
    if (!nrow(r)) return(k)
    paste0(r$short[1], ", ", r$year[1])
  }, character(1))
  htmltools::tags$span(class = "rs-cite", paste0("(", paste(txt, collapse = "; "), ")"))
}

.rs_card <- function(no, title, ..., id = NULL, sub = NULL) {
  bslib::card(
    id = id, class = "rs-card", full_screen = FALSE, style = sprintf("--i:%d", as.integer(no)),
    bslib::card_header(htmltools::span(class = "rs-no", `aria-hidden` = "true", no), title,
                       if (!is.null(sub)) htmltools::span(class = "ch-sub", sub)),
    bslib::card_body(...)
  )
}

.rs_chip <- function(reject) {
  col <- if (reject) VIZ$good else VIZ$warn
  htmltools::tags$span(class = "status-chip rs-chip", style = sprintf("--chip:%s", col),
                       htmltools::tags$span(`aria-hidden` = "true", class = "rs-chip-glyph", if (reject) "\u2713" else "="),
                       if (reject) "Reject H0" else "Keep H0")
}

.rs_knee_svg <- function(st, kn) {
  W <- 640; H <- 300; l <- 56; r <- 14; t <- 14; b <- 44
  xr <- c(floor(min(st$CPU_Usage) / 10) * 10, 100)
  yr <- c(0, ceiling(max(st$Response_Time) / 50) * 50)
  sx <- function(x) l + (x - xr[1]) / diff(xr) * (W - l - r)
  sy <- function(y) H - b - (y - yr[1]) / diff(yr) * (H - t - b)
  col <- ifelse(st$Attack_Type == "query_flood", ROLE$query_flood, ROLE$get_flood)
  pts <- paste0(sprintf("<circle cx='%.1f' cy='%.1f' r='2.6' fill='%s'/>", sx(st$CPU_Usage), sy(st$Response_Time), col), collapse = "")
  xt <- seq(xr[1], 100, by = 10); yt <- pretty(yr, 5); yt <- yt[yt >= yr[1] & yt <= yr[2]]
  grid <- paste0(sprintf("<line x1='%d' x2='%d' y1='%.1f' y2='%.1f' class='g'/><text x='%d' y='%.1f' class='t' text-anchor='end'>%s</text>",
                         l, W - r, sy(yt), sy(yt), l - 8, sy(yt) + 4, yt), collapse = "")
  xax <- paste0(sprintf("<text x='%.1f' y='%d' class='t' text-anchor='middle'>%d</text>", sx(xt), H - b + 18, xt), collapse = "")
  b0 <- kn$coef[[1]]; b1 <- kn$coef[["x"]]; b2 <- kn$coef[["h"]]; k <- kn$knee
  yk <- b0 + b1 * k
  y_end <- b0 + b1 * 100 + b2 * (100 - k)
  y_start <- b0 + b1 * xr[1]
  fit <- sprintf("<polyline points='%.1f,%.1f %.1f,%.1f %.1f,%.1f' class='fit'/>",
                 sx(xr[1]), sy(max(y_start, yr[1])), sx(k), sy(yk), sx(100), sy(min(y_end, yr[2])))
  band <- sprintf("<rect x='%.1f' y='%d' width='%.1f' height='%d' class='band'/>", sx(kn$ci[1]), t,
                  max(sx(kn$ci[2]) - sx(kn$ci[1]), 1.5), H - t - b)
  kl <- sprintf("<line x1='%.1f' x2='%.1f' y1='%d' y2='%d' class='kn'/><text x='%.1f' y='%d' class='kt'>knee %.1f%% CPU</text>",
                sx(k), sx(k), t, H - b, sx(k) - 8, t + 14, k)
  lg <- sprintf("<g transform='translate(%d,%d)'><circle cx='0' cy='0' r='4' fill='%s'/><text x='9' y='4' class='t'>GET flood</text><circle cx='84' cy='0' r='4' fill='%s'/><text x='93' y='4' class='t'>Expensive-query flood</text></g>",
                l + 12, t + 14, ROLE$get_flood, ROLE$query_flood)
  svg <- sprintf(paste0(
    "<svg class='rs-svg' viewBox='0 0 %d %d' role='img' aria-label='Scatter of response time against CPU usage with a broken-stick fit bending at %.1f percent CPU'>",
    "<style>.g{stroke:%s;stroke-width:1}.t{font:12px Figtree,system-ui,sans-serif;fill:%s}.ax{font:600 12px Figtree,system-ui,sans-serif;fill:%s}",
    ".fit{fill:none;stroke:%s;stroke-width:2.6;stroke-linejoin:round}.kn{stroke:%s;stroke-width:1.6;stroke-dasharray:5 4}",
    ".kt{font:700 12px Figtree,system-ui,sans-serif;fill:%s;text-anchor:end}.band{fill:%s;fill-opacity:.16}circle{fill-opacity:.55}</style>",
    "%s%s%s%s%s%s%s",
    "<text x='%.1f' y='%d' class='ax' text-anchor='middle'>CPU usage (%%)</text>",
    "<text transform='translate(14,%.1f) rotate(-90)' class='ax' text-anchor='middle'>Response time (ms)</text></svg>"),
    W, H, k, VIZ$grid, VIZ$ink2, VIZ$ink, VIZ$ink, VIZ$enamel, VIZ$enamel, VIZ$enamel,
    grid, xax, band, pts, fit, kl, lg,
    (l + W - r) / 2, H - 6, (t + H - b) / 2)
  htmltools::HTML(svg)
}

research_css <- "
.rs { display: flex; flex-direction: column; gap: var(--gap); }
.rs-head { padding: 0; }
.rs-head h1 { font-family: var(--font-display); font-weight: 400; font-size: clamp(2.2rem, 1.4rem + 3vw, 3.6rem); line-height: 1; margin: 0; color: var(--enamel); }
.rs-papertitle { font-family: var(--font-text); font-weight: 800; font-size: clamp(1.1rem, 0.95rem + 0.6vw, 1.4rem); line-height: 1.3; max-width: 52ch; margin: 0.6rem 0 0.25rem; }
.rs-byline { color: var(--ink2); font-size: 0.9rem; margin: 0; }
.rs-toc { display: flex; flex-wrap: wrap; gap: 0.35rem 0.5rem; margin: 0.9rem 0 0; padding: 0; list-style: none; }
@media (max-width: 600px) { .rs-toc { flex-wrap: nowrap; overflow-x: auto; padding-bottom: 0.25rem; } .rs-toc li { flex: none; } }
.rs-toc button { font: inherit; font-size: 0.8125rem; font-weight: 700; color: var(--ink); background: var(--plate); border: 1.5px solid var(--rule-strong);
  border-radius: 999px; padding: 0.15rem 0.7rem; cursor: pointer; transition: transform 0.15s var(--ease), background-color 0.15s; }
.rs-toc button:hover { background: var(--plate2); transform: translateY(-1px); }
.rs-toc button:focus-visible { outline: 3px solid var(--enamel); outline-offset: 2px; }
.rs-toc b { color: var(--enamel); margin-inline-end: 0.3em; font-weight: 800; }
.rs-card { scroll-margin-top: 4.5rem; animation: rs-in 0.45s var(--ease) both; animation-delay: calc(var(--i, 0) * 35ms); }
@keyframes rs-in { from { opacity: 0; transform: translateY(8px); } to { opacity: 1; transform: none; } }
.rs-no { display: inline-grid; place-items: center; width: 1.6rem; height: 1.6rem; border-radius: 50%; background: var(--enamel); color: var(--cream);
  font-size: 0.8125rem; font-weight: 800; margin-inline-end: 0.15rem; flex: none; }
.rs-card .card-body { font-size: 0.95rem; line-height: 1.6; }
.rs-card .card-body p { max-width: 72ch; margin: 0 0 0.7rem; }
.rs-card .card-body p:last-child { margin-bottom: 0; }
.rs .num { font-family: var(--font-num); font-size: 0.92em; font-weight: 600; color: var(--ink); white-space: nowrap; }
.rs-abstract { font-size: 1.02rem; }
.rs-keywords { color: var(--ink2); font-size: 0.875rem; }
.rs-keywords b { color: var(--ink); }
.rs-cite { color: var(--ink2); font-size: 0.9em; white-space: normal; }
.rs-sub { font-size: 0.8125rem; font-weight: 800; color: var(--ink2); margin: 1.1rem 0 0.45rem; }
.rs-sub:first-child { margin-top: 0; }

/* hypotheses */
.rs-hyps { display: grid; grid-template-columns: repeat(auto-fit, minmax(270px, 1fr)); gap: var(--sp-5); margin-top: 0.4rem; }
.rs-hyp { border-inline-start: 1px solid var(--rule); padding: 0.1rem 0 0.2rem 1rem; display: flex; flex-direction: column; gap: 0.5rem; }
.rs-hyp:first-child { border-inline-start: 0; padding-inline-start: 0; }
@media (max-width: 820px) { .rs-hyp { border-inline-start: 0; padding-inline-start: 0; border-top: 1px solid var(--rule); padding-top: 0.8rem; } .rs-hyp:first-child { border-top: 0; padding-top: 0; } }
.rs-hyp-id { font-family: var(--font-num); font-weight: 600; font-size: 0.8125rem; color: var(--enamel); }
.rs-hyp-claim { font-weight: 800; font-size: 1rem; line-height: 1.35; margin: 0; }
.rs-hyp-h0 { color: var(--ink2); font-size: 0.8125rem; margin: 0; }
.rs-hyp-test { margin: 0; font-size: 0.8125rem; color: var(--ink2); }
.rs-stat { display: flex; align-items: baseline; flex-wrap: wrap; gap: 0.15rem 0.5rem; padding: 0.5rem 0; border-top: 1px solid var(--rule); border-bottom: 1px solid var(--rule); }
.rs-stat .num { font-size: 1.05rem; }
.rs-stat .vs { color: var(--ink2); font-size: 0.8125rem; }
.rs-hyp-foot { display: flex; align-items: center; justify-content: space-between; gap: 0.5rem; flex-wrap: wrap; margin-top: auto; }
.rs-chip { font-size: 0.8125rem; }
.rs-chip-glyph { display: inline-grid; place-items: center; width: 1.2rem; height: 1.2rem; border-radius: 50%; background: var(--chip); color: var(--ink); font-size: 0.75rem; }

/* method flow */
.rs-flow { list-style: none; margin: 0.2rem 0 0.4rem; padding: 0; display: flex; flex-wrap: wrap; gap: 0.5rem 0.2rem; align-items: stretch; }
.rs-flow li { position: relative; display: flex; align-items: center; animation: rs-in 0.4s var(--ease) both; animation-delay: calc(var(--i) * 45ms + 250ms); }
.rs-flow li + li::before { content: \"\\2192\"; color: var(--ink2); font-weight: 800; padding: 0 0.3rem; }
.rs-step { border: 1.5px solid var(--ink); border-radius: var(--radius); background: var(--plate); padding: 0.3rem 0.7rem; line-height: 1.25; box-shadow: var(--lip); }
.rs-step b { display: block; font-size: 0.875rem; }
.rs-step span { display: block; color: var(--ink2); font-size: 0.75rem; }
.rs-flow.is-data .rs-step { background: color-mix(in srgb, var(--steam) 30%, var(--plate)); }
.rs-flow.is-models .rs-step { background: color-mix(in srgb, var(--rosy) 24%, var(--plate)); }
.rs-flow.is-valid .rs-step { background: color-mix(in srgb, var(--ok) 16%, var(--plate)); }
.rs-flowlab { font-size: 0.75rem; font-weight: 800; color: var(--ink2); margin: 0.7rem 0 0.1rem; }
.rs-svg { width: 100%; height: auto; display: block; margin-top: var(--sp-4); }

/* results table */
.rs-table { width: 100%; border-collapse: collapse; font-size: 0.9rem; }
.rs-table caption { caption-side: top; text-align: start; color: var(--ink3); font-size: 0.875rem; padding: 0 0 0.45rem; }
.rs-table caption b { color: var(--ink); }
.rs-table th { color: var(--ink2); font-size: 0.75rem; font-weight: 700; text-align: start; padding: 0.3rem 0.6rem; border-bottom: 2px solid var(--ink); white-space: nowrap; }
.rs-table td { padding: 0.5rem 0.6rem; border-bottom: 1px solid var(--rule); vertical-align: top; }
.rs-table tr:last-child td { border-bottom: 2px solid var(--ink); }
.rs-table .q { font-weight: 700; }
.rs-table .read { color: var(--ink2); font-size: 0.8125rem; display: block; line-height: 1.35; }
.rs-open { white-space: nowrap; font-weight: 700; }
.rs-open .arrow { display: inline-block; transition: transform 0.15s var(--ease); }
.rs-open:hover .arrow { transform: translateX(3px); }
.rs-scroll { overflow-x: auto; }

/* related work */
.rs-filters { display: grid; grid-template-columns: minmax(200px, 1.3fr) minmax(170px, 1fr) minmax(150px, 0.8fr) auto; gap: 0.6rem 0.8rem; align-items: end; }
.rs-filters .form-group, .rs-filters .shiny-input-container { margin: 0; width: 100%; }
.rs-filters label { font-size: 0.8125rem; font-weight: 700; color: var(--ink); }
.rs-count { color: var(--ink2); font-size: 0.8125rem; margin: 0.2rem 0 0.4rem; }
.rs-papers { list-style: none; margin: 0; padding: 0; }
.rs-paper { display: grid; grid-template-columns: 3.6rem 1fr; gap: 0.1rem 0.8rem; padding: 0.7rem 0; border-top: 1px solid var(--rule); }
.rs-paper:first-child { border-top: 0; }
.rs-year { font-family: var(--font-num); font-weight: 600; font-size: 0.95rem; color: var(--enamel); padding-top: 0.1rem; }
.rs-ptitle { font-weight: 800; line-height: 1.35; margin: 0; }
.rs-pmeta { color: var(--ink2); font-size: 0.8125rem; margin: 0.1rem 0; }
.rs-prel { margin: 0.15rem 0 0.25rem; font-size: 0.9rem; }
.rs-plink { font-family: var(--font-num); font-size: 0.78rem; word-break: break-all; }
.rs-tag { display: inline-block; font-size: 0.75rem; font-weight: 800; color: var(--ink); background: color-mix(in srgb, var(--steam) 34%, var(--plate)); border-radius: 999px; padding: 0.02rem 0.55rem; margin-inline-start: 0.4rem; vertical-align: 0.1em; }
.rs-find { border: 1.5px dashed var(--rule-strong); border-radius: var(--radius); background: var(--plate2); padding: 0.8rem 1rem; margin-top: 1rem; }
.rs-find h3 { font-size: 0.95rem; margin: 0 0 0.1rem; }
.rs-find .rs-hint { color: var(--ink2); font-size: 0.8125rem; margin: 0 0 0.5rem; }
.rs-findrow { display: flex; gap: 0.6rem; align-items: flex-end; flex-wrap: wrap; }
.rs-findrow .form-group, .rs-findrow .shiny-input-container { flex: 1 1 260px; margin: 0; }
.rs-note { margin: 0.6rem 0 0.2rem; padding: 0.45rem 0.8rem; border-radius: var(--radius); background: color-mix(in srgb, var(--risk) 16%, var(--plate)); font-size: 0.875rem; max-width: none !important; }
.rs-note.is-ok { background: color-mix(in srgb, var(--ok) 14%, var(--plate)); }

/* bullets, references, team */
.rs-list { margin: 0 0 0.2rem; padding-inline-start: 1.2rem; max-width: 72ch; }
.rs-list li { margin-bottom: 0.45rem; padding-inline-start: 0.2rem; }
.rs-list li::marker { color: var(--enamel); font-weight: 800; }
.rs-lead { font-weight: 800; }
.rs-refs { list-style: none; margin: 0; padding: 0; columns: 2; column-gap: var(--sp-6); font-size: 0.8125rem; line-height: 1.55; }
.rs-refs li { padding-inline-start: 2rem; text-indent: -2rem; margin-bottom: 0.5rem; break-inside: avoid; overflow-wrap: anywhere; }
@media (max-width: 768px) { .rs-refs { columns: 1; } }
.rs-refhead { display: flex; align-items: center; justify-content: space-between; gap: 1rem; flex-wrap: wrap; margin-bottom: 0.6rem; }
.rs-copy { font-weight: 800; }
.rs-copy.is-done { background: var(--rosy-dark); }
.rs-team { display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: var(--sp-5); }
.rs-member { border-top: 1px solid var(--rule); padding-top: 0.75rem; }
.rs-member .rid { font-family: var(--font-num); font-size: 0.75rem; font-weight: 600; color: var(--enamel); }
.rs-member .who { font-weight: 800; font-size: 1.05rem; margin: 0.05rem 0 0.15rem; }
.rs-member .role { font-weight: 700; font-size: 0.875rem; margin: 0; }
.rs-member .tops { color: var(--ink2); font-size: 0.8125rem; line-height: 1.4; margin: 0.25rem 0 0; }
@media (max-width: 820px) { .rs-filters { grid-template-columns: 1fr 1fr; } .rs-paper { grid-template-columns: 1fr; } }
@media (prefers-reduced-motion: reduce) {
  .rs-card, .rs-flow li { animation: none; }
  .rs-toc button, .rs-open .arrow { transition: none; }
  .rs-toc button:hover, .rs-open:hover .arrow { transform: none; }
}
@media (forced-colors: active) { .rs-step, .rs-hyp, .rs-member { border-color: CanvasText; } }
"

research_js <- "
(function () {
  if (window.__rsInit) return; window.__rsInit = true;
  document.addEventListener('click', function (e) {
    var t = e.target.closest('[data-rs-jump]');
    if (t) {
      var el = document.getElementById(t.getAttribute('data-rs-jump'));
      if (el) { var calm = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
        el.scrollIntoView({ behavior: calm ? 'auto' : 'smooth', block: 'start' }); }
      return;
    }
    var c = e.target.closest('.rs-copy');
    if (c) {
      var text = c.getAttribute('data-copy') || '';
      var done = function () { var old = c.getAttribute('data-label') || c.textContent; c.setAttribute('data-label', old);
        c.textContent = c.getAttribute('data-done') || 'Copied'; c.classList.add('is-done');
        setTimeout(function () { c.textContent = old; c.classList.remove('is-done'); }, 1800); };
      if (navigator.clipboard && window.isSecureContext) { navigator.clipboard.writeText(text).then(done, function () { fallback(); }); }
      else { fallback(); }
      function fallback() { var a = document.createElement('textarea'); a.value = text; a.setAttribute('readonly', '');
        a.style.position = 'fixed'; a.style.opacity = '0'; document.body.appendChild(a); a.select();
        try { document.execCommand('copy'); done(); } catch (err) {} document.body.removeChild(a); }
    }
  });
})();
"

research_ui <- function(id) {
  ns <- shiny::NS(id)
  tg <- htmltools::tags
  papers <- research_papers()
  cite <- function(...) .rs_cite(papers, ...)
  sec <- function(no, key) paste0("rs-sec-", key)
  toc <- list(c("1", "abstract", "Abstract"), c("2", "hypotheses", "Hypotheses"), c("3", "method", "Method"),
              c("4", "results", "Results"), c("5", "related", "Related work"), c("6", "gap", "Contribution"),
              c("7", "limits", "Limitations"), c("8", "future", "Future work"), c("9", "refs", "References"),
              c("10", "team", "Team"))

  step <- function(i, title, sub) tg$li(style = sprintf("--i:%d", i), tg$div(class = "rs-step", tg$b(title), tg$span(sub)))

  topics <- c("All topics" = "", stats::setNames(RESEARCH_TOPICS, RESEARCH_TOPICS))
  years <- c("Any year" = "", "2019 to 2021" = "2019-2021", "2022 to 2023" = "2022-2023", "2024 to 2026" = "2024-2026")

  tg$div(
    class = "rs",
    tg$style(htmltools::HTML(research_css)),
    tg$script(htmltools::HTML(research_js)),

    tg$header(
      class = "rs-head",
      tg$h1("Research"),
      tg$p(class = "rs-papertitle", "How response time breaks: regressing a web server's latency on four indicators under an application-layer flood"),
      tg$p(class = "rs-byline", "Team of five, for Dr. Maha Hamed. Every number on this page is computed from the lab, not typed in."),
      tg$ul(class = "rs-toc", lapply(toc, function(z) tg$li(tg$button(type = "button", `data-rs-jump` = sec(z[1], z[2]), tg$b(z[1]), z[3]))))
    ),

    .rs_card(1, "Abstract", id = sec(1, "abstract"), shiny::uiOutput(ns("abstract"))),

    .rs_card(2, "Research question and hypotheses", id = sec(2, "hypotheses"),
             tg$p(tg$b("Question. "), "Which server indicators drive response time during a flood, is the relation a straight line, and can the indicators tell the attack type?"),
             shiny::uiOutput(ns("hyps"))),

    .rs_card(3, "Method", id = sec(3, "method"), shiny::uiOutput(ns("method"))),

    .rs_card(4, "Results", id = sec(4, "results"), shiny::uiOutput(ns("results"))),

    .rs_card(5, "Related work", id = sec(5, "related"),
             tg$p("Eighteen papers from 2019 to 2026, each checked in the Crossref registry or opened in full. They support our design choices; none of them runs our regression."),
             tg$div(class = "rs-filters",
                    shiny::textInput(ns("q"), "Search the list", placeholder = "conformal, queueing, tail ..."),
                    shiny::selectInput(ns("topic"), "Topic", topics, selected = ""),
                    shiny::selectInput(ns("yr"), "Year", years, selected = ""),
                    shiny::actionButton(ns("reset"), "Clear", class = "btn-outline-secondary")),
             shiny::uiOutput(ns("papers")),
             tg$div(class = "rs-find",
                    tg$h3("Find more papers"),
                    tg$p(class = "rs-hint", "Searches scholarly databases for your keywords. Only the words you type are sent."),
                    tg$div(class = "rs-findrow",
                           shiny::textInput(ns("find_q"), "Keywords", placeholder = "e.g. HTTP flood response time regression"),
                           shiny::actionButton(ns("find"), "Search online", class = "btn-outline-secondary")),
                    shiny::uiOutput(ns("found")))),

    .rs_card(6, "Our contribution and the gap", id = sec(6, "gap"),
             tg$p(tg$b("The gap. "), "Across the 2019 to 2026 papers we found, none regresses web-server response time on packet rate, bandwidth, active connections and CPU usage during an application-layer flood. Detection papers classify traffic; queueing papers model packets. Few ask how much latency the next unit of load costs."),
             tg$ul(class = "rs-list",
                   tg$li(tg$span(class = "rs-lead", "A regression-first answer. "), "Response time is modelled with the methods of the course, in the course's order, and every test is shown against its critical value."),
                   tg$li(tg$span(class = "rs-lead", "A mechanism we can check. "), "The simulator has a known queueing mechanism, so each model is tested against the truth, including a stress test at loads it never saw."),
                   tg$li(tg$span(class = "rs-lead", "Honest uncertainty. "), "Predictions carry conformal intervals with measured coverage, the saturation knee carries an interval, and an early-warning detector watches the same indicators."))),

    .rs_card(7, "Limitations and threats to validity", id = sec(7, "limits"),
             tg$p("These limits are real, and each one changes how far the results travel."),
             tg$ul(class = "rs-list",
                   tg$li(tg$span(class = "rs-lead", "Simulated data. "), "The 500 runs come from our simulator, not from a production server. The numbers describe the simulator; they show the method works when the mechanism is known, not that a real server behaves the same."),
                   tg$li(tg$span(class = "rs-lead", "A single server model. "), "One queueing design stands for the server. Caches, autoscaling, load balancers and TLS handshakes are not modelled, so the knee location would move on a real system."),
                   tg$li(tg$span(class = "rs-lead", "Independence. "), "Runs are treated as independent. Real traffic is correlated in time, and the coverage guarantee of conformal intervals assumes exchangeable data ", cite("Barber"), "."),
                   tg$li(tg$span(class = "rs-lead", "Stationarity. "), "Each run is held at a fixed attack rate, so the models describe a steady state. A real attack ramps up and changes shape, which is why the live tab uses an early-warning detector and not these fits."),
                   tg$li(tg$span(class = "rs-lead", "Steady-state filter. "), "Saturated runs are set aside before fitting, so the regression describes the server before it collapses, not after."),
                   tg$li(tg$span(class = "rs-lead", "Collinear indicators. "), "Packet rate and bandwidth move together, so their individual slopes are unstable even when the predictions are stable."))),

    .rs_card(8, "Future work", id = sec(8, "future"),
             tg$ul(class = "rs-list",
                   tg$li("Replace the simulator with real load tests against a live web server, using a constant-rate tool such as wrk2 or k6 ", cite("Fruth"), "."),
                   tg$li("Test whether arrivals are really Poisson and repair the queueing law with a variance correction ", cite("Bhardwaj"), "."),
                   tg$li("Weight the conformal intervals for the shift from low to high load, and let them adapt as an attack ramps up ", cite("Tibshirani", "Gibbs"), "."),
                   tg$li("Add an extreme-value layer for the 99th percentile of response time ", cite("Rafiu", "Helm"), "."),
                   tg$li("Locate the knee a second way, with a Universal Scalability Law fit of throughput ", cite("Luckow", "Hamann"), "."),
                   tg$li("Freeze the early-warning baseline while an alarm is active ", cite("Zhang"), "."))),

    .rs_card(9, "References", id = sec(9, "refs"), sub = "APA 7th edition", shiny::uiOutput(ns("refs"))),

    .rs_card(10, "Team and roles", id = sec(10, "team"),
             tg$p("Five roles share the oral. If a question lands on the wrong person, they say who covers it and pass it on."),
             tg$div(class = "rs-team", lapply(seq_len(5), function(i) {
               r <- research_roles()[i, ]
               tg$div(class = "rs-member",
                      tg$div(class = "rid", r$role),
                      tg$div(class = "who", RESEARCH_TEAM_NAMES[i]),
                      tg$p(class = "role", r$title),
                      tg$p(class = "tops", r$topics))
             })))
  )
}

.research_cache <- new.env(parent = emptyenv())
research_numbers_cached <- function(lab) {
  key <- paste(format(lab$created), nrow(lab$runs))
  if (!identical(.research_cache$key, key)) {
    .research_cache$nums <- research_numbers(lab)
    .research_cache$key <- key
  }
  .research_cache$nums
}

research_server <- function(id, lab) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tg <- htmltools::tags
    papers <- research_papers()
    cite <- function(...) .rs_cite(papers, ...)
    nums <- shiny::reactive(research_numbers_cached(lab))
    n <- function(x) .rs_num(x)

    result_rows <- shiny::reactive({
      z <- nums()
      data.frame(
        key = c("fit", "curve", "knee", "diag", "attack", "stress", "cover", "ewma"),
        what = c("Do the four indicators explain response time?", "Is the relation curved?",
                 "Where does response time break?", "Does the straight line meet its assumptions?",
                 "Can the indicators name the attack?", "Which model survives heavy load?",
                 "Do the 95% intervals hold?", "Does the alarm come before the breach?"),
        value = c(sprintf("R\u00b2 = %.3f", z$r2), sprintf("F = %.1f", z$f_poly),
                  sprintf("%.1f%% CPU", z$knee), sprintf("%d of %d tests fail", z$diag_fail, z$diag_n),
                  sprintf("AUC = %.3f", z$auc), sprintf("%.1f%% error", z$stress_champ),
                  sprintf("%.0f%% covered", 100 * z$coverage_all),
                  if (is.na(z$lead_get)) "n/a" else sprintf("%+.0f s", z$lead_get)),
        reading = c(sprintf("F = %.1f against a critical value of %.2f.", z$f_mlr, z$f_mlr_crit),
                    sprintf("Degree-%d polynomial against the line, critical %.2f; R\u00b2 rises to %.3f.", z$poly_degree, z$f_poly_crit, z$r2_poly),
                    sprintf("95%% interval %.1f to %.1f; the slope rises from %.2f to %.2f ms per point.", z$knee_lo, z$knee_hi, z$knee_slope_before, z$knee_slope_after),
                    sprintf("Residual tests reject; the largest VIF is %.1f (%s).", z$vif_max, z$vif_name),
                    sprintf("Cross-validated; the likelihood-ratio test gives %.1f against %.1f.", z$lr, z$lr_crit),
                    sprintf("%s, against %.1f%% for the straight line, trained below 80%% CPU.", z$champion_label, z$stress_mlr),
                    sprintf("%.0f%% of heavy-load runs, over %d random splits.", 100 * z$coverage_high, z$coverage_splits),
                    "Seconds before the SLA breach in the GET-flood replay."),
        tab = c("basics", "classical", "selection", "diagnostics", "logistic", "modellab", "console", "live"),
        stringsAsFactors = FALSE)
    })

    output$abstract <- shiny::renderUI({
      z <- nums()
      tg$div(
        class = "rs-abstract",
        tg$p("We simulate ", n(z$n_runs), " application-layer flood runs against one web server and keep the ", n(z$n_stable),
             " steady-state runs to study how response time depends on packet rate, bandwidth, active connections and CPU usage."),
        tg$p("A multiple linear regression explains ", n(fmt_pct(100 * z$r2)), " of the variance (R²), yet the relation bends: a polynomial lifts R² to ",
             n(fmt_pct(100 * z$r2_poly)), " and a broken-stick fit puts the saturation knee at ", n(sprintf("%.1f%% CPU", z$knee)),
             " (95% interval ", n(sprintf("%.1f to %.1f", z$knee_lo, z$knee_hi)), ")."),
        tg$p("The same four indicators separate the two attack types with a cross-validated AUC of ", n(sprintf("%.3f", z$auc)), "."),
        tg$p("In validation, 95% conformal intervals from the ", z$champion_label, " covered ", n(sprintf("%.0f%%", 100 * z$coverage_all)),
             " of held-out runs, and in a stress test that trains below 80% CPU and predicts above it, its error was ",
             n(sprintf("%.1f%%", z$stress_champ)), " against ", n(sprintf("%.1f%%", z$stress_mlr)), " for the straight line."),
        tg$p(class = "rs-keywords", tg$b("Keywords: "), "multiple regression, polynomial regression, saturation knee, logistic regression, conformal prediction, DDoS, queueing")
      )
    })

    output$hyps <- shiny::renderUI({
      z <- nums()
      hyp <- function(id, claim, h0, test, stat, vs, reject, key, extra = NULL) {
        tg$div(class = "rs-hyp",
               tg$div(class = "rs-hyp-id", id),
               tg$p(class = "rs-hyp-claim", claim),
               tg$p(class = "rs-hyp-h0", h0),
               tg$p(class = "rs-hyp-test", test),
               tg$div(class = "rs-stat", stat, tg$span(class = "vs", "against"), vs),
               extra,
               tg$div(class = "rs-hyp-foot", .rs_chip(reject),
                      shiny::actionLink(ns(paste0("go_", key)), htmltools::tagList("See it ", htmltools::span(class = "arrow", "\u2192")),
                                        class = "kpi-link rs-open", `aria-label` = sprintf("Open %s", RESEARCH_TABS[[key]]))))
      }
      cmp <- list(h1 = z$f_mlr > z$f_mlr_crit, h2 = z$f_poly > z$f_poly_crit, h3 = z$lr > z$lr_crit)
      tg$div(
        class = "rs-hyps",
        hyp("H1", "Response time rises with the four indicators.",
            "H0: all four slopes are 0.", "Overall F-test of the multiple regression. Reject H0 when F > F_critical.",
            n(sprintf("F(%d, %d) = %.1f", z$df1_mlr, z$df2_mlr, z$f_mlr)), n(sprintf("F_critical = %.2f", z$f_mlr_crit)),
            cmp$h1, "basics"),
        hyp("H2", "The relation is non-linear, with a knee.",
            "H0: the straight line is enough.", "F-test of the degree-4 polynomial against the line. Reject H0 when F > F_critical.",
            n(sprintf("F(%d, %d) = %.1f", z$df1_poly, z$df2_poly, z$f_poly)), n(sprintf("F_critical = %.2f", z$f_poly_crit)),
            cmp$h2, "classical",
            extra = tg$p(class = "rs-hyp-test", "Knee at ", n(sprintf("%.1f%% CPU", z$knee)), " (", n(sprintf("%.1f to %.1f", z$knee_lo, z$knee_hi)), ").")),
        hyp("H3", "The attack type can be classified from the indicators.",
            "H0: the indicators carry no information (AUC = 0.5).", "Likelihood-ratio test of the logistic model. Reject H0 when the statistic exceeds the critical value.",
            n(sprintf("\u03c7²(%d) = %.1f", z$lr_df, z$lr)), n(sprintf("critical = %.2f", z$lr_crit)),
            cmp$h3, "logistic",
            extra = tg$p(class = "rs-hyp-test", "Cross-validated AUC ", n(sprintf("%.3f", z$auc)), ".")))
    })

    output$method <- shiny::renderUI({
      z <- nums()
      step <- function(i, title, sub) tg$li(style = sprintf("--i:%d", i), tg$div(class = "rs-step", tg$b(title), tg$span(sub)))
      flow <- function(cls, ...) tg$ol(class = paste("rs-flow", cls), ...)
      htmltools::tagList(
        tg$p(tg$b("Design. "), "A simulator sends a flood at a chosen rate to one queueing server and records four indicators and the response time. We ran ",
             n(z$n_runs), " runs and kept the ", n(z$n_stable), " steady-state runs for fitting."),
        tg$p(tg$b("Models. "), "We fit them in the order of the course, each one answering the weakness of the one before."),
        tg$p(tg$b("Validation. "), "Models are compared on runs they did not see, with a stress test and conformal intervals."),
        tg$div(class = "rs-flowlab", "Data"),
        flow("is-data",
             step(1, "Simulate", sprintf("%d flood runs", z$n_runs)),
             step(2, "Steady state", sprintf("%d runs kept", z$n_stable)),
             step(3, "Four indicators", "packets, bandwidth, connections, CPU")),
        tg$div(class = "rs-flowlab", "Models, in course order"),
        flow("is-models",
             step(1, "SLR", "one predictor"), step(2, "MLR", "four predictors"), step(3, "Polynomial", "curvature"),
             step(4, "Diagnostics", "residual tests"), step(5, "WLS", "unequal spread"), step(6, "Selection", "AIC, BIC, lasso"),
             step(7, "Logistic", "attack type"), step(8, "Beyond", "GAM, knee, conformal")),
        tg$div(class = "rs-flowlab", "Validation"),
        flow("is-valid",
             step(1, "Held-out", "cross-validated error"),
             step(2, "Stress test", "train below 80% CPU, test above"),
             step(3, "Conformal", "95% intervals, measured coverage")),
        tg$p(class = "fig-cap", "The study from simulation to validation. Blue boxes are data, rose boxes are models, green boxes are checks.")
      )
    })

    output$results <- shiny::renderUI({
      z <- nums()
      d <- result_rows()
      body <- lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        tg$tr(
          tg$td(class = "q", r$what),
          tg$td(n(r$value)),
          tg$td(tg$span(class = "read", r$reading)),
          tg$td(shiny::actionLink(ns(paste0("go_", r$key)), htmltools::tagList("Open ", htmltools::span(class = "arrow", "\u2192")),
                                  class = "kpi-link rs-open",
                                  `aria-label` = sprintf("Open %s: %s", RESEARCH_TABS[[r$tab]], r$what))))
      })
      htmltools::tagList(
        tg$div(class = "rs-scroll",
               tg$table(class = "rs-table",
                        tg$caption(tg$b("Table 1. "), "Key results. Each link opens the tab that shows the full analysis."),
                        tg$thead(tg$tr(lapply(c("Question", "Result", "Reading", ""), function(h) tg$th(scope = "col", h)))),
                        tg$tbody(body))),
        tg$div(.rs_knee_svg(lab$stable, z$knee_fit)),
        tg$p(class = "fig-cap", "Response time against CPU usage for the steady-state runs. A broken-stick fit bends at ",
             n(sprintf("%.1f%% CPU", z$knee)), " (shaded: 95% interval) and raises R² from ", n(sprintf("%.2f", z$r2_line)),
             " for a straight line to ", n(sprintf("%.2f", z$r2_broken)), ".")
      )
    })

    in_years <- function(y, rng) {
      if (!nzchar(rng)) return(rep(TRUE, length(y)))
      b <- as.integer(strsplit(rng, "-")[[1]])
      y >= b[1] & y <= b[2]
    }
    shown <- shiny::reactive({
      p <- research_search_local(papers, input$q %||% "")
      if (nzchar(input$topic %||% "")) p <- p[p$topic == input$topic, , drop = FALSE]
      p[in_years(p$year, input$yr %||% ""), , drop = FALSE]
    })
    paper_item <- function(r) {
      tg$li(class = "rs-paper",
            tg$div(class = "rs-year", r$year),
            tg$div(
              tg$p(class = "rs-ptitle", r$title),
              tg$p(class = "rs-pmeta", r$authors, " ", tg$em(r$source), if (nzchar(r$detail)) paste0(", ", r$detail),
                   tg$span(class = "rs-tag", r$topic)),
              tg$p(class = "rs-prel", r$relevance),
              tg$a(class = "rs-plink", href = r$link, target = "_blank", rel = "noopener noreferrer", r$link_label)))
    }
    output$papers <- shiny::renderUI({
      p <- shown()
      htmltools::tagList(
        tg$p(class = "rs-count", `aria-live` = "polite", sprintf("Showing %d of %d papers", nrow(p), nrow(papers))),
        if (nrow(p)) tg$ul(class = "rs-papers", lapply(seq_len(nrow(p)), function(i) paper_item(p[i, ])))
        else tg$p(class = "rs-note", "No paper in our list matches. Try fewer words, or search online below."))
    })
    shiny::observeEvent(input$reset, {
      shiny::updateTextInput(session, "q", value = "")
      shiny::updateSelectInput(session, "topic", selected = "")
      shiny::updateSelectInput(session, "yr", selected = "")
    })

    found <- shiny::eventReactive(input$find, {
      q <- trimws(input$find_q %||% "")
      if (!nzchar(q)) return(list(kind = "empty"))
      r <- research_online_search(q)
      if (isTRUE(r$ok)) return(list(kind = "online", q = q, r = r))
      list(kind = "local", q = q, local = research_search_local(papers, q))
    })
    output$found <- shiny::renderUI({
      f <- found()
      if (f$kind == "empty") return(tg$p(class = "rs-note", "Type a few keywords first."))
      if (f$kind == "online") {
        d <- f$r$results
        return(htmltools::tagList(
          tg$p(class = "rs-note is-ok", sprintf("%d results from %s. These are not in our reference list; read them before you cite them.", nrow(d), f$r$source)),
          tg$ul(class = "rs-papers", lapply(seq_len(nrow(d)), function(i) {
            r <- d[i, ]
            tg$li(class = "rs-paper", tg$div(class = "rs-year", r$year),
                  tg$div(tg$p(class = "rs-ptitle", r$title), if (nzchar(r$venue)) tg$p(class = "rs-pmeta", tg$em(r$venue)),
                         if (nzchar(r$link)) tg$a(class = "rs-plink", href = r$link, target = "_blank", rel = "noopener noreferrer", r$link)))
          }))))
      }
      p <- f$local
      htmltools::tagList(
        tg$p(class = "rs-note", "The online paper search is not reachable right now, so here is what our own list has for this."),
        if (nrow(p)) tg$ul(class = "rs-papers", lapply(seq_len(nrow(p)), function(i) paper_item(p[i, ])))
        else tg$p(class = "rs-pmeta", "Nothing in our 18 papers matches those words."))
    })

    output$refs <- shiny::renderUI({
      r <- papers[order(papers$authors, papers$year), ]
      plain <- paste(research_apa(r, html = FALSE), collapse = "\n\n")
      html <- research_apa(r, html = TRUE)
      htmltools::tagList(
        tg$div(class = "rs-refhead",
               tg$p(style = "margin:0", sprintf("%d references, in alphabetical order.", nrow(r))),
               tg$button(type = "button", class = "btn btn-primary rs-copy", `data-copy` = plain, `data-done` = "Copied",
                         `aria-label` = "Copy all references to the clipboard", "Copy references")),
        tg$ul(class = "rs-refs", lapply(html, function(h) tg$li(htmltools::HTML(h)))))
    })

    go <- shiny::reactiveVal(NULL)
    count <- 0L
    targets <- c(fit = "basics", curve = "classical", knee = "selection", diag = "diagnostics", attack = "logistic",
                 stress = "modellab", cover = "console", ewma = "live",
                 basics = "basics", classical = "classical", logistic = "logistic")
    for (key in names(targets)) local({
      k <- key
      shiny::observeEvent(input[[paste0("go_", k)]], {
        count <<- count + 1L
        go(list(tab = targets[[k]], n = count))
      }, ignoreInit = TRUE)
    })

    list(go = go, numbers = nums)
  })
}
