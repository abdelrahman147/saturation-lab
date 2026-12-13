.n_words <- function(x) length(strsplit(trimws(paste(x, collapse = " ")), "\\s+")[[1]])

.copy_budget <- function(what, x, max) {
  if (isTRUE(getOption("lab.copy_budget")) && !is.null(x) && .n_words(x) > max)
    warning(sprintf("%s has %d words (budget %d): %s", what, .n_words(x), max, x), call. = FALSE)
}

lab_layout_dep <- function() {
  js <- paste0("<script>(function(){if(window.labLayout)return;var L=window.labLayout={};",
    "function pane(el){return el.closest('.tab-pane')||document.body;}",
    "L.set=function(p,on){p.classList.toggle('explain-on',on);",
    "p.querySelectorAll('[data-explain-toggle]').forEach(function(b){b.setAttribute('aria-pressed',on?'true':'false');});",
    "p.querySelectorAll('.howto details').forEach(function(d){d.open=on;});};",
    "L.ensure=function(){document.querySelectorAll('.tab-pane').forEach(function(p){",
    "if(p.classList.contains('explain-on'))p.querySelectorAll('.howto details:not([open])').forEach(function(d){d.open=true;});",
    "if(p.querySelector('.howto')&&!p.querySelector('[data-explain-toggle]')){",
    "var bar=document.createElement('div');bar.className='explain-bar';",
    "bar.innerHTML='<button type=\"button\" class=\"explain-toggle\" data-explain-toggle aria-pressed=\"false\">",
    "<span class=\"explain-dot\" aria-hidden=\"true\"></span><span>Explain this page</span></button>';",
    "p.insertBefore(bar,p.firstChild);}});};",
    "document.addEventListener('click',function(e){",
    "var t=e.target.closest('[data-explain-toggle]');",
    "if(t){var p=pane(t);L.set(p,!p.classList.contains('explain-on'));return;}",
    "var g=e.target.closest('[data-goto]');",
    "if(g){e.preventDefault();var n=document.querySelector('.navbar a[data-value=\"'+g.getAttribute('data-goto')+'\"]');if(n)n.click();}});",
    "document.addEventListener('shown.bs.tab',L.ensure);",
    "if(window.jQuery)jQuery(document).on('shiny:idle shiny:connected shiny:value',L.ensure);",
    "document.addEventListener('DOMContentLoaded',L.ensure);",
    "})();</script>")
  htmltools::htmlDependency("lab-layout", "1.0.0", src = c(href = "lab-layout"), head = js)
}

explain_toggle <- function() {
  htmltools::tags$button(
    type = "button", class = "explain-toggle", `data-explain-toggle` = NA, `aria-pressed` = "false",
    htmltools::tags$span(class = "explain-dot", `aria-hidden` = "true"),
    htmltools::tags$span("Explain this page"))
}

page_head <- function(title, lede = NULL, course = NULL, ...) {
  .copy_budget("page_head title", title, 6)
  .copy_budget("page_head lede", lede, 12)
  actions <- Filter(Negate(is.null), list(...))
  htmltools::attachDependencies(
    htmltools::tags$header(
      class = "page-head",
      htmltools::tags$div(
        class = "page-head-main",
        htmltools::tags$h1(class = "page-title", title),
        if (!is.null(lede)) htmltools::tags$p(class = "page-lede", lede)),
      htmltools::tags$div(
        class = "page-head-side",
        if (!is.null(course))
          htmltools::tags$a(class = "course-chip", href = "#course", `data-goto` = "course",
                            bsicons::bs_icon("signpost-split", a11y = "deco"), course),
        actions,
        explain_toggle())),
    lab_layout_dep())
}

page_section <- function(title, ..., note = NULL) {
  htmltools::tags$section(
    class = "page-section",
    htmltools::tags$div(
      class = "ps-head",
      htmltools::tags$h2(class = "ps-title", title),
      if (!is.null(note)) htmltools::tags$p(class = "ps-note", note)),
    htmltools::tags$div(class = "ps-body", ...))
}

grid_main <- function(main, side) {
  htmltools::tags$div(class = "lab-grid grid-main", main, side)
}

grid_2 <- function(a, b) {
  htmltools::tags$div(class = "lab-grid grid-2", a, b)
}

stat_item <- function(label, value, sub = NULL, status = NULL) {
  htmltools::tags$div(
    class = paste("ledger-item", if (!is.null(status)) paste0("status-", status)),
    htmltools::tags$div(class = "ledger-label", label),
    htmltools::tags$div(class = "ledger-value", value),
    if (!is.null(sub)) htmltools::tags$div(class = "ledger-sub", sub))
}

stat_ledger <- function(...) {
  items <- Filter(Negate(is.null), list(...))
  n <- length(items)
  if (n) items[[1]] <- htmltools::tagAppendAttributes(items[[1]], class = "ledger-lead")
  htmltools::tags$div(class = "stat-ledger", style = sprintf("--rest:%d", max(n - 1L, 1L)), items)
}

fig_cap <- function(...) htmltools::tags$p(class = "fig-cap", ...)
