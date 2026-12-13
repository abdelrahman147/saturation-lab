landing_enabled <- function() !identical(tolower(trimws(Sys.getenv("LAB_LANDING", ""))), "off")
landing_desktop <- function() identical(trimws(Sys.getenv("LAB_DESKTOP", "")), "1")

.landing_asset <- function(f) {
  p <- file.path("www", f)
  if (file.exists(p)) sprintf("%s?v=%s", f, as.integer(file.mtime(p))) else f
}

.ll_t <- function(en, ar) {
  htmltools::tagList(
    htmltools::tags$span(class = "ll-t", lang = "en", dir = "ltr", en),
    htmltools::tags$span(class = "ll-t", lang = "ar", dir = "rtl", ar)
  )
}

.ll_boyle <- function(size = 320) {
  svg <- as.character(server_glyph("ok", size))
  wisps <- paste0(.WISP(8, 80, 1.05), .WISP(24, 74, 1.15))
  svg <- sub('<g class="b-steam">', paste0('<g class="b-steam">', wisps), svg, fixed = TRUE)
  cx <- 17; cy <- 84
  arc <- function(r) {
    a <- c(122, 168) * pi / 180
    sprintf('<path d="M%.1f %.1fA%g %g 0 0 0 %.1f %.1f" fill="none" stroke="#2B1A14" stroke-width="4.5" stroke-linecap="round"/>',
            cx + r * cos(a[1]), cy - r * sin(a[1]), r, r, cx + r * cos(a[2]), cy - r * sin(a[2]))
  }
  whistle <- paste0('<g class="ll-whistle" aria-hidden="true">', arc(26), arc(38), arc(50), "</g>")
  svg <- sub('<g class="b-sweat">', paste0(whistle, '<g class="b-sweat">'), svg, fixed = TRUE)
  htmltools::HTML(svg)
}

.ll_arrow <- function() {
  htmltools::HTML(paste0('<svg class="ll-arrow" viewBox="0 0 24 24" width="22" height="22" aria-hidden="true" focusable="false">',
                         '<path d="M5 12h13M13 6l6 6-6 6" fill="none" stroke="currentColor" stroke-width="2.6" ',
                         'stroke-linecap="round" stroke-linejoin="round"/></svg>'))
}

.ll_toggle <- function() {
  htmltools::div(
    class = "lang-toggle no-i18n ll-toggle", role = "group", `aria-label` = "Language / اللغة",
    htmltools::span(class = "lang-thumb", `aria-hidden` = "true"),
    htmltools::tags$button(type = "button", `data-lang` = "ar", lang = "ar", `aria-pressed` = "true",
                           `aria-label` = "العربية", "ع"),
    htmltools::tags$button(type = "button", `data-lang` = "en", lang = "en", `aria-pressed` = "false",
                           `aria-label` = "English", "EN")
  )
}

.ll_boot <- function() {
  js <- "
(function () {
  var d = document.documentElement, o = document.getElementById('lab-landing'), q;
  try { q = new URLSearchParams(location.search); } catch (e) { q = null; }
  function has(k) { return !!q && q.has(k); }
  var dbg = has('debugframe'), ent = false;
  try { ent = sessionStorage.getItem('labEntered') === '1'; } catch (e) {}
  var skip = has('tab') || has('join') || (q && q.get('skipintro') === '1') || (ent && !dbg);
  if (!o) return;
  if (skip) { d.classList.add('ll-skip'); return; }
  if (q && q.get('desktop') === '1') o.setAttribute('data-mode', 'desktop');
  if (!d.getAttribute('data-lab-lang')) {
    var l = null;
    try { var p = q && q.get('lang'); if (p === 'ar' || p === 'en') localStorage.setItem('labLang', p); l = localStorage.getItem('labLang'); } catch (e) {}
    if (l !== 'ar' && l !== 'en') l = window.LAB_DEFAULT_LANG || 'ar';
    d.lang = l === 'ar' ? 'ar-EG' : 'en'; d.dir = l === 'ar' ? 'rtl' : 'ltr'; d.setAttribute('data-lab-lang', l);
  }
  d.classList.add('ll-on');
  if (d.getAttribute('data-lab-lang') === 'ar') {
    ['fustat-arabic-var', 'baloo-bhaijaan-2-arabic-var'].forEach(function (f) {
      var k = document.createElement('link'); k.rel = 'preload'; k.as = 'font'; k.type = 'font/woff2';
      k.crossOrigin = 'anonymous'; k.href = 'fonts/ar/' + f + '.woff2'; document.head.appendChild(k);
    });
  }
})();"
  htmltools::tags$script(htmltools::HTML(js))
}

landing_download <- function(url = Sys.getenv("LAB_DOWNLOAD_URL", "")) {
  url <- trimws(url)
  if (!grepl("^https://[^\\s\"'<>]+$", url, perl = TRUE)) return(NULL)
  htmltools::tags$a(
    id = "ll-dl", class = "ll-dl ll-fade ll-rise", href = url, rel = "noopener",
    htmltools::HTML(paste0('<svg viewBox="0 0 24 24" width="18" height="18" aria-hidden="true" focusable="false">',
                           '<path d="M12 4v11M7 11l5 5 5-5M5 20h14" fill="none" stroke="currentColor" stroke-width="2.4" ',
                           'stroke-linecap="round" stroke-linejoin="round"/></svg>')),
    htmltools::span(class = "ll-dl-label", .ll_t("Download for Windows", "حمّل نسخة ويندوز")),
    htmltools::span(class = "ll-dl-meta", .ll_t("260 MB, works offline", "260 ميجا، بتشتغل أوفلاين"))
  )
}

landing_ui <- function(desktop = landing_desktop()) {
  if (!landing_enabled()) return(NULL)
  wm_top <- htmltools::div(class = "ll-wm ll-wm-top ll-rise", `aria-hidden` = "true", brand_wordmark(30))
  wm_mid <- htmltools::div(class = "ll-wm ll-wm-mid", `aria-label` = "Saturation Lab", brand_wordmark(46))
  copy <- if (!desktop) htmltools::tagList(
    htmltools::tags$h1(id = "ll-title", class = "ll-title ll-fade ll-rise",
                       .ll_t("Watch a server boil under attack.",
                             "شوف السيرفر وهو بيغلي تحت الهجوم.")),
    htmltools::tags$p(id = "ll-sub", class = "ll-sub ll-fade ll-rise",
                      .ll_t("Launch an attack, raise the load, and watch response time explode.",
                            "شغّل هجوم، ارفع الحمل، وشوف زمن الاستجابة بيطلع في السما.")),
    htmltools::tags$button(
      type = "button", id = "ll-cta", class = "ll-cta ll-fade ll-rise",
      htmltools::span(class = "ll-cta-face",
                      htmltools::span(class = "ll-cta-label", .ll_t("Enter the lab", "ادخل المعمل")),
                      .ll_arrow())),
    landing_download()
  )
  htmltools::tagList(
    htmltools::tags$link(rel = "stylesheet", href = .landing_asset("landing.css")),
    htmltools::tags$link(rel = "preload", as = "font", type = "font/woff2", crossorigin = "anonymous", href = "fonts/bagel-fat-one-400.woff2"),
    htmltools::tags$link(rel = "preload", as = "font", type = "font/woff2", crossorigin = "anonymous", href = "fonts/figtree-var.woff2"),
    htmltools::div(
      id = "lab-landing", class = "lab-landing no-i18n", `data-mode` = if (desktop) "desktop" else "full",
      role = "dialog", `aria-modal` = "true", `aria-labelledby` = if (desktop) NULL else "ll-title",
      `aria-label` = if (desktop) "DDoS Saturation Lab" else NULL,
      `aria-describedby` = if (desktop) NULL else "ll-sub", tabindex = "-1",
      htmltools::div(
        class = "ll-stage",
        htmltools::div(class = "ll-top ll-fade", if (!desktop) wm_top, if (!desktop) .ll_toggle()),
        htmltools::tags$main(
          class = "ll-main",
          htmltools::div(class = "ll-boyle", `aria-hidden` = "true", .ll_boyle(320)),
          wm_mid,
          htmltools::div(class = "ll-line ll-line-main", `aria-hidden` = "true", htmltools::tags$i()),
          copy
        ),
        if (!desktop) htmltools::tags$footer(
          class = "ll-foot ll-fade",
          htmltools::span(.ll_t("Modern Regression · Dr. Maha Hamed · Horus University",
                                "الانحدار الحديث · د. مها حامد · جامعة حورس")))
      ),
      htmltools::div(
        class = "ll-sweep", `aria-hidden` = "true",
        htmltools::div(class = "ll-warm",
                       htmltools::div(class = "ll-warm-boyle", server_glyph("risk", 132)),
                       htmltools::div(class = "ll-warm-text", .ll_t("Warming up the lab", "بنسخّن المعمل")),
                       htmltools::div(class = "ll-line ll-line-warm", htmltools::tags$i()))
      ),
      htmltools::div(class = "ll-live ll-sr", role = "status", `aria-live` = "polite")
    ),
    .ll_boot(),
    htmltools::tags$script(src = .landing_asset("landing.js"), defer = NA)
  )
}

landing_server <- function(input, session) {
  entered <- shiny::reactive(input$lab_entered)
  shiny::observeEvent(input$lab_entered, {
    session$userData$lab_entered_at <- Sys.time()
  })
  entered
}
