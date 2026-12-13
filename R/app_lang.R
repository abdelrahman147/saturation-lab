lab_default_lang <- function() {
  l <- tolower(trimws(Sys.getenv("LAB_LANG", "ar")))
  if (startsWith(l, "en")) "en" else "ar"
}

lab_lang <- function(input) {
  l <- tryCatch(shiny::isolate(input$lab_lang), error = function(e) NULL)
  if (is.null(l) || !nzchar(l)) lab_default_lang() else if (startsWith(tolower(l), "ar")) "ar" else "en"
}

.lang_asset <- function(f) {
  p <- file.path("www", f)
  if (file.exists(p)) sprintf("%s?v=%s", f, as.integer(file.mtime(p))) else f
}

lang_head <- function() {
  def <- lab_default_lang()
  pre <- sprintf(
    "window.LAB_DEFAULT_LANG=%s;
(function(){var d=document.documentElement,l=null;
try{var q=new URLSearchParams(location.search).get('lang');if(q==='ar'||q==='en')localStorage.setItem('labLang',q);l=localStorage.getItem('labLang')}catch(e){}
if(l!=='ar'&&l!=='en')l=window.LAB_DEFAULT_LANG||'ar';
d.lang=l==='ar'?'ar-EG':'en';d.dir=l==='ar'?'rtl':'ltr';d.setAttribute('data-lab-lang',l);
if(l==='ar'){d.classList.add('lab-pending');setTimeout(function(){d.classList.remove('lab-pending');d.classList.add('lab-ready');},3000);}
})();", jsonlite::toJSON(def, auto_unbox = TRUE))
  htmltools::tagList(
    htmltools::tags$script(htmltools::HTML(pre)),
    htmltools::tags$link(rel = "stylesheet", href = .lang_asset("arabic.css")),
    htmltools::tags$script(src = .lang_asset("i18n.js"))
  )
}

lang_toggle_ui <- function() {
  htmltools::div(
    class = "lang-toggle no-i18n", role = "group", `aria-label` = "Language / اللغة", title = "العربية / English",
    htmltools::span(class = "lang-thumb", `aria-hidden` = "true"),
    htmltools::tags$button(type = "button", `data-lang` = "ar", lang = "ar", `aria-pressed` = "true", `aria-label` = "العربية", "ع"),
    htmltools::tags$button(type = "button", `data-lang` = "en", lang = "en", `aria-pressed` = "false", `aria-label` = "English", "EN")
  )
}
