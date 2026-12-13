library(shiny)

for (pkg in c("mgcv", "glmnet", "quantreg", "minpack.lm", "ranger")) loadNamespace(pkg)

lab_path <- "artifacts/lab.rds"
if (!file.exists(lab_path)) {
  stop("artifacts/lab.rds not found. Run scripts/01_simulate_data.R and then scripts/02_fit_models.R first.")
}
lab <- readRDS(lab_path)

asset_url <- function(f) sprintf("%s?v=%s", f, as.integer(file.mtime(file.path("www", f))))

ui <- bslib::page_navbar(
  title = htmltools::span(class = "brand", brand_wordmark(30)),
  id = "tabs",
  selected = "overview",
  window_title = "DDoS Saturation Lab",
  theme = app_theme(),
  fillable = FALSE,
  navbar_options = bslib::navbar_options(underline = TRUE),
  header = htmltools::tagList(landing_ui(), askai_ui("askai"), htmltools::tags$head(
    htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
    htmltools::tags$link(rel = "stylesheet", href = asset_url("styles.css")),
    htmltools::tags$link(rel = "stylesheet", href = asset_url("motion.css")),
    lang_head(),
    htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    htmltools::tags$script(src = asset_url("motion.js"), defer = NA),
    htmltools::tags$script(src = asset_url("prewarm.js"), defer = NA),
    htmltools::tags$script(htmltools::HTML(
      "Shiny.addCustomMessageHandler('scroll-log', function (id) {
         setTimeout(function () { var el = document.getElementById(id); if (el) el.scrollTop = el.scrollHeight; }, 250);
       });
       // A tab opened from code (deep link, Home buttons, Course map) must not leave its navbar menu open.
       document.addEventListener('shown.bs.tab', function (e) {
         if (!(e.target && e.target.closest && e.target.closest('.navbar'))) return;
         document.querySelectorAll('.navbar .dropdown-menu.show').forEach(function (m) {
           var t = m.parentElement && m.parentElement.querySelector('[data-bs-toggle=\"dropdown\"]');
           if (t && window.bootstrap) bootstrap.Dropdown.getOrCreateInstance(t).hide(); else m.classList.remove('show');
         });
         var nc = document.querySelector('.navbar-collapse.show');
         if (nc && window.bootstrap) bootstrap.Collapse.getOrCreateInstance(nc).hide();
         window.scrollTo({ top: 0, behavior: 'instant' });
       });")),
    shiny::useBusyIndicators(spinners = TRUE, pulse = TRUE)
  )),
  bslib::nav_panel("Home", value = "overview", overview_ui("overview", lab)),
  bslib::nav_menu(
    "Learn",
    bslib::nav_panel("Course map", value = "course", course_ui("course")),
    bslib::nav_panel("Study quests", value = "study", study_ui("study")),
    bslib::nav_panel("Playground", value = "playground", playground_ui("playground")),
    bslib::nav_panel("Arcade", value = "arcade", arcade_ui("arcade")),
    bslib::nav_panel("Defend the server", value = "defend", defend_ui("defend")),
    bslib::nav_panel("Class battle", value = "battle", battle_ui("battle"))
  ),
  bslib::nav_menu(
    "Lab",
    bslib::nav_panel("Attack console", value = "console", console_ui("console", lab)),
    bslib::nav_panel("Live attack", value = "live", live_ui("live", lab)),
    bslib::nav_panel("AI analyst", value = "analyst", analyst_ui("analyst", lab))
  ),
  bslib::nav_menu(
    "Analysis",
    bslib::nav_panel("Regression basics", value = "basics", basics_ui("basics")),
    bslib::nav_panel("Model lab", value = "modellab", modellab_ui("modellab", lab)),
    bslib::nav_panel("Classical toolkit", value = "classical", classical_ui("classical", lab)),
    bslib::nav_panel("Diagnostics", value = "diagnostics", diagnostics_ui("diagnostics", lab)),
    bslib::nav_panel("Drivers", value = "drivers", drivers_ui("drivers", lab)),
    bslib::nav_panel("Little's law", value = "littles", littles_ui("littles", lab)),
    bslib::nav_panel("Selection and shrinkage", value = "selection", selection_ui("selection")),
    bslib::nav_panel("Logistic regression", value = "logistic", logistic_ui("logistic"))
  ),
  bslib::nav_menu(
    "Research",
    bslib::nav_panel("Research paper", value = "research", research_ui("research")),
    bslib::nav_panel("Data and method", value = "data", data_ui("data", lab)),
    bslib::nav_panel("Reproducibility", value = "repro", repro_ui("repro"))
  ),
  bslib::nav_spacer(),
  bslib::nav_item(lang_toggle_ui())
)

server <- function(input, output, session) {
  landing_server(input, session)
  prewarm_server(input, output, session)
  askai_server("askai", lab)
  shiny::observeEvent(session$clientData$url_search, {
    tab <- shiny::parseQueryString(session$clientData$url_search)$tab
    if (!is.null(tab) && grepl("^[a-z]+$", tab)) bslib::nav_select("tabs", tab)
  }, once = TRUE)
  console <- console_server("console", lab)
  overview <- overview_server("overview", lab, console)
  analyst_server("analyst", lab, console)
  live <- live_server("live", lab)
  modellab_server("modellab", lab)
  classical_server("classical", lab)
  diagnostics_server("diagnostics", lab)
  drivers_server("drivers", lab)
  littles_server("littles", lab)
  data_server("data", lab)
  basics_server("basics", lab)
  selection_server("selection", lab)
  logistic_server("logistic", lab)
  course <- course_server("course", lab)
  study <- study_server("study", lab)
  defend_server("defend", lab)
  arcade_server("arcade", lab)
  playground_server("playground", lab)
  battle_server("battle", lab)
  repro_server("repro", lab)
  research <- research_server("research", lab)
  shiny::observeEvent(research$go(), bslib::nav_select("tabs", research$go()$tab))
  shiny::observeEvent(course$go(), {
    g <- course$go()
    bslib::nav_select("tabs", g$tab)
    if (!is.null(g$quest)) study$open(g$quest)
  })

  shiny::observeEvent(overview$go(), bslib::nav_select("tabs", overview$go()$tab))
  shiny::observeEvent(overview$demo(), {
    bslib::nav_select("tabs", "live")
    live$play("query_flood")
  })
}

shinyApp(ui, server)
