repro_is_secret <- function(path) {
  b <- tolower(basename(path))
  grepl("^\\.env", b) || b %in% c(".renviron", ".rprofile.local", ".httr-oauth", "id_rsa", "id_ed25519") ||
    grepl("\\.(pem|key|p12|pfx)$", b) || grepl("(secret|credential|apikey|api_key|token)", b)
}

repro_seeds <- function(root = ".") {
  fs <- sort(list.files(file.path(root, "scripts"), pattern = "[.]R$", full.names = TRUE))
  do.call(rbind, c(list(data.frame(file = character(), line = integer(), code = character())), lapply(fs, function(f) {
    ln <- readLines(f, warn = FALSE)
    i <- which(grepl("seed", ln, ignore.case = TRUE) & !grepl("^\\s*#", ln))
    if (!length(i)) return(NULL)
    data.frame(file = basename(f), line = i, code = trimws(ln[i]))
  })))
}

repro_versions <- function(root = ".", pkgs = c("shiny", "bslib", "plotly", "mgcv", "glmnet", "quantreg", "minpack.lm",
                                                "ranger", "sandwich", "lmtest", "jsonlite", "renv")) {
  lock <- jsonlite::fromJSON(file.path(root, "renv.lock"), simplifyVector = FALSE)
  v <- vapply(pkgs, function(p) lock$Packages[[p]]$Version %||% NA_character_, "")
  rbind(data.frame(item = "R", version = lock$R$Version), data.frame(item = pkgs[!is.na(v)], version = v[!is.na(v)]))
}

repro_md5 <- function(root = ".") {
  fs <- file.path(root, c("renv.lock", "artifacts/lab.rds"))
  data.frame(file = c("renv.lock", "artifacts/lab.rds"),
             md5 = ifelse(file.exists(fs), unname(tools::md5sum(fs)), NA_character_))
}

repro_bundle_files <- function(root = ".") {
  rel <- function(d, pat = NULL) list.files(file.path(root, d), recursive = TRUE, all.files = TRUE, pattern = pat)
  out <- c(file.path("scripts", rel("scripts")), file.path("R", rel("R")),
           intersect(c("app.R", "renv.lock", "README.md"), list.files(root, all.files = TRUE)),
           file.path("data", rel("data", "ddos_runs[.]csv$")))
  out[!vapply(out, repro_is_secret, logical(1)) & file.exists(file.path(root, out))]
}

repro_make_bundle <- function(path, root = ".") {
  fs <- repro_bundle_files(root)
  stopifnot(!any(vapply(fs, repro_is_secret, logical(1))))
  old <- setwd(root); on.exit(setwd(old), add = TRUE)
  zip::zipr(normalizePath(path, mustWork = FALSE), fs)
  invisible(fs)
}

limitations_facts <- function(lab) {
  f <- overview_facts(lab)
  bp <- lab$diagnostics$mlr$tests
  bp <- bp[grepl("^Breusch", bp$test), ]
  cov <- lab$coverage_splits
  list(n_runs = f$n_runs, coverage = f$coverage, target = 0.95, splits = f$splits, coverage_p10 = f$coverage_p10,
       bp_stat = bp$statistic[1], bp_p = bp$p_value[1], champion = lab$champion)
}

limitations_items <- function(lab) {
  z <- limitations_facts(lab)
  c(sprintf("The data are simulated: %d stable runs from a discrete-event model, not real traffic.", z$n_runs),
    sprintf("Conformal coverage is %.1f%% against a %.0f%% target, averaged over %d re-splits; the weakest 10%% of splits reach %.1f%%.",
            100 * z$coverage, 100 * z$target, z$splits, 100 * z$coverage_p10),
    sprintf("The constant-variance assumption fails: Breusch-Pagan = %.1f, p %s. Fixes: WLS and HC3 standard errors.",
            z$bp_stat, if (z$bp_p < 0.001) "< 0.001" else sprintf("= %.3f", z$bp_p)),
    "Everything is fitted on a single server model: one CPU and one queue, so the results may not carry to another setup.")
}

repro_css <- "
.repro-table table { width: 100%; font-size: var(--fs-note); }
.repro-table th { font-weight: 700; text-align: start; }
.repro-sum td:last-child { font-family: var(--font-num); overflow-wrap: anywhere; }
.repro-limits { max-width: 72ch; margin: 0; padding-inline-start: 1.1rem; }
.repro-limits li { margin-bottom: var(--sp-2); }
"

repro_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tagList(
    htmltools::tags$style(htmltools::HTML(repro_css)),
    page_head("Reproducibility", "Re-run every number from scratch."),
    grid_main(
      bslib::card(class = "repro-table", bslib::card_header("Random seeds"), shiny::tableOutput(ns("seeds"))),
      bslib::card(bslib::card_header("Download the bundle"),
                  htmltools::p(class = "viz-note", "Scripts, code, data and package lock in one zip. No secrets inside."),
                  shiny::downloadButton(ns("bundle"), "Download bundle", class = "btn-primary"))),
    grid_2(
      bslib::card(class = "repro-table", bslib::card_header("Versions"), shiny::tableOutput(ns("versions"))),
      bslib::card(class = "repro-table repro-sum", bslib::card_header("Checksums (MD5)"), shiny::tableOutput(ns("md5")))),
    page_section("Limitations", shiny::uiOutput(ns("limits"))))
}

repro_server <- function(id, lab, root = ".") {
  shiny::moduleServer(id, function(input, output, session) {
    output$seeds <- shiny::renderTable(repro_seeds(root))
    output$versions <- shiny::renderTable(repro_versions(root))
    output$md5 <- shiny::renderTable(repro_md5(root))
    output$limits <- shiny::renderUI(htmltools::tags$ul(class = "repro-limits", lapply(limitations_items(lab), htmltools::tags$li)))
    output$bundle <- shiny::downloadHandler(
      filename = function() "ddos-lab-repro-bundle.zip",
      content = function(file) repro_make_bundle(file, root), contentType = "application/zip")
  })
}
