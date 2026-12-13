APP_NAME <- "saturation-lab"
APP_TITLE <- "DDoS Saturation Lab"
AI_ENV_VARS <- c("ANTHROPIC_API_KEY", "LAB_LLM_BASE_URL", "LAB_LLM_API_KEY", "LAB_LLM_MODEL", "LAB_LLM_PROTOCOL")

deploy_files <- function(root = ".") {
  ls_rel <- function(dir, pattern = NULL) {
    f <- list.files(file.path(root, dir), recursive = TRUE, all.files = FALSE, pattern = pattern)
    if (length(f)) file.path(dir, f) else character()
  }
  files <- c(
    "app.R",
    ls_rel("R", "\\.R$"),
    ls_rel("www"),
    "artifacts/lab.rds",
    ls_rel("data", "\\.csv$"),
    ls_rel("scripts", "\\.R$"),
    "README.md",
    "renv.lock"
  )
  files <- unique(files)
  files[file.exists(file.path(root, files))]
}

BLOCKED_PATTERNS <- c(
  "(^|/)\\.Renviron", "(^|/)\\.env", "(^|/)\\.Rprofile", "(^|/)\\.git", "(^|/)\\.claude",
  "(^|/)rsconnect(/|$)", "^renv/", "^cache/", "^tests/", "^docs/", "^desktop/", "^deploy/", "^outputs/",
  "^General/", "^tools/", "^\\.", "\\.(pem|key|p12|pfx|bat|vbs|ps1|lnk|log|rds\\.bak)$",
  "secret", "token", "credential", "password", "api[_-]?key", "scratch", "\\.Rproj$", "\\.Rhistory$", "\\.RData$"
)
assert_safe <- function(files) {
  hit <- vapply(files, function(f) any(vapply(BLOCKED_PATTERNS, grepl, logical(1), x = f, ignore.case = TRUE)), logical(1))
  if (any(hit)) stop("Refusing to deploy. These files must not be uploaded:\n  ", paste(files[hit], collapse = "\n  "), call. = FALSE)
  need <- c("app.R", "artifacts/lab.rds", "renv.lock")
  if (!all(need %in% files)) stop("Missing required files: ", paste(setdiff(need, files), collapse = ", "), call. = FALSE)
  invisible(TRUE)
}

DEPS_FILE <- "_deploy_deps.R"
deps_source <- function() paste0(
  "# Lists packages for shinyapps.io's dependency scan. Never sourced.\n",
  "if (FALSE) {\n",
  paste0("  library(", c("shiny", "bslib", "bsicons", "plotly", "DT", "mgcv", "glmnet", "quantreg", "minpack.lm",
                         "ranger", "httr2", "commonmark", "ggplot2", "jsonlite", "sandwich", "lmtest", "zip"), ")", collapse = "\n"),
  "\n}\n")

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  root <- normalizePath(if (file.exists("app.R")) "." else "..", winslash = "/")
  if (!file.exists(file.path(root, "app.R"))) stop("Run this from the project folder (where app.R is).", call. = FALSE)
  files <- deploy_files(root)
  assert_safe(files)
  cat(sprintf("Safety check passed: %d files, %.1f MB.\n", length(files), sum(file.size(file.path(root, files))) / 1e6))
  cat("Top-level entries that will be uploaded: ", paste(sort(unique(sub("/.*", "", files))), collapse = ", "), "\n", sep = "")
  if ("--dry-run" %in% args) { cat("Dry run: nothing was uploaded.\n"); return(invisible(files)) }

  if (!requireNamespace("rsconnect", quietly = TRUE)) {
    cat("Installing rsconnect...\n"); install.packages("rsconnect", repos = "https://cloud.r-project.org")
  }
  accts <- rsconnect::accounts()
  if (is.null(accts) || !nrow(accts[accts$server == "shinyapps.io", , drop = FALSE])) {
    stop("No shinyapps.io account is saved on this computer.\n",
         "Open https://www.shinyapps.io > Account > Tokens, click Show, copy the setAccountInfo() line,\n",
         "run it once in R, then run this script again.", call. = FALSE)
  }

  env_vars <- NULL
  if ("--ai-from-env" %in% args) {
    env_vars <- AI_ENV_VARS[nzchar(Sys.getenv(AI_ENV_VARS))]
    cat("AI settings that will be set on the server (names only): ", if (length(env_vars)) paste(env_vars, collapse = ", ") else "none found", "\n", sep = "")
  } else {
    cat("No AI settings will be sent: the public site will use the offline analyst unless you add them in the dashboard.\n")
  }

  stage <- file.path(tempdir(), "saturation-lab-deploy")
  unlink(stage, recursive = TRUE); dir.create(stage)
  for (f in files) {
    dir.create(file.path(stage, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(stage, f))
  }
  writeLines(deps_source(), file.path(stage, DEPS_FILE))
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  stage_files <- c(files, DEPS_FILE)
  assert_safe(setdiff(stage_files, DEPS_FILE))

  rsconnect::deployApp(appDir = stage, appFiles = stage_files, appName = APP_NAME, appTitle = APP_TITLE,
                       account = NULL, envVars = env_vars, forceUpdate = TRUE, launch.browser = TRUE)
}

if (sys.nframe() == 0L) main()
