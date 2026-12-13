root <- normalizePath(file.path(testthat::test_path(), "..", ".."))

OFFLINE_ASSET_PATTERNS <- c(
  css_import   = "@import\\s+(url\\()?\\s*[\"']?https?:",
  css_url      = "url\\(\\s*[\"']?https?:",
  html_tag     = "<(link|script|img|iframe|source|video|audio|embed|object)\\b[^>]*\\b(src|href|data)\\s*=\\s*[\"']https?:",
  r_tag        = "\\b(link|script|img|iframe|source|includeScript|includeCSS)\\s*\\([^)]*\\b(src|href)\\s*=\\s*[\"']https?:",
  r_dependency = "\\bsrc\\s*=\\s*c\\(\\s*href\\s*=\\s*[\"']https?:",
  js_assign    = "\\.(src|href)\\s*=\\s*[\"']https?:",
  js_fetch     = "\\b(fetch|importScripts|import)\\s*\\(\\s*[\"']https?:",
  js_xhr       = "\\.open\\(\\s*[\"'](GET|POST)[\"']\\s*,\\s*[\"']https?:",
  cdn_host     = "googleapis\\.com|gstatic\\.com|fonts\\.google|jsdelivr|cdnjs|unpkg\\.com|bootstrapcdn|polyfill\\.io|cloudflare\\.com|mathjax\\.(rstudio|org)",
  r_online_fn  = "\\b(withMathJax|font_google|font_link|google_font)\\s*\\("
)

OFFLINE_ALLOWED_FILES <- c(
  "R/research_data.R"    = "paper links shown as plain links (documentation)",
  "R/agent.R"            = "Anthropic API endpoint, used only when a key is set",
  "R/agent_tools_web.R"  = "web_search and fetch_page tools, online-only by design"
)
OFFLINE_ALLOWED_URL <- "^https?://www\\.w3\\.org/"

offline_scan_lines <- function(lines, file) {
  out <- list()
  for (i in seq_along(lines)) {
    ln <- lines[[i]]
    if (!grepl("https?:|MathJax|font_google|font_link|google_font", ln)) next
    urls <- regmatches(ln, gregexpr("https?://[^\"'\\s)>]+", ln, perl = TRUE))[[1]]
    urls <- urls[!grepl(OFFLINE_ALLOWED_URL, urls)]
    hit <- names(OFFLINE_ASSET_PATTERNS)[vapply(OFFLINE_ASSET_PATTERNS, grepl, logical(1), x = ln, ignore.case = TRUE, perl = TRUE)]
    if (length(hit) && (length(urls) || any(c("cdn_host", "r_online_fn") %in% hit))) {
      out[[length(out) + 1]] <- data.frame(file = file, line = i, kind = hit[[1]],
                                           text = trimws(substr(ln, 1, 140)), stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else
    data.frame(file = character(), line = integer(), kind = character(), text = character())
}

offline_scan_project <- function(root) {
  files <- c(list.files(file.path(root, "www"), pattern = "\\.(js|css|html|json|svg|map)$", recursive = TRUE, full.names = TRUE),
             list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE),
             file.path(root, "app.R"))
  files <- files[file.exists(files)]
  rel <- function(f) sub("^/", "", sub(root, "", gsub("\\\\", "/", f), fixed = TRUE))
  res <- lapply(files, function(f) {
    r <- rel(normalizePath(f, winslash = "/"))
    if (r %in% names(OFFLINE_ALLOWED_FILES)) return(NULL)
    offline_scan_lines(readLines(f, warn = FALSE, encoding = "UTF-8"), r)
  })
  res <- Filter(Negate(is.null), res)
  if (length(res)) do.call(rbind, res) else offline_scan_lines(character(), "")
}

test_that("the scanner flags runtime asset URLs and ignores harmless ones", {
  bad <- c(
    '@import url("https://fonts.googleapis.com/css2?family=Figtree");',
    '<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/x/x.css">',
    '<script src="https://unpkg.com/plotly"></script>',
    '.hero { background: url(https://example.com/a.png); }',
    'htmltools::tags$script(src = "https://example.com/x.js")',
    'img.src = "https://example.com/pic.png";',
    'fetch("https://api.example.com/data")',
    'bslib::font_google("Figtree")',
    'shiny::withMathJax(shiny::helpText("$x$"))'
  )
  for (b in bad) expect_gt(nrow(offline_scan_lines(b, "x")), 0, label = b)
  ok <- c(
    'var NS_SVG = "http://www.w3.org/2000/svg";',
    '<a href="https://arxiv.org/abs/1904.06019">paper</a>',
    'src: url("fonts/figtree-var.woff2") format("woff2");',
    'url("data:image/svg+xml,%3Csvg xmlns=\'http://www.w3.org/2000/svg\'%3E%3C/svg%3E")',
    'htmltools::tags$link(rel = "icon", href = "favicon.svg")'
  )
  for (g in ok) expect_equal(nrow(offline_scan_lines(g, "x")), 0, label = g)
})

test_that("no file in www/, R/ or app.R loads a runtime asset from the internet", {
  hits <- offline_scan_project(root)
  expect_true(nrow(hits) == 0,
              info = paste0("Runtime asset URLs found (the app would break offline):\n",
                            paste(sprintf("  %s:%d [%s] %s", hits$file, hits$line, hits$kind, hits$text), collapse = "\n")))
})

test_that("every font file named in styles.css is bundled", {
  css <- readLines(file.path(root, "www", "styles.css"), warn = FALSE, encoding = "UTF-8")
  rel <- unlist(regmatches(css, gregexpr("url\\(\"?(fonts/[^\")]+)\"?\\)", css)))
  rel <- unique(sub("^url\\(\"?([^\")]+)\"?\\)$", "\\1", rel))
  expect_gt(length(rel), 0)
  for (f in rel) expect_true(file.exists(file.path(root, "www", f)), info = f)
  for (fam in c("Figtree", "Bagel Fat One", "JetBrains Mono")) {
    expect_true(any(grepl(sprintf("@font-face\\s*\\{\\s*font-family:\\s*\"%s\"", fam), css)), info = fam)
  }
})

with_no_ai_keys <- function(code) {
  withr::with_envvar(c(LAB_LLM_BASE_URL = NA, LAB_LLM_API_KEY = NA, LAB_LLM_MODEL = NA, LAB_LLM_PROTOCOL = NA,
                       ANTHROPIC_API_KEY = NA, ANTHROPIC_AUTH_TOKEN = NA, LAB_FAKE_LLM = NA, LAB_OFFLINE = NA), code)
}

test_that("with no AI key the analyst, tutor and Ask-AI all run offline", {
  skip_if_no_lab()
  skip_if(nzchar(Sys.which("ant")), "the `ant` CLI is installed, so credentials may exist")
  with_no_ai_keys({
    expect_equal(analyst_mode(), "offline")
    expect_false(llm_config()$gateway$enabled)
    expect_equal(tutor_backend(), "offline")

    a <- ask_analyst("Why is the server slow right now?", scenario_ctx(), lab)
    expect_true(nzchar(a$text))
    expect_equal(a$mode, "offline")

    tt <- tutor_explain("Find t.", "12", "39", "t = b / S.E = 39, so reject H0.")
    expect_equal(tutor_source(tt), "offline")
    expect_match(as.character(tt), "reject H0", fixed = TRUE)

    k <- askai_answer("What does R squared mean?", list(tab = "classical"))
    expect_equal(k$source, "offline")
    expect_true(nzchar(k$text))
  })
})

test_that("a dead network in AI mode falls back to the stored answers instead of failing", {
  down <- function(body) stop("could not resolve host")
  with_no_ai_keys({
    tt <- tutor_explain("Find t.", "12", "39", "t = 39, reject H0.", transport = down, mode = "claude")
    expect_equal(tutor_source(tt), "offline")
    k <- askai_answer("What does R squared mean?", list(tab = "classical"), mode = "claude", transport = down)
    expect_equal(k$source, "offline")
    expect_true(nzchar(k$text))
  })
})

test_that("the shinyapps.io file list is explicit and contains no secrets, tests or notes", {
  deploy <- file.path(root, "deploy", "deploy_shinyapps.R")
  skip_if_not(file.exists(deploy), "deploy/deploy_shinyapps.R not present")
  env <- new.env()
  sys.source(deploy, envir = env)
  files <- env$deploy_files(root)
  expect_true(all(c("app.R", "artifacts/lab.rds", "renv.lock") %in% files))
  expect_true(any(startsWith(files, "R/")) && any(startsWith(files, "www/")))
  expect_false(any(grepl("(^|/)\\.(Renviron|env|Rprofile)|(^|/)\\.env|^tests/|^docs/|^desktop/|^deploy/|^cache/|^outputs/|^General/|^renv/|\\.(pem|key)$|secret|token", files, ignore.case = TRUE)))
  expect_silent(env$assert_safe(files))
  expect_error(env$assert_safe(c(files, ".Renviron")))
  expect_error(env$assert_safe(c(files, "tests/testthat/test-x.R")))
})

offline_find_browser <- function() {
  c(Sys.getenv("CHROMOTE_CHROME"),
    "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
    "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
    "C:/Program Files/Google/Chrome/Application/chrome.exe") |>
    (\(p) p[nzchar(p) & file.exists(p)])() |> utils::head(1)
}

offline_tab_values <- function(root) {
  src <- readLines(file.path(root, "app.R"), warn = FALSE, encoding = "UTF-8")
  v <- unlist(regmatches(src, gregexpr("nav_panel\\([^\\n]*?value\\s*=\\s*\"[a-z]+\"", src, perl = TRUE)))
  unique(sub(".*value\\s*=\\s*\"([a-z]+)\"$", "\\1", v))
}

offline_free_port <- function(start = 4530L) {
  for (p in start:(start + 40L)) {
    con <- tryCatch(suppressWarnings(socketConnection("127.0.0.1", p, open = "r+", timeout = 1)), error = function(e) NULL)
    if (is.null(con)) return(p)
    close(con)
  }
  stop("no free port")
}

test_that("every tab loads with all external hosts blocked and makes no outside request", {
  skip_if_not(identical(Sys.getenv("LAB_OFFLINE_BROWSER"), "1"), "set LAB_OFFLINE_BROWSER=1 to run the browser check")
  skip_if_not_installed("chromote"); skip_if_not_installed("processx")
  browser <- offline_find_browser()
  skip_if(length(browser) == 0, "no Edge or Chrome found")
  Sys.setenv(CHROMOTE_CHROME = browser)
  options(chromote.timeout = 120)

  port <- as.integer(Sys.getenv("LAB_OFFLINE_PORT", offline_free_port(4530L)))
  rscript <- file.path(R.home("bin"), "Rscript")
  srv <- processx::process$new(
    rscript, c("-e", sprintf("shiny::runApp('.', host = '127.0.0.1', port = %d, launch.browser = FALSE)", port)),
    wd = root, stdout = "|", stderr = "|",
    env = c("current", LAB_LLM_BASE_URL = "", LAB_LLM_API_KEY = "", LAB_LLM_MODEL = "", ANTHROPIC_API_KEY = "",
            ANTHROPIC_AUTH_TOKEN = "", LAB_FAKE_LLM = "", LAB_OFFLINE = ""))
  on.exit(if (srv$is_alive()) srv$kill_tree(), add = TRUE)
  t0 <- Sys.time()
  repeat {
    con <- tryCatch(suppressWarnings(socketConnection("127.0.0.1", port, open = "r+", timeout = 1)), error = function(e) NULL)
    if (!is.null(con)) { close(con); break }
    if (!srv$is_alive() || difftime(Sys.time(), t0, units = "secs") > 300) stop("the app did not start within 5 minutes")
    Sys.sleep(0.5)
  }

  tabs <- offline_tab_values(root)
  expect_gt(length(tabs), 10)

  args <- c(chromote::default_chrome_args(), "--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1")
  br <- chromote::Chromote$new(browser = chromote::Chrome$new(path = browser, args = args))
  on.exit(try(br$close(), silent = TRUE), add = TRUE)

  is_local <- function(u) grepl("^(https?|wss?)://(127\\.0\\.0\\.1|localhost|\\[::1\\])([:/]|$)", u) || grepl("^(data|blob|about):", u)
  external <- list(); failed <- list(); errors <- list(); opened <- character(); fonts <- NULL

  for (tab in tabs) {
    message("  loading tab: ", tab)
    b <- chromote::ChromoteSession$new(parent = br)
    b$Network$enable(); b$Runtime$enable(); b$Log$enable()
    b$Network$requestWillBeSent(callback_ = function(x) {
      u <- x$request$url
      if (!is_local(u)) external[[length(external) + 1]] <<- list(tab = tab, url = u,
        from = paste0(x$initiator$url %||% x$initiator$type %||% "?", ":", x$initiator$lineNumber %||% ""))
    })
    reqs <- list()
    b$Network$responseReceived(callback_ = function(x) {
      if (is_local(x$response$url) && x$response$status >= 400)
        failed[[length(failed) + 1]] <<- list(tab = tab, url = x$response$url, status = x$response$status)
    })
    b$Runtime$exceptionThrown(callback_ = function(x)
      errors[[length(errors) + 1]] <<- list(tab = tab, msg = x$exceptionDetails$exception$description %||% x$exceptionDetails$text))
    b$Runtime$consoleAPICalled(callback_ = function(x) if (identical(x$type, "error"))
      errors[[length(errors) + 1]] <<- list(tab = tab, msg = paste(vapply(x$args, function(a) as.character(a$value %||% a$description %||% ""), ""), collapse = " ")))
    b$Log$entryAdded(callback_ = function(x) if (identical(x$entry$level, "error") && !grepl("favicon", x$entry$url %||% ""))
      errors[[length(errors) + 1]] <<- list(tab = tab, msg = paste(x$entry$text, x$entry$url %||% "")))

    b$Page$navigate(sprintf("http://127.0.0.1:%d/?tab=%s", port, tab))
    for (i in 1:60) {
      ready <- b$Runtime$evaluate("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && !document.documentElement.classList.contains('shiny-busy'))")$result$value
      if (isTRUE(ready) && i > 4) break
      Sys.sleep(0.5)
    }
    for (i in 1:6) { b$Runtime$evaluate("1"); Sys.sleep(0.5) }
    active <- b$Runtime$evaluate("(document.querySelector('.navbar .nav-link.active, .navbar .dropdown-item.active') || {dataset:{}}).dataset.value || ''")$result$value
    opened[[tab]] <- active
    if (is.null(fonts)) {
      fonts <- b$Runtime$evaluate("(async () => { await document.fonts.ready; const o = {}; for (const f of ['Figtree','Bagel Fat One','JetBrains Mono']) { const r = await document.fonts.load('16px \"' + f + '\"'); o[f] = { check: document.fonts.check('16px \"' + f + '\"'), faces: r.length, loaded: r.filter(x => x.status === 'loaded').length }; } return JSON.stringify(o); })()",
                                  awaitPromise = TRUE, returnByValue = TRUE)$result$value
    }
    b$close()
  }

  df <- function(l) if (length(l)) do.call(rbind, lapply(l, as.data.frame)) else NULL
  fmt <- function(l, cols) paste(apply(df(l)[cols], 1, paste, collapse = "  "), collapse = "\n")
  message("\nTabs loaded: ", paste(tabs, collapse = ", "))
  message("Fonts (offline): ", fonts)
  expect_equal(unname(opened[tabs]), tabs, info = "each ?tab= link opened its own tab")
  expect_length(external, 0)
  if (length(external)) fail(paste0("Requests that left localhost:\n", fmt(external, c("tab", "url", "from"))))
  expect_length(failed, 0)
  if (length(failed)) fail(paste0("Local requests that failed:\n", fmt(failed, c("tab", "status", "url"))))
  expect_length(errors, 0)
  if (length(errors)) fail(paste0("Console errors:\n", fmt(errors, c("tab", "msg"))))

  fj <- jsonlite::fromJSON(fonts)
  for (f in names(fj)) expect_true(isTRUE(fj[[f]]$check) && fj[[f]]$loaded >= 1, info = paste("font", f, "did not load offline"))
})
