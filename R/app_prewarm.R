PREWARM_PRIORITY <- c("overview", "course", "console", "basics", "modellab", "diagnostics")

PREWARM_SKIP <- "^(analyst|askai|ask|teachback|playground|battle|agent)(-|$)|(^|-)(chat|llm|ask_?ai|ai_)"

prewarm_is_join <- function(search) {
  if (is.null(search) || length(search) != 1L || is.na(search) || !nzchar(search)) return(FALSE)
  q <- tryCatch(shiny::parseQueryString(search), error = function(e) list())
  "join" %in% names(q)
}

prewarm_skip <- function(ids) {
  ids <- unique(as.character(ids))
  ids <- ids[nzchar(ids) & !is.na(ids)]
  ids[!grepl(PREWARM_SKIP, ids, ignore.case = TRUE)]
}

prewarm_order <- function(ids, priority = PREWARM_PRIORITY) {
  ids <- unique(as.character(ids))
  mod <- sub("-.*$", "", ids)
  rank <- match(mod, priority)
  rank[is.na(rank)] <- length(priority) + 1L
  ids[order(rank, seq_along(ids))]
}

prewarm_batches <- function(ids, size = 4L) {
  ids <- as.character(ids)
  if (!length(ids)) return(list())
  unname(split(ids, ceiling(seq_along(ids) / max(1L, as.integer(size)))))
}

prewarm_runner <- function(apply_fn, after_flush, size = 4L, on_idle = function() NULL) {
  queue <- character(); done <- character(); failed <- character()
  running <- FALSE; stopped <- FALSE
  step <- function() {
    if (stopped) { running <<- FALSE; return(invisible()) }
    if (!length(queue)) { running <<- FALSE; on_idle(); return(invisible()) }
    batch <- utils::head(queue, size)
    queue <<- utils::tail(queue, -length(batch))
    for (id in batch) {
      ok <- tryCatch({ apply_fn(id); TRUE }, error = function(e) FALSE)
      if (ok) done <<- c(done, id) else failed <<- c(failed, id)
    }
    after_flush(step)
    invisible()
  }
  add <- function(ids) {
    new <- setdiff(prewarm_skip(ids), c(queue, done, failed))
    if (length(new)) queue <<- prewarm_order(c(queue, new))
    if (length(new) && !running && !stopped) { running <<- TRUE; step() }
    length(new)
  }
  list(add = add, stop = function() stopped <<- TRUE,
       state = function() list(queue = queue, done = done, failed = failed, running = running))
}

prewarm_server <- function(input, output, session, batch_size = 4L, auto_after = 3,
                           enabled = !identical(Sys.getenv("LAB_PREWARM"), "0"),
                           apply_fn = NULL, defer = NULL, search = NULL) {
  if (!isTRUE(enabled)) return(invisible(list(start = function() FALSE, state = function() NULL)))
  if (is.null(apply_fn)) apply_fn <- function(id) shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
  if (is.null(defer)) defer <- function(f) {
    session$onFlushed(function() {
      later::later(function() if (!isTRUE(session$isClosed())) f(), 0.05)
    }, once = TRUE)
  }
  st <- new.env(parent = emptyenv()); st$started <- FALSE; st$rounds <- 0L
  tick <- shiny::reactiveVal(0L); pending <- NULL

  runner <- prewarm_runner(apply_fn, after_flush = function(f) { pending <<- f; defer(function() tick(shiny::isolate(tick()) + 1L)) },
    size = batch_size, on_idle = function() {
      st$rounds <- st$rounds + 1L
      if (st$rounds < 3L) session$sendCustomMessage("prewarm-collect", list(round = st$rounds))
      else session$sendCustomMessage("prewarm-done", list(n = length(runner$state()$done)))
    })
  shiny::observeEvent(tick(), { f <- pending; pending <<- NULL; if (is.function(f)) f() }, ignoreInit = TRUE)
  session$onSessionEnded(function() runner$stop())

  start <- function() {
    if (st$started) return(invisible(FALSE))
    s <- if (is.function(search)) search() else shiny::isolate(session$clientData$url_search)
    if (prewarm_is_join(s)) return(invisible(FALSE))
    st$started <- TRUE
    session$sendCustomMessage("prewarm-collect", list(round = 0L))
    invisible(TRUE)
  }
  shiny::observeEvent(input$lab_entered, start(), ignoreInit = TRUE, ignoreNULL = TRUE)
  shiny::observeEvent(input$prewarm_ids, {
    if (!st$started) return()
    n <- runner$add(input$prewarm_ids)
    if (n == 0L && !isTRUE(runner$state()$running)) {
      st$rounds <- st$rounds + 1L
      if (st$rounds < 3L) session$sendCustomMessage("prewarm-collect", list(round = st$rounds))
      else session$sendCustomMessage("prewarm-done", list(n = length(runner$state()$done)))
    }
  }, ignoreNULL = TRUE)

  clock <- 0L
  shiny::observe({
    if (clock == 0L) { clock <<- 1L; shiny::invalidateLater(auto_after * 1000, session) }
    else if (clock == 1L) { clock <<- 2L; start() }
  })
  invisible(list(start = start, state = function() c(runner$state(), list(started = st$started))))
}

prewarm_head <- function(version = NULL) {
  htmltools::tags$script(src = if (is.null(version)) "prewarm.js" else sprintf("prewarm.js?v=%s", version), defer = NA)
}

app_fingerprint <- function(root = ".") {
  f <- c(list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE), file.path(root, "artifacts", "lab.rds"))
  f <- f[file.exists(f)]
  fi <- file.info(f)
  paste(substr(md5_text(paste(basename(f), fi$size, as.numeric(fi$mtime), collapse = "|")), 1, 16))
}
md5_text <- function(x) {
  tmp <- tempfile(); on.exit(unlink(tmp)); writeLines(x, tmp)
  unname(tools::md5sum(tmp))
}

.app_cache_env <- new.env(parent = emptyenv())
app_cache <- function(dir = "cache/render", max_size = 200e6) {
  key <- paste(normalizePath(dir, mustWork = FALSE), max_size)
  if (!is.null(.app_cache_env[[key]])) return(.app_cache_env[[key]])
  cache <- tryCatch({
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    probe <- file.path(dir, ".probe")
    if (!isTRUE(file.create(probe))) stop("not writable")
    unlink(probe)
    cc <- cachem::cache_disk(dir, max_size = max_size)
    stamp <- file.path(dir, ".fingerprint")
    fp <- app_fingerprint(dirname(dirname(normalizePath(dir))))
    if (!file.exists(stamp) || !identical(readLines(stamp, warn = FALSE)[1], fp)) { cc$reset(); writeLines(fp, stamp) }
    cc
  }, error = function(e) cachem::cache_mem(max_size = max_size), warning = function(w) cachem::cache_mem(max_size = max_size))
  .app_cache_env[[key]] <- cache
  cache
}

.lab_memo_env <- new.env(parent = emptyenv())
lab_memo <- function(name, lab, expr_fn, extra = "") {
  key <- paste(name, format(lab$created), nrow(lab$runs), nrow(lab$stable),
               round(sum(lab$stable$Response_Time), 3), extra)
  if (is.null(.lab_memo_env[[key]])) .lab_memo_env[[key]] <- expr_fn()
  .lab_memo_env[[key]]
}
