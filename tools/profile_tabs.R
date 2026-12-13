args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[[1]] else "startup"
flags <- args[-1]
root <- normalizePath(if (file.exists("app.R")) "." else file.path(dirname(sys.frame(1)$ofile %||% "."), ".."))
setwd(root)
rscript <- file.path(R.home("bin"), "Rscript.exe")
label <- Sys.getenv("PROFILE_LABEL", "run")

profile_startup <- function() {
  tm <- function(expr) unname(system.time(expr)[["elapsed"]])
  res <- list()
  res$load_packages <- tm({
    suppressPackageStartupMessages({ library(shiny); library(bslib); library(plotly); library(DT) })
    for (pkg in c("mgcv", "glmnet", "quantreg", "minpack.lm", "ranger")) loadNamespace(pkg)
  })
  rfiles <- sort(list.files("R", pattern = "\\.R$", full.names = TRUE))
  per_file <- vapply(rfiles, function(f) tm(source(f, local = FALSE)), 0)
  res$source_R <- sum(per_file)
  res$readRDS_lab <- tm(lab <<- readRDS("artifacts/lab.rds"))
  res$build_ui <- tm({
    assign("asset_url", function(f) f, envir = globalenv())
    app <- parse("app.R"); ui_expr <- NULL
    for (e in app) if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("ui"))) ui_expr <- e
    if (!is.null(ui_expr)) eval(ui_expr, globalenv())
  })
  inits <- list()
  srv <- function(input, output, session) {
    mods <- c("console", "overview", "analyst", "live", "modellab", "classical", "diagnostics", "drivers",
              "littles", "data", "basics", "selection", "logistic", "course", "study", "defend", "arcade",
              "battle", "repro", "research")
    console <- NULL
    for (m in mods) {
      f <- get(paste0(m, "_server"), mode = "function")
      a <- names(formals(f))
      t <- system.time(r <- tryCatch({
        if (m == "console") { console <<- f(m, lab) }
        else if (m == "overview") f(m, lab, console)
        else if (m == "analyst") f(m, lab, console)
        else if (length(a) >= 2) f(m, lab) else f(m)
      }, error = function(e) e))[["elapsed"]]
      inits[[m]] <<- if (inherits(r, "error")) NA_real_ else unname(t)
    }
  }
  try(shiny::testServer(srv, {}), silent = TRUE)
  res$module_init <- sum(unlist(inits), na.rm = TRUE)
  list(phases = unlist(res), per_file = sort(per_file, decreasing = TRUE), modules = sort(unlist(inits), decreasing = TRUE))
}

if (mode == "startup") {
  r <- profile_startup()
  cat("\nSTART-UP PHASES (seconds)\n"); print(round(r$phases, 2)); cat(sprintf("TOTAL %.2f\n", sum(r$phases)))
  cat("\nSLOWEST R/ FILES (source)\n"); print(round(head(r$per_file, 8), 2))
  cat("\nMODULE SERVER INIT\n"); print(round(head(r$modules, 10), 3))
  quit(status = 0)
}

stopifnot(mode == "tabs")
port <- if (length(flags) && grepl("^[0-9]+$", flags[[1]])) as.integer(flags[[1]]) else 4560L
Sys.setenv(CHROMOTE_CHROME = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")
options(chromote.timeout = 180)
if ("cold" %in% flags) unlink("cache/render", recursive = TRUE)

attach <- nzchar(Sys.getenv("PROFILE_ATTACH"))
srv <- if (attach) NULL else processx::process$new(rscript, c("-e", sprintf("shiny::runApp('.', port=%d, host='127.0.0.1', launch.browser=FALSE)", port)),
                             stdout = file.path(tempdir(), "profile_srv.out"), stderr = file.path(tempdir(), "profile_srv.err"))
on.exit(if (!is.null(srv)) try(srv$kill(), silent = TRUE), add = TRUE)
t_srv <- Sys.time()
repeat {
  ok <- tryCatch({ con <- socketConnection("127.0.0.1", port, open = "r+", timeout = 1); close(con); TRUE }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) break
  if (!is.null(srv) && !srv$is_alive()) stop("app died: ", paste(readLines(file.path(tempdir(), "profile_srv.err")), collapse = "\n"))
  if (difftime(Sys.time(), t_srv, units = "secs") > 180) stop("app did not start")
  Sys.sleep(0.5)
}
server_up <- as.numeric(difftime(Sys.time(), t_srv, units = "secs"))
cat(sprintf("server listening after %.1f s\n", server_up))

library(chromote)
b <- ChromoteSession$new()
on.exit(try(b$close(), silent = TRUE), add = TRUE)

hook <- "
window.__ev = []; window.__t0 = performance.now();
(function wait(){
  if (!window.jQuery) return setTimeout(wait, 20);
  var $ = window.jQuery;
  $(document).on('shiny:value', function(e){ window.__ev.push({id:e.name, t:performance.now(), k:'value'}); });
  $(document).on('shiny:error', function(e){ window.__ev.push({id:e.name, t:performance.now(), k:'error', msg:String(e.error && e.error.message || '')}); });
})();
window.__settle = function(quiet, maxms){
  return new Promise(function(res){
    var t0 = performance.now(), last = performance.now();
    (function tick(){
      var busy = document.documentElement.classList.contains('shiny-busy') || document.querySelector('.recalculating');
      var now = performance.now();
      if (busy || !window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()) last = now;
      if (now - last > quiet) return res('settled');
      if (now - t0 > maxms) return res('timeout');
      setTimeout(tick, 30);
    })();
  });
};
window.__openTab = async function(v){
  window.__ev = []; var t0 = performance.now();
  var a = document.querySelector('a[data-value=\"' + v + '\"]');
  if (!a) return JSON.stringify({err:'no tab link'});
  a.click();
  await new Promise(function(r){ setTimeout(r, 60); });
  var st = await window.__settle(350, 90000);
  var pane = document.querySelector('.tab-pane.active[data-value=\"' + v + '\"]');
  var outs = pane ? Array.from(pane.querySelectorAll('.shiny-bound-output')) : [];
  var empty = [], errs = [];
  outs.forEach(function(o){
    if (o.classList.contains('shiny-output-error') || o.querySelector('.shiny-output-error')) errs.push(o.id);
    else if (!o.innerHTML.trim() && !o.classList.contains('shiny-html-output')) empty.push(o.id);
    else if (!o.innerHTML.trim()) empty.push(o.id);
  });
  var ev = window.__ev.map(function(e){ return {id:e.id, ms:Math.round(e.t - t0), k:e.k, msg:e.msg}; });
  var evt = ev.length ? Math.max.apply(null, ev.map(function(e){return e.ms;})) : 0;
  return JSON.stringify({status:st, n_out:outs.length, empty:empty, errors:errs, ev:ev, last_ms:evt, total_ms:Math.round(performance.now()-t0)});
};
"
invisible(b$Page$addScriptToEvaluateOnNewDocument(source = hook))
pid <- if (!is.null(srv)) srv$get_pid() else suppressWarnings(as.integer(Sys.getenv("PROFILE_PID", NA)))
cpu <- function() if (is.na(pid)) NA_real_ else tryCatch({ s <- ps::ps_cpu_times(ps::ps_handle(pid)); unname(s[["user"]] + s[["system"]]) }, error = function(e) NA_real_)
ev <- function(js, timeout = 170) {
  r <- b$Runtime$evaluate(js, awaitPromise = TRUE, returnByValue = TRUE, timeout_ = timeout)
  r$result$value
}
t_nav <- Sys.time()
invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d/", port), timeout_ = 175))
invisible(b$Page$loadEventFired(timeout_ = 170))
invisible(ev("window.__settle(400, 120000)"))
first_idle <- as.numeric(difftime(Sys.time(), t_nav, units = "secs"))
cat(sprintf("home usable (connected and idle) after %.1f s\n", first_idle))
if ("prewarm" %in% flags) {
  t_w <- Sys.time()
  ev("new Promise(function(r){ var n=0; (function p(){ var done = window.__prewarm_done === true; if (done || n++ > 1200) return r(done); setTimeout(p, 250); })(); })", 400)
  cat(sprintf("prewarm finished after %.1f s of dwell\n", as.numeric(difftime(Sys.time(), t_w, units = "secs"))))
}

tabs <- unlist(ev("Promise.resolve(JSON.stringify(Array.from(document.querySelectorAll('a.nav-link[data-bs-toggle=\"tab\"][data-value], a.dropdown-item[data-bs-toggle=\"tab\"][data-value]')).map(function(a){return a.getAttribute('data-value');}).filter(function(v,i,s){return s.indexOf(v)===i;})))"))
tabs <- jsonlite::fromJSON(tabs)
rows <- list(); outs <- list()
for (v in tabs) {
  c0 <- cpu()
  r <- jsonlite::fromJSON(ev(sprintf("window.__openTab('%s')", v)), simplifyVector = FALSE)
  c1 <- cpu()
  if (!is.null(r$err)) { cat(sprintf("%-12s %s\n", v, r$err)); next }
  rows[[v]] <- data.frame(tab = v, outputs_new = length(r$ev), bound = r$n_out, until_last_value_ms = r$last_ms,
                          until_idle_ms = r$total_ms, server_cpu_s = round(c1 - c0, 2), status = r$status,
                          empty = paste(unlist(r$empty), collapse = " "), errors = paste(unlist(r$errors), collapse = " "))
  for (e in r$ev) outs[[length(outs) + 1]] <- data.frame(tab = v, output = e$id, ms = e$ms, kind = e$k)
  cat(sprintf("%-12s %6d ms  (%d new outputs)  %s\n", v, r$last_ms, length(r$ev), if (length(r$empty) || length(r$errors)) "EMPTY/ERR" else ""))
}
tab_df <- do.call(rbind, rows); out_df <- if (length(outs)) do.call(rbind, outs) else data.frame()
dir.create("outputs", showWarnings = FALSE)
write.csv(tab_df, file.path("outputs", sprintf("profile_%s_tabs.csv", label)), row.names = FALSE)
write.csv(out_df, file.path("outputs", sprintf("profile_%s_outputs.csv", label)), row.names = FALSE)
cat("\nPER TAB\n"); print(tab_df[order(-tab_df$until_last_value_ms), ], row.names = FALSE)
if (nrow(out_df)) { cat("\nSLOWEST OUTPUTS (ms after tab click)\n"); print(head(out_df[order(-out_df$ms), ], 25), row.names = FALSE) }
cat(sprintf("\nstart-up: server listening %.1f s, home idle %.1f s after navigation\n", server_up, first_idle))
