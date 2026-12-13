json_resp <- function(x, status = 200L) {
  httr2::response(status_code = status, headers = list(`content-type` = "application/json"),
                  body = charToRaw(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))))
}
html_resp <- function(html, status = 200L, headers = list()) {
  httr2::response(status_code = status, headers = c(list(`content-type` = "text/html; charset=utf-8"), headers), body = charToRaw(html))
}
no_network <- function(req) stop("unexpected network request to ", req$url)

local_workspace <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  ws <- file.path(d, "ws"); dir.create(ws)
  norm_path(ws)
}
ext_ctx <- function(ws) c(scenario_ctx(), list(workspace = ws))
call_tool <- function(name, args, ctx, tools = analyst_tools(lab)) run_tool(tools, name, args, ctx)

local_resolver <- function(map, env = parent.frame()) {
  withr::local_options(saturationlab.resolver = function(host) map[[host]] %||% character(), .local_envir = env)
}

test_that("the extended tools are registered and described", {
  skip_if_no_lab()
  tools <- analyst_tools(lab)
  new <- c("web_search", "fetch_page", "list_workspace", "read_workspace_file", "write_file", "export_csv",
           "build_report", "make_video", "fit_model")
  expect_true(all(new %in% names(tools)))
  expect_gte(length(tools), 21)
  for (nm in new) {
    expect_true(nzchar(tools[[nm]]$description), info = nm)
    expect_identical(tools[[nm]]$name, nm)
  }
  expect_true(jsonlite::validate(to_json(tool_definitions(tools))))
  expect_gte(llm_config()$max_turns, 12)
})

test_that("file names that escape the workspace are refused", {
  ws <- local_workspace()
  bad <- c("../x.md", "a/../../x.md", "..\\x.md", "C:/Windows/x.md", "C:x.md", "/etc/x.md", "\\\\server\\share\\x.md",
           "~/x.md", "a/./b.md", "a//b.md", "x.md:stream", "con.txt", "NUL.md", ".hidden.md", "a b/../../c.md",
           "x.exe", "x.bat", "x.ps1", "x.dll", "x.svg", "x", "x.", paste0(strrep("a", 160), ".md"), "a/b/c/d.md", "")
  for (n in bad) expect_false(ws_resolve(n, ws)$ok, info = n)
  expect_false(ws_resolve(NA_character_, ws)$ok)
  expect_false(ws_resolve(c("a.md", "b.md"), ws)$ok)
  good <- c("notes.md", "data.csv", "Report 1.html", "script.R", "a.json", "plot.png", "clip.mp4", "anim.gif", "sub/notes.txt", "UPPER.MD")
  for (n in good[good != "UPPER.MD"]) expect_true(ws_resolve(n, ws)$ok, info = n)
  expect_false(ws_resolve("UPPER.MD", ws)$ok)
  r <- ws_resolve("sub/notes.txt", ws)
  expect_true(path_inside(r$path, ws))
})

test_that("write_file stays inside the folder, never overwrites and respects the whitelist", {
  ws <- local_workspace()
  ctx <- ext_ctx(ws)
  skip_if_no_lab()
  w <- function(name, content = "hello") call_tool("write_file", list(name = name, content = content), ctx)
  r1 <- w("notes.md", "first"); r2 <- w("notes.md", "second"); r3 <- w("notes.md", "third")
  expect_equal(c(r1$output$file, r2$output$file, r3$output$file), c("notes.md", "notes-2.md", "notes-3.md"))
  expect_true(r2$output$renamed)
  expect_equal(readLines(file.path(ws, "notes.md"), warn = FALSE), "first")
  expect_equal(readLines(file.path(ws, "notes-2.md"), warn = FALSE), "second")
  for (n in c("../escape.md", "C:/escape.md", "/tmp/escape.md", "run.exe", "noext", "a/../../escape.txt")) {
    r <- w(n)
    expect_true(r$is_error, info = n)
    expect_match(r$output$error, "not allowed|leaves|Absolute|allowed|path|text files|file name", info = n)
  }
  expect_false(file.exists(file.path(dirname(ws), "escape.md")))
  expect_true(w("sub/inner.txt")$output$file == "sub/inner.txt")
  expect_true(w("pic.png")$is_error)
  expect_true(w("bad.json", "{not json")$is_error)
  expect_false(w("ok.json", '{"a": 1}')$is_error)
  big <- w("big.txt", strrep("x", 5 * 1024^2 + 10))
  expect_true(big$is_error); expect_match(big$output$error, "5 MB|limit")
  expect_false(file.exists(file.path(ws, "big.txt")))
  expect_false(any(grepl("delete|remove|shell|exec|run_code|system", names(analyst_tools(lab)), ignore.case = TRUE)))
})

test_that("read_workspace_file and list_workspace respect the folder", {
  skip_if_no_lab()
  ws <- local_workspace(); ctx <- ext_ctx(ws)
  call_tool("write_file", list(name = "a.md", content = "# Title\nbody"), ctx)
  writeLines("outside secret", file.path(dirname(ws), "secret.txt"))
  l <- call_tool("list_workspace", list(), ctx)$output
  expect_equal(l$n_files, 1); expect_equal(l$files[[1]]$name, "a.md")
  r <- call_tool("read_workspace_file", list(name = "a.md"), ctx)$output
  expect_match(r$content, "body")
  for (n in c("../secret.txt", "..\\secret.txt", file.path(dirname(ws), "secret.txt"), "missing.md")) {
    expect_true(call_tool("read_workspace_file", list(name = n), ctx)$is_error, info = n)
  }
  writeBin(as.raw(1:50), file.path(ws, "pic.png"))
  b <- call_tool("read_workspace_file", list(name = "pic.png"), ctx)$output
  expect_false(b$readable)
})

test_that("a junction or symlink leading outside the workspace is not followed", {
  ws <- local_workspace()
  out <- file.path(dirname(ws), "outside"); dir.create(out)
  writeLines("secret", file.path(out, "s.md"))
  link <- file.path(ws, "lnk")
  made <- if (.Platform$OS.type == "windows") {
    suppressWarnings(system2("cmd", c("/c", "mklink", "/J", shQuote(gsub("/", "\\\\", link)), shQuote(gsub("/", "\\\\", out))), stdout = FALSE, stderr = FALSE)) == 0
  } else isTRUE(suppressWarnings(file.symlink(out, link)))
  skip_if(!made || !dir.exists(link), "cannot create a link on this system")
  expect_false(ws_resolve("lnk/s.md", ws, must_exist = TRUE)$ok)
  expect_false(ws_resolve("lnk/new.md", ws)$ok)
  expect_false("lnk/s.md" %in% ws_list(ws)$name)
  unlink(link, recursive = FALSE, force = TRUE)
})

test_that("the workspace folder is remembered and refuses system folders", {
  d <- withr::local_tempdir()
  withr::local_options(saturationlab.config_dir = file.path(d, "cfg"), saturationlab.workspace = NULL, saturationlab.project_root = d)
  expect_equal(workspace_dir(), norm_path(file.path(d, "outputs")))
  target <- file.path(d, "my output")
  r <- workspace_set(target)
  expect_true(r$ok); expect_true(dir.exists(target))
  expect_equal(jsonlite::fromJSON(ws_config_path())$workspace, norm_path(target))
  expect_equal(workspace_dir(), norm_path(target))
  expect_false(workspace_set("C:/")$ok)
  expect_false(workspace_set("C:/Windows/System32")$ok)
  expect_false(workspace_set("")$ok)
  f <- file.path(d, "afile.txt"); writeLines("x", f)
  expect_false(workspace_set(f)$ok)
})

test_that("export_csv writes the lab's tables to the workspace", {
  skip_if_no_lab()
  ws <- local_workspace(); ctx <- ext_ctx(ws)
  for (what in c("scenario_predictions", "coefficients", "runs")) {
    r <- call_tool("export_csv", list(what = what), ctx)
    expect_false(r$is_error, info = what)
    d <- utils::read.csv(file.path(ws, r$output$file))
    expect_equal(nrow(d), r$output$rows)
    expect_gt(nrow(d), 2)
  }
  expect_equal(nrow(utils::read.csv(file.path(ws, "runs.csv"))), nrow(lab$runs))
  r2 <- call_tool("export_csv", list(what = "runs"), ctx)
  expect_equal(r2$output$file, "runs-2.csv")
  expect_true(call_tool("export_csv", list(what = "passwords"), ctx)$is_error)
  expect_true(call_tool("export_csv", list(what = "runs", name = "../x.csv"), ctx)$is_error)
})

test_that("fit_model refuses anything that is not a plain regression formula", {
  skip_if_no_lab()
  ws <- local_workspace(); ctx <- ext_ctx(ws)
  sentinel <- file.path(ws, "pwned.txt")
  bad <- c('Response_Time ~ system("echo hi > pwned.txt")', 'Response_Time ~ system("x")', "Response_Time ~ system('x')",
           "Response_Time ~ CPU_Usage + shell.exec(1)", "Response_Time ~ base::sqrt(CPU_Usage)",
           "Response_Time ~ eval(quote(CPU_Usage))", "Response_Time ~ file.remove('x')",
           "Response_Time ~ get('CPU_Usage')", "Response_Time ~ CPU_Usage[1]", "Response_Time ~ lab$runs$Packet_Rate",
           "Response_Time ~ unknown_column", "Response_Time ~ CPU_Usage^9", "Response_Time ~ poly(CPU_Usage, 40)",
           "Response_Time ~ CPU_Usage; 1", "Response_Time ~ (function() 1)()", "Response_Time ~ exp(CPU_Usage)",
           "Response_Time ~ log(CPU_Usage, base = 2)", "CPU_Usage", "~ CPU_Usage", "Response_Time ~ ", "Response_Time ~ CPU_Usage | Attack_Type",
           "Response_Time ~ I(CPU_Usage^2) + Sys.getenv('HOME')", "Response_Time ~ .", "Response_Time ~ 'a'", "system('x') ~ CPU_Usage",
           "Response_Time ~ CPU_Usage %in% Bandwidth", strrep("CPU_Usage + ", 40))
  for (f in bad) {
    r <- call_tool("fit_model", list(formula = f), ctx)
    expect_true(r$is_error, info = f)
    expect_false(is.null(r$output$error), info = f)
  }
  expect_false(file.exists(sentinel))
  expect_true(call_tool("fit_model", list(formula = 42), ctx)$is_error)
  expect_true(call_tool("fit_model", list(), ctx)$is_error)
})

test_that("fit_model accepts I(CPU_Usage^2) and reports the course's statistics", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  r <- call_tool("fit_model", list(formula = "Response_Time ~ CPU_Usage + I(CPU_Usage^2)"), ctx)
  expect_false(r$is_error, info = r$output$error)
  o <- r$output
  direct <- summary(stats::lm(Response_Time ~ CPU_Usage + I(CPU_Usage^2), lab$stable))
  expect_equal(o$r_squared, round(direct$r.squared, 3))
  expect_equal(o$adjusted_r_squared, round(direct$adj.r.squared, 3))
  expect_equal(o$residual_se, round(direct$sigma, 2))
  expect_equal(o$f_statistic, round(direct$fstatistic[["value"]], 2))
  expect_length(o$coefficients, 3)
  expect_setequal(names(o$coefficients[[2]]), c("term", "estimate", "se", "t", "p_value"))
  expect_equal(o$coefficients[[3]]$term, "I(CPU_Usage^2)")
  expect_equal(o$mlr_baseline$r_squared, round(summary(stats::lm(
    Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, lab$stable))$r.squared, 3))
  expect_lt(abs(o$comparison_with_mlr$adjusted_r_squared_difference - (o$adjusted_r_squared - o$mlr_baseline$adjusted_r_squared)), 0.0011)
  expect_true(jsonlite::validate(to_json(o)))
  for (f in c("Response_Time ~ poly(CPU_Usage, 2)", "log(Response_Time) ~ CPU_Usage + Attack_Type", "Response_Time ~ CPU_Usage * Active_Connections",
              "Response_Time ~ sqrt(Packet_Rate) + Bandwidth", "Response_Time ~ poly(CPU_Usage, 3, raw = TRUE) - 1")) {
    expect_false(call_tool("fit_model", list(formula = f), ctx)$is_error, info = f)
  }
  nested <- call_tool("fit_model", list(formula = "Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage + I(CPU_Usage^2)"), ctx)$output
  expect_false(is.null(nested$comparison_with_mlr$nested_f_test))
  expect_match(call_tool("fit_model", list(formula = "log(Response_Time) ~ CPU_Usage"), ctx)$output$comparison_with_mlr$reading, "transformed")
})

test_that("numbers from fit_model count as evidence in the verifier", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  r <- call_tool("fit_model", list(formula = "Response_Time ~ CPU_Usage + I(CPU_Usage^2)"), ctx)
  ev <- list(list(tool = "fit_model", input = list(formula = "Response_Time ~ CPU_Usage + I(CPU_Usage^2)"), output = r$output, is_error = FALSE))
  txt <- sprintf("R-squared is %s and the S.E. of the regression is %s ms, F = %s.", r$output$r_squared, r$output$residual_se, r$output$f_statistic)
  expect_true(verify_answer(txt, ev)$ok)
  expect_false(verify_answer("R-squared is 0.987 and the S.E. is 3.21 ms.", ev)$ok)
})

test_that("the SSRF guard refuses local, private, link-local and metadata addresses", {
  local_resolver(list(`public.test` = "93.184.216.34", `evil.test` = "10.1.2.3", `mixed.test` = c("93.184.216.34", "192.168.0.7"),
                      `meta.test` = "169.254.169.254", `v6.test` = "2606:2800:220:1:248:1893:25c8:1946", `v6local.test` = "fd12:3456::1",
                      `mapped.test` = "::ffff:127.0.0.1"))
  refused <- c("http://127.0.0.1/", "http://127.1.2.3:8080/x", "http://localhost/", "http://LOCALHOST:80/", "http://foo.localhost/",
               "http://169.254.169.254/latest/meta-data/", "http://metadata.google.internal/", "http://10.0.0.1/", "http://172.16.5.5/",
               "http://172.31.255.255/", "http://192.168.1.1/", "http://100.64.0.1/", "http://0.0.0.0/", "http://224.0.0.1/",
               "http://[::1]/", "http://[fe80::1]/", "http://[fd00::1]/", "http://[::ffff:10.0.0.1]/", "http://printer.local/",
               "http://evil.test/", "http://mixed.test/", "http://meta.test/", "http://v6local.test/", "http://mapped.test/",
               "ftp://public.test/", "file:///etc/passwd", "gopher://public.test/", "javascript:alert(1)", "data:text/html,hi",
               "http://user:pass@public.test/", "http://public.test:22/", "http://public.test:6379/", "http://nonexistent.test/",
               "not a url", "", "http://public.test/a b", "http:///nohost")
  for (u in refused) expect_false(ssrf_check(u)$ok, info = u)
  allowed <- c("http://public.test/", "https://public.test/path?q=1", "https://public.test:8443/x", "https://v6.test/")
  for (u in allowed) expect_true(ssrf_check(u)$ok, info = u)
  for (ip in c("8.8.8.8", "93.184.216.34", "172.32.0.1", "100.128.0.1")) expect_true(ip_is_public(ip), info = ip)
  for (ip in c("127.0.0.1", "10.2.3.4", "169.254.1.1", "172.20.0.1", "192.168.0.1", "100.100.0.1", "0.1.2.3", "255.255.255.255", "::1", "fc00::1", "fe80::5")) {
    expect_false(ip_is_public(ip), info = ip)
  }
})

test_that("fetch_page never makes a request for a refused address", {
  skip_if_no_lab()
  local_resolver(list(`public.test` = "93.184.216.34"))
  ctx <- ext_ctx(local_workspace())
  httr2::with_mocked_responses(no_network, {
    for (u in c("http://127.0.0.1:8080/admin", "http://localhost/", "http://169.254.169.254/latest/meta-data/iam/", "file:///C:/Windows/win.ini")) {
      r <- call_tool("fetch_page", list(url = u), ctx)
      expect_true(r$is_error || !is.null(r$output$error), info = u)
      expect_match(r$output$error, "refused|allowed|Only http|resolve|internal|Local", info = u)
    }
  })
})

test_that("fetch_page checks every redirect hop, strips markup and caps the text", {
  skip_if_no_lab()
  local_resolver(list(`public.test` = "93.184.216.34", `evil.test` = "10.1.2.3"))
  ctx <- ext_ctx(local_workspace())
  hops <- character()
  httr2::with_mocked_responses(function(req) {
    hops <<- c(hops, req$url)
    httr2::response(status_code = 302L, headers = list(location = "http://169.254.169.254/latest/meta-data/"), body = raw())
  }, {
    r <- call_tool("fetch_page", list(url = "https://public.test/redirect"), ctx)
    expect_true(r$is_error || !is.null(r$output$error))
    expect_match(r$output$error, "refused|private|metadata")
  })
  expect_equal(hops, "https://public.test/redirect")
  page <- paste0("<html><head><title>Hello &amp; welcome</title><style>p{color:red}</style><script>alert('x')</script></head><body>",
                 "<h1>Heading</h1><p>First &quot;para&quot; &#169; 2026.</p><ul><li>one</li><li>two</li></ul>", strrep("<p>filler text here</p>", 800), "</body></html>")
  seen <- character()
  httr2::with_mocked_responses(function(req) { seen <<- c(seen, req$url); html_resp(page) }, {
    r <- call_tool("fetch_page", list(url = "https://public.test/page"), ctx)
  })
  expect_false(r$is_error, info = r$output$error)
  o <- r$output
  expect_equal(o$title, "Hello & welcome")
  expect_match(o$text, "Heading"); expect_match(o$text, "First \"para\""); expect_match(o$text, "- one")
  expect_false(grepl("alert|color:red|<", o$text))
  expect_lte(nchar(o$text), 6000); expect_true(o$truncated)
  expect_equal(unlist(o$fetched_urls), "https://public.test/page")
  expect_equal(seen, "https://public.test/page")
  n <- 0
  httr2::with_mocked_responses(function(req) {
    n <<- n + 1
    if (n == 1) httr2::response(status_code = 301L, headers = list(location = "/final"), body = raw()) else html_resp("<p>done</p>")
  }, {
    r2 <- call_tool("fetch_page", list(url = "https://public.test/start"), ctx)
  })
  expect_equal(unlist(r2$output$fetched_urls), c("https://public.test/start", "https://public.test/final"))
  httr2::with_mocked_responses(function(req) httr2::response(status_code = 200L, headers = list(`content-type` = "application/pdf"), body = as.raw(1:10)), {
    expect_match(call_tool("fetch_page", list(url = "https://public.test/x.pdf"), ctx)$output$error, "Not a readable page")
  })
  httr2::with_mocked_responses(function(req) html_resp("nope", status = 404L), {
    expect_match(call_tool("fetch_page", list(url = "https://public.test/missing"), ctx)$output$error, "404")
  })
  big <- paste0("<p>", strrep("x", 3e6), "</p>")
  httr2::with_mocked_responses(function(req) html_resp(big), {
    rb <- call_tool("fetch_page", list(url = "https://public.test/big"), ctx)
  })
  expect_true(rb$output$truncated); expect_lte(rb$output$chars_total, 2e6 + 10)
})

test_that("html_to_text copes with large and broken markup", {
  expect_match(html_to_text("<p>a</p><p>b</p>"), "^a\\s+b$")
  expect_false(grepl("<b>|<script|alert", html_to_text("<div><b>broken</b> <script>alert(1)</script> text</div")))
  big <- paste(rep("<div><p>word &nbsp; &#x41; <b>bold</b></p></div>", 20000), collapse = "")
  expect_lt(system.time(t <- html_to_text(big))[["elapsed"]], 20)
  expect_match(t, "word A bold")
})

openalex_fixture <- function(n = 10) {
  list(results = lapply(seq_len(n), function(i) list(
    id = paste0("https://openalex.org/W", i), title = paste("Paper", i, "on DDoS detection"), publication_year = 2020 + i %% 5,
    doi = paste0("https://doi.org/10.1000/test.", i), cited_by_count = 10 * i,
    primary_location = list(source = list(display_name = "Journal of Tests")),
    abstract_inverted_index = list(Regression = list(0), detects = list(1), floods = list(2, 5), early = list(3), and = list(4), cheaply = list(6)))))
}

test_that("web_search papers uses OpenAlex, rebuilds abstracts and caps results at 8", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  urls <- character()
  httr2::with_mocked_responses(function(req) { urls <<- c(urls, req$url); json_resp(openalex_fixture(10)) }, {
    r <- call_tool("web_search", list(query = "DDoS detection regression", kind = "papers", since_year = 2020), ctx)
  })
  expect_false(r$is_error, info = r$output$error)
  o <- r$output
  expect_equal(o$source, "OpenAlex"); expect_lte(o$n_results, 8); expect_equal(length(o$results), o$n_results)
  p <- o$results[[1]]
  expect_equal(p$abstract, "Regression detects floods early and floods cheaply")
  expect_setequal(names(p), c("title", "year", "venue", "doi_or_url", "cited_by", "abstract"))
  expect_equal(p$venue, "Journal of Tests"); expect_match(p$doi_or_url, "^https://doi.org/")
  expect_match(urls, "^https://api.openalex.org/works\\?search=DDoS%20detection%20regression&per_page=8")
  expect_match(urls, "from_publication_date:2020-01-01", fixed = TRUE)
  expect_equal(unlist(o$fetched_urls), urls)
  expect_true(jsonlite::validate(to_json(o)))
})

test_that("web_search papers falls back to Crossref when OpenAlex fails", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  seen <- character()
  crossref <- list(message = list(items = list(list(
    title = list("A Crossref paper"), issued = list(`date-parts` = list(list(2023))), `container-title` = list("IEEE Test"),
    DOI = "10.1/abc", `is-referenced-by-count` = 7, abstract = "<jats:p>Short &amp; sweet.</jats:p>"))))
  httr2::with_mocked_responses(function(req) {
    seen <<- c(seen, req$url)
    if (grepl("openalex", req$url)) json_resp(list(error = "down"), status = 503L) else json_resp(crossref)
  }, {
    r <- call_tool("web_search", list(query = "ddos regression", kind = "papers"), ctx)
  })
  expect_false(r$is_error, info = r$output$error)
  expect_equal(r$output$source, "Crossref")
  p <- r$output$results[[1]]
  expect_equal(c(p$title, p$year, p$venue, p$doi_or_url, p$cited_by), c("A Crossref paper", "2023", "IEEE Test", "https://doi.org/10.1/abc", "7"))
  expect_equal(p$abstract, "Short & sweet.")
  expect_length(r$output$notes, 1)
  expect_true(any(grepl("openalex", seen)) && any(grepl("crossref", seen)))
  httr2::with_mocked_responses(function(req) json_resp(list(), status = 500L), {
    expect_match(call_tool("web_search", list(query = "ddos", kind = "papers"), ctx)$output$error, "No paper search service")
  })
})

test_that("web_search web falls back to DuckDuckGo and Wikipedia without a gateway", {
  skip_if_no_lab()
  withr::local_envvar(LAB_LLM_BASE_URL = NA, LAB_LLM_API_KEY = NA, LAB_LLM_MODEL = NA)
  ctx <- ext_ctx(local_workspace())
  ddg <- paste0('<html><body><div class="result"><h2 class="result__title"><a rel="nofollow" class="result__a" href="//duckduckgo.com/l/?uddg=',
                utils::URLencode("https://example.org/ddos-guide?a=1&b=2", reserved = TRUE), '&amp;rut=abc">DDoS <b>guide</b> &amp; basics</a></h2>',
                '<a class="result__snippet" href="//x">How to <b>detect</b> floods &quot;early&quot;.</a></div>',
                '<div class="result"><a class="result__a" href="https://ads.example.com/y.js?ad_provider=1">Ad</a></div>',
                '<div class="result"><a class="result__a" href="//duckduckgo.com/l/?uddg=', utils::URLencode("https://example.net/second", reserved = TRUE),
                '">Second result</a><a class="result__snippet" href="#">Another snippet</a></div></body></html>')
  wiki <- list(query = list(search = list(list(title = "Denial-of-service attack", snippet = "A <span class=\"x\">DoS</span> attack is..."))))
  seen <- character()
  httr2::with_mocked_responses(function(req) {
    seen <<- c(seen, req$url)
    if (grepl("duckduckgo", req$url)) html_resp(ddg) else json_resp(wiki)
  }, {
    r <- call_tool("web_search", list(query = "ddos attack basics"), ctx)
  })
  expect_false(r$is_error, info = r$output$error)
  o <- r$output
  expect_lte(o$n_results, 8)
  urls <- vapply(o$results, function(z) z$url, "")
  expect_true("https://example.org/ddos-guide?a=1&b=2" %in% urls)
  expect_true("https://en.wikipedia.org/wiki/Denial-of-service_attack" %in% urls)
  expect_false(any(grepl("duckduckgo|ads.example", urls)))
  first <- o$results[[1]]
  expect_equal(first$title, "DDoS guide & basics"); expect_equal(first$snippet, "How to detect floods \"early\".")
  wk <- o$results[[length(o$results)]]
  expect_equal(wk$snippet, "A DoS attack is...")
  expect_true(any(grepl("^https://html.duckduckgo.com/html/\\?q=ddos%20attack%20basics$", seen)))
  expect_true(any(grepl("^https://en.wikipedia.org/w/api.php\\?action=query&list=search&format=json", seen)))
  expect_setequal(unlist(o$fetched_urls), seen)
  httr2::with_mocked_responses(function(req) if (grepl("duckduckgo", req$url)) html_resp("<html>anomaly</html>", status = 202L) else json_resp(wiki), {
    r2 <- call_tool("web_search", list(query = "ddos attack basics"), ctx)
  })
  expect_equal(r2$output$n_results, 1)
})

test_that("web_search uses the gateway's native search when it works, and sends only the query", {
  skip_if_no_lab()
  key <- "sk-test-NOT-A-REAL-KEY-98765"
  withr::local_envvar(LAB_LLM_BASE_URL = "https://gw.example.test/v1", LAB_LLM_API_KEY = key, LAB_LLM_MODEL = "test-model", LAB_NATIVE_SEARCH = NA)
  withr::local_options(saturationlab.native_search = TRUE)
  rm(list = ls(.web_state), envir = .web_state); withr::defer(rm(list = ls(.web_state), envir = .web_state))
  ctx <- ext_ctx(local_workspace())
  bodies <- list(); auth <- character(); n_ddg <- 0
  native <- list(output = list(list(type = "web_search_call"), list(type = "message", content = list(list(
    type = "output_text", text = "DDoS floods overwhelm servers.", annotations = list(
      list(type = "url_citation", url = "https://example.org/a", title = "Source A"),
      list(type = "url_citation", url = "https://example.org/a", title = "Source A again"),
      list(type = "url_citation", url = "https://example.org/b", title = "Source B")))))))
  httr2::with_mocked_responses(function(req) {
    if (grepl("duckduckgo|wikipedia", req$url)) n_ddg <<- n_ddg + 1
    bodies[[length(bodies) + 1]] <<- { d <- req$body$data; if (is.raw(d)) rawToChar(d) else paste(as.character(d), collapse = "") }
    json_resp(native)
  }, {
    r <- call_tool("web_search", list(query = "what is a slowloris attack"), ctx)
  })
  expect_false(r$is_error, info = r$output$error)
  expect_equal(n_ddg, 0)
  expect_match(r$output$source, "gw.example.test")
  expect_equal(vapply(r$output$results, function(z) z$url, ""), c("https://example.org/a", "https://example.org/b"))
  expect_equal(unlist(r$output$fetched_urls), "https://gw.example.test/v1/responses")
  expect_match(bodies[[1]], "slowloris"); expect_match(bodies[[1]], '"type":"web_search"', fixed = TRUE)
  expect_false(grepl("Packet_Rate|Response_Time|12000|scenario", bodies[[1]]))
  expect_false(grepl(key, to_json(r$output), fixed = TRUE))
  rm(list = ls(.web_state), envir = .web_state)
  calls <- character()
  httr2::with_mocked_responses(function(req) {
    calls <<- c(calls, req$url)
    if (grepl("gw.example.test", req$url)) json_resp(list(error = list(message = "not found")), status = 404L)
    else if (grepl("duckduckgo", req$url)) html_resp('<a class="result__a" href="https://example.org/z">Z</a>') else json_resp(list(query = list(search = list())))
  }, {
    r2 <- call_tool("web_search", list(query = "ddos"), ctx)
    r3 <- call_tool("web_search", list(query = "ddos again"), ctx)
  })
  expect_equal(r2$output$results[[1]]$url, "https://example.org/z")
  expect_equal(sum(grepl("gw.example.test", calls)), 1)
  expect_false(.web_state$native)
})

test_that("web_search refuses queries that look like data and bad arguments", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  httr2::with_mocked_responses(no_network, {
    expect_true(call_tool("web_search", list(query = "12000.5, 70.2, 20.7, 85.1, 100.3"), ctx)$is_error)
    expect_true(call_tool("web_search", list(query = paste(rep("1,2", 12), collapse = ",")), ctx)$is_error)
    expect_true(call_tool("web_search", list(query = ""), ctx)$is_error)
    expect_true(call_tool("web_search", list(query = strrep("a", 400)), ctx)$is_error)
    expect_true(call_tool("web_search", list(query = "ok", kind = "images"), ctx)$is_error)
    expect_true(call_tool("web_search", list(), ctx)$is_error)
  })
})

test_that("build_report writes a self-contained HTML file with charts and key numbers", {
  skip_if_no_lab()
  ws <- local_workspace(); ctx <- ext_ctx(ws)
  secs <- list(
    list(heading = "Summary", body = "The **MLR** explains most variance.\n\n- one\n- two\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\nSee [OpenAlex](https://openalex.org/W1).\n\n<script>alert('xss')</script> ![x](http://evil.test/p.png)",
         chart = "response_vs_cpu"),
    list(heading = "Coefficients", body = "Standardised effects.", chart = "coefficients"))
  r <- call_tool("build_report", list(title = "MLR model <report> for Dr. Maha", sections = secs), ctx)
  expect_false(r$is_error, info = r$output$error)
  o <- r$output
  expect_match(o$file, "\\.html$"); expect_equal(o$charts, 2); expect_equal(o$sections, 2)
  expect_equal(o$key_numbers$dataset$total_runs, nrow(lab$runs))
  path <- file.path(ws, o$file)
  expect_true(file.exists(path)); expect_lt(file.size(path), 5 * 1024^2)
  h <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(h, "^<!doctype html>"); expect_match(h, "<style>"); expect_match(h, "--ink:")
  expect_equal(lengths(regmatches(h, gregexpr("data:image/png;base64,", h, fixed = TRUE))), 2)
  expect_false(grepl("<script", h)); expect_false(grepl("<img[^>]*evil.test", h)); expect_false(grepl("http://evil.test/p.png\"", h, fixed = TRUE))
  expect_match(h, "&lt;script&gt;alert|&lt;script>alert")
  expect_match(h, "MLR model &lt;report&gt; for Dr. Maha")
  expect_match(h, "<strong>MLR</strong>"); expect_match(h, "<table>|<table ")
  expect_match(h, "OpenAlex \\(https://openalex.org/W1\\)")
  expect_match(h, sprintf("%d</b>", nrow(lab$runs))); expect_match(h, "Key numbers")
  b64 <- regmatches(h, regexpr("(?<=data:image/png;base64,)[A-Za-z0-9+/=]+", h, perl = TRUE))
  expect_equal(as.integer(base64enc::base64decode(b64)[1:4]), c(0x89, 0x50, 0x4E, 0x47))
  r2 <- call_tool("build_report", list(title = "MLR model <report> for Dr. Maha", sections = list(list(heading = "x", body = "y")), include_key_numbers = FALSE), ctx)
  expect_match(r2$output$file, "-2\\.html$"); expect_true(file.exists(path))
  expect_false(grepl("Key numbers", paste(readLines(file.path(ws, r2$output$file), warn = FALSE), collapse = "")))
  expect_true(call_tool("build_report", list(title = "t", sections = list()), ctx)$is_error)
  expect_true(call_tool("build_report", list(title = "t", sections = list(list(heading = "h", body = "b", chart = "pie"))), ctx)$is_error)
  expect_true(call_tool("build_report", list(title = "", sections = secs), ctx)$is_error)
})

test_that("every report chart renders", {
  skip_if_no_lab()
  ctx <- scenario_ctx()
  for (k in REPORT_CHARTS) {
    f <- tempfile(fileext = ".png")
    expect_no_error(render_png(chart_plot(k, lab, ctx), f, width = 600, height = 340))
    expect_gt(file.size(f), 2000)
  }
})

test_that("make_video renders an MP4 with ffmpeg and cleans up its frames", {
  skip_if_no_lab()
  ffmpeg <- find_ffmpeg()
  skip_if(!nzchar(ffmpeg), "ffmpeg is not installed")
  ws <- local_workspace(); ctx <- ext_ctx(ws)
  before <- list.files(tempdir(), pattern = "^frames_")
  r <- call_tool("make_video", list(kind = "replay", attack = "get_flood", seconds = 6), ctx)
  expect_false(r$is_error, info = r$output$error)
  expect_equal(r$output$file, "replay-get-flood.mp4")
  p <- file.path(ws, r$output$file)
  expect_true(file.exists(p)); expect_gt(file.size(p), 5000); expect_lt(file.size(p), 5 * 1024^2)
  expect_equal(rawToChar(readBin(p, "raw", 12)[5:8]), "ftyp")
  expect_equal(r$output$resolution, "1280x720"); expect_equal(r$output$fps, 30)
  info <- processx::run(file.path(dirname(ffmpeg), "ffprobe.exe"), c("-v", "error", "-select_streams", "v:0", "-show_entries",
                                                                      "stream=width,height,r_frame_rate,codec_name,pix_fmt", "-of", "csv=p=0", p),
                        error_on_status = FALSE)
  if (info$status == 0) expect_match(trimws(info$stdout), "h264,1280,720,yuv420p,30/1")
  expect_equal(list.files(tempdir(), pattern = "^frames_"), before)
  r2 <- call_tool("make_video", list(kind = "knee", seconds = 6), ctx)
  expect_false(r2$is_error, info = r2$output$error)
  expect_equal(r2$output$file, "knee-fit.mp4"); expect_gt(file.size(file.path(ws, "knee-fit.mp4")), 5000)
  r3 <- call_tool("make_video", list(kind = "knee", seconds = 6), ctx)
  expect_equal(r3$output$file, "knee-fit-2.mp4")
})

test_that("make_video validates its arguments and reports a missing ffmpeg", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  expect_true(call_tool("make_video", list(kind = "movie"), ctx)$is_error)
  expect_true(call_tool("make_video", list(kind = "replay", attack = "slowloris"), ctx)$is_error)
  expect_true(call_tool("make_video", list(seconds = 600), ctx)$is_error)
  withr::local_options(saturationlab.ffmpeg = "")
  r <- call_tool("make_video", list(kind = "replay"), ctx)
  expect_true(r$is_error); expect_match(r$output$error, "ffmpeg was not found")
})

test_that("the agent loop calls fit_model, traces it, and the verifier accepts its numbers", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  tool_use <- function(id, name, input) list(type = "tool_use", id = id, name = name, input = input)
  resp <- function(content, stop = "end_turn") list(model = "mock", stop_reason = stop, content = content, usage = list(input_tokens = 1, output_tokens = 1))
  mt <- mock_transport(list(
    resp(list(list(type = "text", text = "Fitting it."), tool_use("toolu_1", "fit_model", list(formula = "Response_Time ~ CPU_Usage + I(CPU_Usage^2)"))), "tool_use"),
    function(body) {
      tr <- body$messages[[length(body$messages)]]$content[[1]]
      expect_equal(tr$type, "tool_result"); expect_false(tr$is_error)
      out <- jsonlite::fromJSON(tr$content)
      expect_true("fit_model" %in% vapply(body$tools, function(t) t$name, ""))
      resp(list(list(type = "text", text = sprintf("The quadratic model has R-squared **%s** (adjusted %s) against **%s** for the MLR.",
                                                   out$r_squared, out$adjusted_r_squared, out$mlr_baseline$r_squared))))
    }))
  events <- list(); evs <- character()
  r <- run_agent("Fit Response_Time ~ CPU_Usage + I(CPU_Usage^2) and compare with the MLR", ctx, lab, transport = mt,
                 on_event = function(t, d) evs <<- c(evs, paste(t, d)), on_trace = function(e) events[[length(events) + 1]] <<- e)
  expect_equal(r$evidence[[1]]$tool, "fit_model")
  expect_false(r$evidence[[1]]$is_error)
  expect_true(r$verification$ok); expect_gte(r$verification$total, 3)
  expect_equal(evs, "tool fit_model")
  expect_equal(vapply(events, function(e) e$phase, ""), c("start", "done"))
  expect_equal(events[[1]]$tool, "fit_model"); expect_equal(events[[1]]$id, "toolu_1")
  expect_false(events[[2]]$is_error); expect_equal(events[[2]]$output$formula, "Response_Time ~ CPU_Usage + I(CPU_Usage^2)")
  mt2 <- mock_transport(list(
    resp(list(tool_use("toolu_2", "fit_model", list(formula = 'Response_Time ~ system("x")'))), "tool_use"),
    function(body) {
      tr <- body$messages[[length(body$messages)]]$content[[1]]
      expect_true(tr$is_error); expect_match(tr$content, "not allowed")
      resp(list(list(type = "text", text = "That formula is not allowed, so I did not fit it.")))
    }))
  r2 <- run_agent("fit it", ctx, lab, transport = mt2)
  expect_true(r2$evidence[[1]]$is_error)
})

test_that("a tool-using answer survives 12 tool turns", {
  skip_if_no_lab()
  ctx <- ext_ctx(local_workspace())
  n <- 0
  repeat_call <- function(body) {
    n <<- n + 1
    if (n <= 11) list(model = "mock", stop_reason = "tool_use", usage = list(), content = list(list(type = "tool_use", id = paste0("t", n), name = "list_workspace", input = structure(list(), names = character()))))
    else list(model = "mock", stop_reason = "end_turn", usage = list(), content = list(list(type = "text", text = "Done.")))
  }
  r <- run_agent("list files", ctx, lab, transport = repeat_call)
  expect_equal(r$text, "Done."); expect_length(r$evidence, 11)
})

test_that("tool summaries and short arguments for the trace are compact and safe", {
  expect_equal(short_args(list()), "console values")
  expect_match(short_args(list(name = "a.md", content = strrep("x", 5000))), "content=5,000 chars")
  expect_lte(nchar(short_args(list(query = strrep("word ", 100)))), 110)
  expect_match(short_args(list(sections = list(1, 2, 3))), "3 items")
  expect_match(tool_summary("write_file", list(file = "a-2.md", renamed = TRUE)), "saved a-2.md \\(name was taken\\)")
  expect_match(tool_summary("web_search", list(n_results = 3, source = "OpenAlex")), "3 results from OpenAlex")
  expect_match(tool_summary("fit_model", list(error = "bad"), TRUE), "bad")
  expect_equal(trace_urls(list(fetched_urls = list("https://a", "https://a", "https://b"))), c("https://a", "https://b"))
  html <- as.character(trace_block(list(list(tool = "fetch_page", input = list(url = "https://example.org/<b>"), output = list(fetched_urls = list("https://example.org/x"), title = "T"), is_error = FALSE))))
  expect_match(html, "ag-step done"); expect_match(html, "https://example.org/x"); expect_false(grepl("<b>\"", html, fixed = TRUE))
})

test_that("the workspace panel previews files and refuses names outside the folder", {
  ws <- local_workspace()
  writeLines(c("a,b", "1,2", "3,4"), file.path(ws, "t.csv"))
  writeLines("# Hi\n\n<script>x</script>", file.path(ws, "n.md"))
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1, 2, 3)), file.path(ws, "p.png"))
  expect_match(as.character(workspace_preview("t.csv", ws)), "<table")
  m <- as.character(workspace_preview("n.md", ws)); expect_match(m, "<h1>Hi</h1>"); expect_false(grepl("<script>", m, fixed = TRUE))
  expect_match(as.character(workspace_preview("p.png", ws)), "data:image/png;base64,")
  expect_match(as.character(workspace_preview("../x.md", ws)), "not allowed|Absolute|leaves|'\\.\\.'")
  expect_match(as.character(workspace_preview("missing.md", ws)), "No file named")
})
