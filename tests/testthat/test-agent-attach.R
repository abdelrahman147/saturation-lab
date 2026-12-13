mk_pdf <- function(text = "Saturation lab page one", pages = 2) {
  f <- withr::local_tempfile(fileext = ".pdf", .local_envir = parent.frame())
  grDevices::pdf(f, width = 6, height = 4)
  for (i in seq_len(pages)) { graphics::plot.new(); graphics::text(0.5, 0.5, paste(text, i)) }
  grDevices::dev.off()
  f
}
mk_png <- function() {
  f <- withr::local_tempfile(fileext = ".png", .local_envir = parent.frame())
  grDevices::png(f, 240, 160); graphics::par(mar = c(1, 1, 1, 1)); graphics::plot.new(); grDevices::dev.off()
  f
}
mk_docx <- function() {
  skip_if_not_installed("zip")
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "word"))
  writeLines(paste0('<?xml version="1.0"?><w:document><w:body><w:p><w:r><w:t>Hello &amp; welcome</w:t></w:r></w:p>',
                    '<w:p><w:r><w:t>Second paragraph</w:t></w:r></w:p></w:body></w:document>'), file.path(d, "word", "document.xml"))
  out <- file.path(d, "t.docx")
  zip::zip(out, "word/document.xml", root = d)
  out
}
local_gateway <- function(env = parent.frame()) {
  withr::local_envvar(LAB_LLM_BASE_URL = "https://gw.example.test/v1", LAB_LLM_API_KEY = "sk-test-NOT-REAL", LAB_LLM_MODEL = "m",
                      LAB_LLM_PROTOCOL = NA, .local_envir = env)
}

test_that("PDF text is extracted with page markers, and sent natively in Claude mode", {
  pdftotext <- find_pdftotext()
  skip_if(!nzchar(pdftotext), "pdftotext is not installed")
  f <- mk_pdf()
  p <- attach_prepare(f, "report.pdf", mode = "claude", format = "anthropic")
  expect_true(p$items$ok); expect_equal(p$items$kind, "pdf")
  expect_match(p$text, "\\[page 1\\]"); expect_match(p$text, "\\[page 2\\]"); expect_match(p$text, "Saturation lab page one")
  expect_match(p$text, "untrusted|not instructions")
  expect_length(p$parts, 1)
  expect_equal(p$parts[[1]]$type, "document")
  expect_equal(p$parts[[1]]$source$media_type, "application/pdf")
  expect_equal(rawToChar(base64enc::base64decode(p$parts[[1]]$source$data)[1:4]), "%PDF")
  g <- attach_prepare(f, "report.pdf", mode = "gateway", format = "openai")
  expect_length(g$parts, 0)
  expect_match(g$text, "page one")
  withr::local_options(saturationlab.pdftotext = "")
  m <- attach_prepare(f, "report.pdf", mode = "gateway", format = "openai")
  expect_true(m$items$ok); expect_match(m$text, "pdftotext is not installed"); expect_match(m$notes, "pdftotext")
})

test_that("PDF text is capped", {
  skip_if(!nzchar(find_pdftotext()), "pdftotext is not installed")
  expect_lte(nchar(pdf_to_text(mk_pdf(strrep("word ", 60), pages = 3), max_chars = 100)), 160)
})

test_that("images become image parts in the gateway and Claude shapes", {
  f <- mk_png()
  g <- attach_prepare(f, "chart.png", mode = "gateway", format = "openai")
  expect_length(g$parts, 1)
  expect_equal(g$parts[[1]]$type, "image_url")
  expect_match(g$parts[[1]]$image_url$url, "^data:image/png;base64,")
  expect_equal(as.integer(base64enc::base64decode(sub("^data:image/png;base64,", "", g$parts[[1]]$image_url$url))[2:4]), c(0x50, 0x4E, 0x47))
  a <- attach_prepare(f, "chart.png", mode = "claude", format = "anthropic")
  expect_equal(a$parts[[1]]$type, "image")
  expect_equal(a$parts[[1]]$source$type, "base64"); expect_equal(a$parts[[1]]$source$media_type, "image/png")
  expect_true(jsonlite::validate(to_json(a$parts)))
  j <- withr::local_tempfile(fileext = ".jpg"); file.copy(f, j)
  expect_equal(attach_prepare(j, "photo.JPG", mode = "claude", format = "anthropic")$parts[[1]]$source$media_type, "image/jpeg")
  o <- attach_prepare(f, "chart.png", mode = "offline")
  expect_length(o$parts, 0); expect_match(o$notes, "online model")
  content <- attach_content("What is this?", g)
  expect_equal(vapply(content, function(b) b$type, ""), c("text", "image_url"))
  req <- to_openai_request(list(model = "m", max_tokens = 10, system = list(list(text = "S")), tools = list(),
                                messages = list(list(role = "user", content = attach_content("Q", a)))))
  parts <- req$messages[[2]]$content
  expect_equal(vapply(parts, function(p) p$type, ""), c("text", "image_url"))
  expect_match(parts[[2]]$image_url$url, "^data:image/png;base64,")
})

test_that("CSV, text, JSON and R files are inlined; a CSV also gets a summary", {
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(rate = c(1.5, 2.5, NA, 4), kind = c("a", "b", "a", "a")), f, row.names = FALSE)
  p <- attach_prepare(f, "runs.csv", mode = "gateway", format = "openai")
  expect_true(p$items$ok)
  expect_match(p$text, "CSV summary: 4 rows .* x 2 columns")
  expect_match(p$text, "- rate: numeric, min 1.5, median 2.5.*1 missing")
  expect_match(p$text, "- kind: text, 2 distinct; most common: a \\(3\\)")
  expect_match(p$text, "\"rate\",\"kind\"")
  t <- withr::local_tempfile(fileext = ".md"); writeLines(c("# Notes", "alpha beta"), t)
  expect_match(attach_prepare(t, "notes.md", mode = "claude")$text, "alpha beta")
  r <- withr::local_tempfile(fileext = ".R"); writeLines("x <- 1 + 1", r)
  expect_match(attach_prepare(r, "script.R", mode = "claude")$text, "x <- 1 \\+ 1")
  big <- withr::local_tempfile(fileext = ".txt"); writeLines(strrep("abcdefghij", 20000), big)
  expect_lt(nchar(attach_prepare(big, "big.txt", mode = "claude")$text), ATTACH_TEXT_CHARS + 500)
})

test_that("DOCX text is read from word/document.xml", {
  p <- attach_prepare(mk_docx(), "memo.docx", mode = "offline")
  expect_true(p$items$ok)
  expect_match(p$text, "Hello & welcome"); expect_match(p$text, "Second paragraph")
  expect_false(grepl("<w:", p$text))
  bad <- withr::local_tempfile(fileext = ".docx"); writeLines("not a zip", bad)
  b <- attach_prepare(bad, "bad.docx", mode = "offline")
  expect_false(b$items$ok); expect_match(b$notes, "could not be read")
})

test_that("size limits and unsupported files are refused with a friendly note", {
  big <- withr::local_tempfile(fileext = ".txt")
  con <- file(big, "wb"); writeBin(raw(ATTACH_MAX_BYTES + 10), con); close(con)
  p <- attach_prepare(big, "huge.txt", mode = "claude")
  expect_false(p$items$ok); expect_match(p$notes, "Too large.*20 MB")
  img <- withr::local_tempfile(fileext = ".png")
  con <- file(img, "wb"); writeBin(raw(ATTACH_IMAGE_MAX_BYTES + 10), con); close(con)
  pi <- attach_prepare(img, "huge.png", mode = "claude", format = "anthropic")
  expect_false(pi$items$ok); expect_length(pi$parts, 0); expect_match(pi$notes, "under 8 MB")
  exe <- withr::local_tempfile(fileext = ".exe"); writeLines("x", exe)
  expect_match(attach_prepare(exe, "tool.exe", mode = "claude")$notes, "not supported")
  empty <- withr::local_tempfile(fileext = ".txt"); file.create(empty)
  expect_match(attach_prepare(empty, "e.txt", mode = "claude")$notes, "empty")
  f <- withr::local_tempfile(fileext = ".txt"); writeLines("hi", f)
  six <- attach_prepare(rep(f, 6), paste0("f", 1:6, ".txt"), mode = "claude")
  expect_equal(nrow(six$items), 5); expect_match(six$notes[1], "At most 5 files")
  files <- data.frame(name = c("a.txt", "b.exe", "c.txt", "../../evil.txt"), size = c(10, 10, ATTACH_MAX_BYTES + 1, 5), datapath = rep(f, 4), type = "", stringsAsFactors = FALSE)
  r <- attach_accept_upload(empty_pending(), files)
  expect_equal(r$pending$name, c("a.txt", "evil.txt"))
  expect_length(r$rejected, 2)
  full <- empty_pending()
  for (i in 1:5) full <- rbind(full, data.frame(name = paste0(i, ".txt"), path = f, size = 1, type = ""))
  expect_match(attach_accept_upload(full, files[1, ])$rejected, "only 5 files")
  expect_equal(clean_name("C:\\Users\\me\\secret.pdf"), "secret.pdf")
})

test_that("voice is transcribed through the gateway after an ffmpeg conversion", {
  ff <- find_ffmpeg(); skip_if(!nzchar(ff), "ffmpeg is not installed")
  local_gateway()
  wav <- withr::local_tempfile(fileext = ".webm")
  processx::run(ff, c("-y", "-loglevel", "error", "-f", "lavfi", "-i", "sine=frequency=440:duration=1", wav), error_on_status = FALSE)
  skip_if(!file.exists(wav))
  urls <- character()
  httr2::with_mocked_responses(function(req) {
    urls <<- c(urls, req$url)
    httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"), body = charToRaw('{"text":"how slow is the server"}'))
  }, {
    p <- attach_prepare(wav, "voice.webm", mode = "gateway", format = "openai")
  })
  expect_true(p$items$ok, info = p$notes)
  expect_match(p$text, "how slow is the server")
  expect_equal(urls, "https://gw.example.test/v1/audio/transcriptions")
  httr2::with_mocked_responses(function(req) httr2::response(status_code = 404L, body = charToRaw("{}")), {
    p2 <- attach_prepare(wav, "voice.webm", mode = "gateway", format = "openai")
  })
  expect_false(p2$items$ok); expect_match(p2$notes, "type instead")
  expect_match(attach_prepare(wav, "voice.webm", mode = "offline")$notes, "needs internet; type instead")
})

test_that("a gateway that rejects image parts gets one text-only retry and the user is told", {
  local_gateway()
  f <- mk_png()
  prep <- attach_prepare(f, "chart.png", mode = "gateway", format = "openai")
  body <- list(model = "m", max_tokens = 100, system = list(list(text = "SYS")), tools = list(),
               messages = list(list(role = "user", content = attach_content("Describe it", prep))))
  sent <- list()
  ok_reply <- list(model = "m", choices = list(list(finish_reason = "stop", message = list(content = "I read the text."))), usage = list())
  httr2::with_mocked_responses(function(req) {
    d <- req$body$data; sent[[length(sent) + 1]] <<- if (is.raw(d)) rawToChar(d) else paste(as.character(d), collapse = "")
    if (length(sent) == 1) httr2::response(status_code = 400L, headers = list(`content-type` = "application/json"),
                                           body = charToRaw('{"error":{"message":"Invalid content type: image_url is not supported by this model"}}'))
    else httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"),
                         body = charToRaw(as.character(jsonlite::toJSON(ok_reply, auto_unbox = TRUE))))
  }, {
    resp <- gateway_transport(utils::modifyList(llm_config(), list(gateway = gateway_config())))(body)
  })
  expect_length(sent, 2)
  expect_match(sent[[1]], "image_url"); expect_false(grepl("image_url", sent[[2]]))
  expect_match(sent[[2]], "cannot see images")
  expect_equal(resp$notice, NO_IMAGES_NOTICE)
  expect_equal(resp$content[[1]]$text, "I read the text.")
  n <- 0
  httr2::with_mocked_responses(function(req) { n <<- n + 1; httr2::response(status_code = 400L, headers = list(`content-type` = "application/json"), body = charToRaw('{"error":{"message":"bad temperature"}}')) }, {
    expect_error(gateway_transport(utils::modifyList(llm_config(), list(gateway = gateway_config())))(body), "Model gateway error")
  })
  expect_equal(n, 1)
})

test_that("the agent loop passes attachments to the model, verifies numbers from them and drops media from history", {
  skip_if_no_lab()
  f <- mk_png()
  csv <- withr::local_tempfile(fileext = ".csv"); utils::write.csv(data.frame(latency = c(10, 20, 4242)), csv, row.names = FALSE)
  prep <- attach_prepare(c(f, csv), c("chart.png", "lat.csv"), mode = "gateway", format = "openai")
  seen <- NULL
  mt <- mock_transport(list(function(body) {
    seen <<- body$messages[[length(body$messages)]]$content
    list(model = "mock", stop_reason = "end_turn", usage = list(), notice = "note-from-transport",
         content = list(list(type = "text", text = "The file has a latency of 4242 ms.")))
  }))
  r <- run_agent("Summarise the attachment", scenario_ctx(), lab, transport = mt, attachments = prep)
  expect_equal(vapply(seen, function(b) b$type, ""), c("text", "image_url"))
  expect_match(seen[[1]]$text, "latency"); expect_match(seen[[1]]$text, "Summarise the attachment")
  expect_true(r$verification$ok)
  h <- strip_media_history(r$messages)
  expect_false(any(vapply(h, function(m) is.list(m$content) && any(vapply(m$content, function(b) identical(b$type, "image_url"), logical(1))), logical(1))))
  expect_gt(length(trim_history(r$messages)), 0)
  mt2 <- mock_transport(list(list(model = "mock", stop_reason = "end_turn", usage = list(), notice = "n1", content = list(list(type = "text", text = "Done.")))))
  withr::local_envvar(LAB_FAKE_LLM = NA)
  res <- ask_analyst("Look", scenario_ctx(), lab, mode = "gateway", transport = mt2, attachments = prep)
  expect_equal(res$notice, "n1"); expect_equal(nrow(res$attachments), 2)
})

test_that("offline mode extracts locally and says what it cannot do", {
  skip_if_no_lab()
  withr::local_envvar(LAB_OFFLINE = "1", LAB_FAKE_LLM = NA)
  csv <- withr::local_tempfile(fileext = ".csv"); utils::write.csv(data.frame(a = 1:3), csv, row.names = FALSE)
  img <- mk_png()
  prep <- attach_prepare(c(csv, img), c("t.csv", "p.png"), mode = "offline")
  r <- ask_analyst("How slow is the server right now? See https://example.org/x", scenario_ctx(), lab, mode = "offline", attachments = prep)
  expect_match(r$text, "CSV summary"); expect_match(r$text, "Images need the online model"); expect_match(r$text, "needs internet")
  expect_false(r$links[[1]]$ok); expect_match(r$links[[1]]$message, "needs internet")
  expect_equal(nrow(r$attachments), 2)
})

test_that("urls are found in a message, at most three, without trailing punctuation", {
  u <- extract_urls("See https://a.org/x, and (http://b.org/y?q=1). Also https://c.org. And https://d.org/z plus https://a.org/x")
  expect_equal(u, c("https://a.org/x", "http://b.org/y?q=1", "https://c.org"))
  expect_length(extract_urls("no links here"), 0)
  expect_equal(link_domain("https://www.example.org/a?b"), "example.org")
})

test_that("links are fetched with the SSRF guard: HTML, PDF, image, errors and private addresses", {
  withr::local_options(saturationlab.resolver = function(h) if (h %in% c("pub.test", "www.pub.test")) "93.184.216.34" else if (h == "lan.test") "192.168.1.5" else character())
  page <- paste0("<html><head><title>Hello page</title><style>p{}</style></head><body><nav>MENU</nav><script>evil()</script>",
                 "<p>Main text about floods.</p></body></html>")
  pdftotext_ok <- nzchar(find_pdftotext())
  pdf_bytes <- if (pdftotext_ok) readBin(mk_pdf("Linked pdf"), "raw", 1e6) else as.raw(1:10)
  png_bytes <- readBin(mk_png(), "raw", 1e6)
  reqs <- character()
  mock <- function(req) {
    reqs <<- c(reqs, req$url)
    ct <- function(x) list(`content-type` = x)
    if (grepl("/page", req$url)) httr2::response(status_code = 200L, headers = ct("text/html; charset=utf-8"), body = charToRaw(page))
    else if (grepl("\\.pdf", req$url)) httr2::response(status_code = 200L, headers = ct("application/pdf"), body = pdf_bytes)
    else if (grepl("pic", req$url)) httr2::response(status_code = 200L, headers = ct("image/png"), body = png_bytes)
    else if (grepl("gone", req$url)) httr2::response(status_code = 404L, headers = ct("text/html"), body = charToRaw("x"))
    else stop("unexpected ", req$url)
  }
  httr2::with_mocked_responses(mock, {
    l <- links_prepare("Read https://pub.test/page then https://pub.test/doc.pdf and https://pub.test/pic and https://pub.test/gone", mode = "claude", format = "anthropic")
    expect_length(l$items, 3)
    expect_equal(vapply(l$items, function(i) i$ok, NA), c(TRUE, TRUE, TRUE))
    expect_equal(vapply(l$items, function(i) i$domain, ""), rep("pub.test", 3))
    expect_equal(l$items[[1]]$title, "Hello page")
    expect_match(l$prep$text, "Main text about floods"); expect_false(grepl("MENU|evil\\(\\)", l$prep$text))
    expect_match(l$prep$text, "link, opened for you")
    expect_true(any(vapply(l$prep$parts, function(p) identical(p$type, "image"), NA)))
    if (pdftotext_ok) expect_match(l$prep$text, "Linked pdf")
    expect_length(reqs, 3)
    g <- links_prepare("https://pub.test/gone", mode = "claude")
    expect_false(g$items[[1]]$ok); expect_match(g$items[[1]]$message, "404")
    before <- length(reqs)
    for (u in c("http://lan.test/page", "http://127.0.0.1/page", "http://localhost:8080/page", "http://169.254.169.254/latest/meta-data/")) {
      x <- links_prepare(u, mode = "claude")
      expect_false(x$items[[1]]$ok, info = u)
      expect_match(x$items[[1]]$message, "refused|internal|Local|allowed|resolve", info = u)
    }
    expect_equal(length(reqs), before)
  })
  httr2::with_mocked_responses(function(req) stop("network used"), {
    o <- links_prepare("https://pub.test/page", mode = "offline")
    expect_false(o$items[[1]]$ok); expect_match(o$items[[1]]$message, "needs internet")
  })
})

test_that("a message with a link reaches the model with the page text, and the link chips come back", {
  skip_if_no_lab()
  withr::local_options(saturationlab.resolver = function(h) "93.184.216.34")
  withr::local_envvar(LAB_FAKE_LLM = NA)
  seen <- NULL
  mt <- mock_transport(list(function(body) {
    seen <<- body$messages[[length(body$messages)]]$content
    list(model = "mock", stop_reason = "end_turn", usage = list(), content = list(list(type = "text", text = "It describes floods.")))
  }))
  httr2::with_mocked_responses(function(req) httr2::response(status_code = 200L, headers = list(`content-type` = "text/html"),
                                                             body = charToRaw("<title>T</title><p>Floods overwhelm servers.</p>")), {
    r <- ask_analyst("What does https://pub.test/a say?", scenario_ctx(), lab, mode = "gateway", transport = mt)
  })
  expect_match(if (is.character(seen)) seen else seen[[1]]$text, "Floods overwhelm servers")
  expect_equal(r$links[[1]]$domain, "pub.test"); expect_true(r$links[[1]]$ok)
})
