test_that("ids are ordered by tab priority, then DOM order", {
  ids <- c("study-a", "diagnostics-x", "console-plot", "overview-chart", "zzz-b", "basics-q", "course-lectures", "modellab-t")
  expect_equal(prewarm_order(ids),
               c("overview-chart", "course-lectures", "console-plot", "basics-q", "modellab-t", "diagnostics-x", "study-a", "zzz-b"))
  expect_equal(prewarm_order(c("b-1", "a-1", "b-1")), c("b-1", "a-1"))
})

test_that("batches have the requested size and keep the order", {
  b <- prewarm_batches(letters[1:10], 4)
  expect_length(b, 3)
  expect_equal(lengths(b), c(4, 4, 2))
  expect_equal(unlist(b), letters[1:10])
  expect_equal(prewarm_batches(character(), 4), list())
})

test_that("the AI analyst, chat and battle outputs are never pre-warmed", {
  ids <- c("analyst-chat", "analyst-ws", "askai-mode", "teachback-feedback", "playground-cfg", "battle-host",
           "study-ask_ai", "console-plot", "overview-chart", "basics-coef")
  expect_equal(prewarm_skip(ids), c("console-plot", "overview-chart", "basics-coef"))
})

test_that("?join= is recognised, other URLs are not", {
  expect_true(prewarm_is_join("?join=ABCD"))
  expect_true(prewarm_is_join("?tab=battle&join=ABCD"))
  expect_false(prewarm_is_join("?tab=study"))
  expect_false(prewarm_is_join(""))
  expect_false(prewarm_is_join(NULL))
})

test_that("the runner works through the queue in batches, one per flush", {
  applied <- character(); pending <- list(); idle <- 0L
  r <- prewarm_runner(function(id) { if (id == "bad-out") stop("boom"); applied <<- c(applied, id) },
                      after_flush = function(f) pending[[length(pending) + 1L]] <<- f, size = 4L,
                      on_idle = function() idle <<- idle + 1L)
  ids <- c(paste0("study-", 1:5), "overview-a", "bad-out", "console-b", "analyst-chat", "basics-c")
  expect_equal(r$add(ids), 9L)
  expect_equal(applied, c("overview-a", "console-b", "basics-c", "study-1"))
  expect_length(pending, 1)
  pending[[1]]()
  expect_equal(applied[-(1:4)], paste0("study-", 2:5))
  pending[[2]]()
  expect_equal(r$state()$failed, "bad-out")
  expect_equal(length(applied), 8L)
  pending[[3]]()
  expect_equal(idle, 1L)
  expect_false(r$state()$running)
  expect_equal(r$add(ids), 0L)
})

test_that("a stopped runner does nothing more", {
  applied <- character(); pending <- list()
  r <- prewarm_runner(function(id) applied <<- c(applied, id), after_flush = function(f) pending[[1]] <<- f, size = 2L)
  r$add(paste0("a-", 1:6)); expect_length(applied, 2)
  r$stop(); pending[[1]]()
  expect_length(applied, 2)
})

drive_prewarm <- function(url) {
  applied <- character(); msgs <- list(); out <- NULL
  srv <- function(input, output, session) {
    pw <<- prewarm_server(input, output, session, enabled = TRUE, auto_after = 1000,
                          apply_fn = function(id) applied <<- c(applied, id), defer = function(f) f(), search = function() url)
  }
  pw <- NULL
  shiny::testServer(srv, {
    session$setInputs(prewarm_ids = c("overview-chart", "console-plot", "analyst-chat"))
    out <<- list(before = length(applied))
    session$setInputs(lab_entered = 1)
    session$setInputs(prewarm_ids = c("overview-chart", "console-plot", "analyst-chat", "study-x"))
    out$state <<- pw$state()
  })
  list(applied = applied, out = out)
}

test_that("a visitor who enters the lab is pre-warmed, a ?join= phone never", {
  v <- drive_prewarm("")
  expect_true(v$out$state$started)
  expect_equal(v$applied, c("overview-chart", "console-plot", "study-x"))
  expect_equal(v$out$before, 0L)
  j <- drive_prewarm("?join=ABCD")
  expect_false(j$out$state$started)
  expect_length(j$applied, 0)
})

test_that("the render cache is disk based, bounded and falls back to memory", {
  d <- file.path(tempdir(), "render-cache-test")
  cc <- app_cache(d, max_size = 5e6)
  expect_true(inherits(cc, "cache_disk"))
  cc$set("k", 1:3); expect_equal(cc$get("k"), 1:3)
  expect_equal(app_cache(d, max_size = 5e6)$get("k"), 1:3)
  bad <- app_cache(file.path(tempdir(), "x\\0bad", "c"), max_size = 1e6)
  expect_true(inherits(bad, "cache_mem") || inherits(bad, "cache_disk"))
})

test_that("lab_memo computes once", {
  n <- 0L; lab0 <- list(created = "t", runs = data.frame(a = 1), stable = data.frame(Response_Time = 1))
  f <- function() { n <<- n + 1L; n }
  a <- lab_memo("unit-test", lab0, f); b <- lab_memo("unit-test", lab0, f)
  expect_equal(c(a, b), c(1L, 1L)); expect_equal(n, 1L)
})

test_that("www/prewarm.js answers the collect message and resizes after a tab is shown", {
  js <- readLines(file.path(root, "www", "prewarm.js"), warn = FALSE)
  expect_true(any(grepl("prewarm-collect", js, fixed = TRUE)))
  expect_true(any(grepl("prewarm_ids", js, fixed = TRUE)))
  expect_true(any(grepl("shown.bs.tab", js, fixed = TRUE)))
  expect_true(any(grepl("Plotly.Plots.resize", js, fixed = TRUE)))
})
