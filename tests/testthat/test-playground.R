pg_root <- function() normalizePath(file.path(testthat::test_path(), "..", ".."))
pg_js_path <- function() file.path(pg_root(), "www", "playground.js")

set.seed(42)
pg_x <- c(3.1, 8.4, 2.2, 9.9, 5.5, 7.3, 1.4, 6.6, 4.8, 9.1)
pg_y <- 2 + 1.5 * pg_x + c(0.4, -1.2, 0.9, 1.7, -0.6, 0.2, -0.3, 1.1, -1.4, 0.5)

test_that("the five-point dataset is the lecture's", {
  d <- playground_five()
  expect_equal(d$x, 1:5)
  expect_equal(d$y, c(2, 3, 5, 7, 9))
})

test_that("the JS-equivalent OLS matches lm()", {
  m <- stats::lm(pg_y ~ pg_x); s <- summary(m)
  f <- playground_ols(pg_x, pg_y)
  expect_equal(f$b0, unname(stats::coef(m)[1]), tolerance = 1e-10)
  expect_equal(f$b1, unname(stats::coef(m)[2]), tolerance = 1e-10)
  expect_equal(f$R2, s$r.squared, tolerance = 1e-10)
  expect_equal(f$s, s$sigma, tolerance = 1e-10)
  expect_equal(f$t, unname(s$coefficients[2, "t value"]), tolerance = 1e-10)
  expect_equal(f$df, m$df.residual)
  expect_equal(f$SSE, sum(stats::resid(m)^2), tolerance = 1e-10)
  expect_equal(f$SST, f$SSR + f$SSE, tolerance = 1e-10)
  expect_equal(f$tcrit, stats::qt(0.975, f$df))
})

test_that("the lecture's five points fit as expected", {
  d <- playground_five(); f <- playground_ols(d$x, d$y)
  expect_equal(f$b1, 1.8); expect_equal(f$b0, -0.2)
  expect_equal(f$SST, f$SSR + f$SSE)
})

test_that("leverage and Cook's distance match base R", {
  m <- stats::lm(pg_y ~ pg_x)
  i <- playground_influence(pg_x, pg_y)
  expect_equal(i$h, unname(stats::hatvalues(m)), tolerance = 1e-10)
  expect_equal(i$D, unname(stats::cooks.distance(m)), tolerance = 1e-10)
  expect_equal(i$cut, 4 / length(pg_x))
  x2 <- c(pg_x, 20); y2 <- c(pg_y, -5)
  expect_true(tail(playground_influence(x2, y2)$influential, 1))
})

test_that("the matrix form gives the same coefficients", {
  mm <- playground_matrix(pg_x, pg_y)
  expect_equal(dim(mm$X), c(length(pg_x), 2L))
  expect_equal(unname(mm$XtX), unname(crossprod(mm$X)))
  expect_equal(unname(mm$XtX %*% mm$inv), diag(2), tolerance = 1e-9)
  expect_equal(as.numeric(mm$b), unname(stats::coef(stats::lm(pg_y ~ pg_x))), tolerance = 1e-9)
})

test_that("the data helpers return valid data", {
  skip_if_no_lab()
  pool <- playground_pool(lab)
  expect_s3_class(pool, "data.frame")
  expect_named(pool, c("x", "y"))
  expect_gt(nrow(pool), 30)
  expect_true(all(is.finite(pool$x)) && all(is.finite(pool$y)))
  s <- playground_sample(pool, 12, seed = 3)
  expect_equal(nrow(s), 12)
  expect_equal(playground_sample(pool, 12, seed = 3), s)
  expect_equal(nrow(playground_sample(pool, 2)), 8)
  expect_equal(nrow(playground_sample(pool, 99)), 30)
  expect_true(PLAYGROUND_X %in% PREDICTORS)
  expect_equal(PLAYGROUND_Y, "Response_Time")

  cfg <- playground_config(lab)
  expect_length(cfg$tcrit, 60)
  expect_equal(cfg$tcrit[10], round(stats::qt(0.975, 10), 4))
  expect_equal(length(cfg$sample$x), 12)
  js <- jsonlite::fromJSON(jsonlite::toJSON(cfg, auto_unbox = TRUE, digits = NA))
  expect_equal(length(js$pool$x), nrow(pool))
})

test_that("the t table in the JS equals qt(.975, df) for df 1 to 60", {
  src <- paste(readLines(pg_js_path(), warn = FALSE), collapse = "\n")
  block <- regmatches(src, regexpr("T_TABLE = \\[[^]]*\\]", src))
  expect_length(block, 1)
  vals <- as.numeric(strsplit(gsub("[^0-9.,]", "", sub("T_TABLE = ", "", block)), ",")[[1]])
  expect_length(vals, 60)
  expect_equal(vals, round(stats::qt(0.975, 1:60), 4))
})

test_that("the JS maths agrees with lm() when node is available", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node not installed")
  script <- tempfile(fileext = ".js")
  writeLines(sprintf('
    const P = require(%s);
    const x = %s, y = %s;
    const f = P.ols(x, y), i = P.influence(x, y, f), m = P.matrices(x, y);
    console.log(JSON.stringify({b0: f.b0, b1: f.b1, R2: f.R2, s: f.s, t: f.t, df: f.df,
      SST: f.SST, SSR: f.SSR, SSE: f.SSE, tcrit: f.tcrit, h: i.h, D: i.D, mb: m.b,
      t70: P.tcrit(70), t200: P.tcrit(200)}));',
    jsonlite::toJSON(normalizePath(pg_js_path(), winslash = "/"), auto_unbox = TRUE),
    jsonlite::toJSON(pg_x), jsonlite::toJSON(pg_y)), script)
  out <- system2(node, shQuote(script), stdout = TRUE, stderr = TRUE)
  r <- jsonlite::fromJSON(paste(out, collapse = ""))
  m <- stats::lm(pg_y ~ pg_x); s <- summary(m)
  expect_equal(r$b0, unname(stats::coef(m)[1]), tolerance = 1e-9)
  expect_equal(r$b1, unname(stats::coef(m)[2]), tolerance = 1e-9)
  expect_equal(r$R2, s$r.squared, tolerance = 1e-9)
  expect_equal(r$s, s$sigma, tolerance = 1e-9)
  expect_equal(r$t, unname(s$coefficients[2, "t value"]), tolerance = 1e-9)
  expect_equal(r$SST, r$SSR + r$SSE, tolerance = 1e-9)
  expect_equal(r$tcrit, round(stats::qt(0.975, 8), 4))
  expect_equal(r$h, unname(stats::hatvalues(m)), tolerance = 1e-9)
  expect_equal(r$D, unname(stats::cooks.distance(m)), tolerance = 1e-9)
  expect_equal(as.numeric(r$mb), unname(stats::coef(m)), tolerance = 1e-9)
  expect_equal(r$t70, stats::qt(0.975, 70), tolerance = 2e-4)
  expect_equal(r$t200, stats::qt(0.975, 200), tolerance = 2e-4)
})

test_that("the UI has the parts the JavaScript expects", {
  html <- as.character(playground_ui("pg"))
  for (cls in c("pg-svg", "pg-arc", "pg-bar-ssr", "pg-t-sq", "pg-t-inf", "pg-matrix", "pg-chs"))
    expect_true(grepl(cls, html, fixed = TRUE), info = cls)
  for (act in c("add", "outlier", "shuffle", "reset", "matrix"))
    expect_true(grepl(sprintf('data-act="%s"', act), html, fixed = TRUE), info = act)
  for (txt in c("Make R² above 0.9", "Make b1 negative", "Make |t| fall below t_critical (keep H0)",
                "Show me the matrix", "Add outlier", "Reject H0", "Keep H0", "Fig. 1"))
    expect_true(grepl(txt, html, fixed = TRUE), info = txt)
  expect_true(grepl("playground.js", html, fixed = TRUE))
  expect_false(grepl("gradient", playground_css(), fixed = TRUE))
  expect_true(grepl("prefers-reduced-motion", playground_css(), fixed = TRUE))
  js <- paste(readLines(pg_js_path(), warn = FALSE), collapse = "\n")
  keys <- unique(gsub('^setv\\("|"$', "", regmatches(js, gregexpr('setv\\("[a-z0-9_]+"', js))[[1]]))
  for (k in keys) expect_true(grepl(sprintf('data-v="%s"', k), html, fixed = TRUE), info = k)
})

test_that("the module server renders the config block", {
  skip_if_no_lab()
  shiny::testServer(playground_server, args = list(lab = lab), {
    out <- output$cfg
    expect_true(grepl("pg-cfg", out$html, fixed = TRUE))
    expect_true(grepl("application/json", out$html, fixed = TRUE))
    body <- sub("</script>.*$", "", sub("^.*?<script[^>]*>", "", out$html, perl = TRUE))
    cfg <- jsonlite::fromJSON(body)
    expect_length(cfg$tcrit, 60)
    expect_gt(length(cfg$pool$x), 30)
  })
})
