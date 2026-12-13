.root <- local({ d <- normalizePath(getwd()); while (!file.exists(file.path(d, "app.R")) && dirname(d) != d) d <- dirname(d); d })
withr::local_dir(.root)
if (!exists("lang_head")) source(file.path("R", "app_lang.R"))
ar_path <- file.path("www", "i18n", "ar.json")
.ph <- function(x) sort(regmatches(x, gregexpr("%(\\d+\\$)?[-+0#]*\\d*(\\.\\d+)?[sdifeEgGxX]", x))[[1]] |> sub(pattern = "^%\\d+\\$", replacement = "%"))
.kind <- function(p) ifelse(grepl("s$", p), "s", ifelse(grepl("[dixX]$", p), "d", "f"))

test_that("lang_head() and lang_toggle_ui() render", {
  h <- as.character(lang_head())
  expect_match(h, "document.documentElement|var d=document", fixed = FALSE)
  expect_match(h, "LAB_DEFAULT_LANG")
  expect_match(h, "arabic.css", fixed = TRUE)
  expect_match(h, "i18n.js", fixed = TRUE)
  t <- as.character(lang_toggle_ui())
  expect_match(t, "lang-toggle", fixed = TRUE)
  expect_match(t, 'data-lang="ar"', fixed = TRUE)
  expect_match(t, 'data-lang="en"', fixed = TRUE)
})

test_that("LAB_LANG sets the default", {
  withr::with_envvar(c(LAB_LANG = "en"), expect_match(as.character(lang_head()), '"en"', fixed = TRUE))
  withr::with_envvar(c(LAB_LANG = ""), expect_equal(lab_default_lang(), "ar"))
})

test_that("assets exist", {
  for (f in c("www/i18n.js", "www/arabic.css", "www/fonts/ar/fustat-arabic-var.woff2",
              "www/fonts/ar/baloo-bhaijaan-2-arabic-var.woff2", "www/fonts/ar/OFL-fustat.txt", "www/fonts/ar/OFL-baloobhaijaan2.txt"))
    expect_true(file.exists(f), info = f)
})

test_that("ar.json parses and has the expected shape", {
  skip_if_not(file.exists(ar_path))
  d <- jsonlite::fromJSON(ar_path, simplifyVector = FALSE)
  expect_true(all(c("exact", "templates", "prefixes") %in% names(d)))
  expect_gt(length(d$exact), 100)
  for (t in d$templates) expect_true(all(c("re", "ar") %in% names(t)))
})

test_that("every Arabic value contains Arabic script (Latin-only terms are allowed, but few)", {
  skip_if_not(file.exists(ar_path))
  d <- jsonlite::fromJSON(ar_path, simplifyVector = FALSE)
  vals <- c(unlist(d$exact), vapply(d$templates, `[[`, "", "ar"), vapply(d$prefixes, `[[`, "", "ar"))
  expect_true(all(nzchar(trimws(vals))))
  latin_only <- sum(!grepl("[؀-ۿ]", vals))
  expect_lt(latin_only / length(vals), 0.15)
})

test_that("template placeholders become valid capture groups and regexes compile", {
  skip_if_not(file.exists(ar_path))
  d <- jsonlite::fromJSON(ar_path, simplifyVector = FALSE)
  for (t in d$templates) {
    n_groups <- lengths(regmatches(t$re, gregexpr("(?<!\\\\)\\((?!\\?)", t$re, perl = TRUE)))
    used <- as.integer(unlist(regmatches(t$ar, gregexpr("(?<=\\$)\\d+", t$ar, perl = TRUE))))
    expect_true(all(used >= 1 & used <= n_groups), info = t$re)
    expect_false(grepl("%[sdf]", t$ar), info = t$re)
  }
})

test_that("R/i18n.R table: AR placeholders match EN (sprintf pairs survive the merge)", {
  skip_if_not(file.exists("R/i18n.R"))
  if (!exists("I18N")) source("R/i18n.R", encoding = "UTF-8")
  d <- jsonlite::fromJSON(ar_path, simplifyVector = FALSE)
  keys <- names(I18N$en)
  bad <- keys[vapply(keys, function(k) {
    e <- I18N$en[[k]]; a <- I18N$ar[[k]]
    grepl("%[sdf]|%\\.\\d", e) && !identical(.kind(.ph(e)), .kind(.ph(a))) && !grepl("_one$|_two$", k)
  }, logical(1))]
  expect_length(bad, 0)
})
