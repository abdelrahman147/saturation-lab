root_i18n <- normalizePath(file.path(testthat::test_path(), "..", ".."))
if (!exists("I18N")) source(file.path(root_i18n, "R", "i18n.R"), encoding = "UTF-8")
if (!exists("tutor_lang_instruction")) source(file.path(root_i18n, "R", "study_tutor_ar.R"), encoding = "UTF-8")

has_arabic <- function(x) grepl("[\u0600-\u06FF]", x)
latin_only_ok <- c("lang.en")

test_that("EN has at least 120 strings and AR covers every EN key", {
  expect_gte(length(I18N$en), 120)
  missing <- setdiff(names(I18N$en), names(I18N$ar))
  expect_equal(missing, character(0), info = paste("missing AR keys:", paste(missing, collapse = ", ")))
  expect_equal(setdiff(names(I18N$ar), names(I18N$en)), character(0))
  expect_false(anyDuplicated(names(I18N$en)) > 0)
})

test_that("no empty or NA strings", {
  for (l in c("en", "ar")) {
    v <- unlist(I18N[[l]])
    expect_false(anyNA(v)); expect_true(all(nzchar(trimws(v))), info = l)
  }
})

test_that("tr() looks up, falls back to EN, then to the key", {
  expect_equal(tr("btn.next", "en"), "Next")
  expect_equal(tr("btn.next", "ar"), I18N$ar[["btn.next"]])
  expect_equal(tr("btn.next", "ar-EG"), I18N$ar[["btn.next"]])
  expect_equal(tr("btn.next"), "Next")
  expect_equal(tr("btn.next", "fr"), "Next")
  expect_equal(tr("no.such.key", "ar"), "no.such.key")
  saved <- get("I18N", envir = globalenv())
  broken <- saved; broken$ar[["btn.next"]] <- NULL
  assign("I18N", broken, envir = globalenv())
  on.exit(assign("I18N", saved, envir = globalenv()), add = TRUE)
  expect_equal(tr("btn.next", "ar"), "Next")
})

test_that("AR strings are Arabic script, not Latin leftovers", {
  ar <- unlist(I18N$ar)
  need <- setdiff(names(ar), latin_only_ok)
  bad <- need[!has_arabic(ar[need])]
  expect_equal(bad, character(0), info = paste("no Arabic letters:", paste(bad, collapse = ", ")))
})

test_that("AR follows the house rules", {
  ar <- unlist(I18N$ar)
  ar <- ar[has_arabic(ar)]
  expect_equal(names(ar)[grepl("^[A-Za-z]", ar)], character(0))
  expect_equal(names(ar)[grepl("[\u0600-\u06FF]\\s*[,?;]", ar)], character(0))
  expect_equal(names(ar)[grepl("[\u0660-\u0669]", ar)], character(0))
  expect_equal(names(ar)[grepl("[^\u0627\u0644\u0628\u0643\u0648]\u0640|\u0640\u0640", ar)], character(0))
  banned <- "تقدر|عايز|جاهز |متأكد|اضغط|قم بـ|الخاص بك|مرحبًا بك"
  expect_equal(names(ar)[grepl(banned, ar)], character(0))
})

test_that("placeholders match between EN and AR", {
  tok <- function(x) vapply(regmatches(x, gregexpr("%[0-9.]*[dsf%]", x)), function(m) paste(sort(m), collapse = ""), "")
  keys <- names(I18N$en)
  en <- tok(unlist(I18N$en[keys])); ar <- tok(unlist(I18N$ar[keys]))
  bad <- keys[en != ar & !grepl("^q\\.count_", keys)]
  expect_equal(bad, character(0))
})

test_that("course terms stay in English inside Arabic text", {
  expect_match(tr("quest.s3", "ar"), "t-test", fixed = TRUE)
  expect_match(tr("quest.s6", "ar"), "F-test", fixed = TRUE)
  expect_match(tr("quest.s2", "ar"), "S.E", fixed = TRUE)
  expect_match(tr("quest.rev", "ar"), "SST = SSR + SSE", fixed = TRUE)
  expect_match(tr("game.h0.reject", "ar"), "H0", fixed = TRUE)
})

test_that("every quest has a name and subtitle", {
  for (k in c("s1", "s2", "s3", "s4", "s5", "s6", "rev", "beyond")) {
    expect_true(!is.null(I18N$ar[[paste0("quest.", k)]]), info = k)
    expect_true(!is.null(I18N$ar[[paste0("quest.", k, ".sub")]]), info = k)
  }
})

test_that("lang_dir / lang_code / lang_attrs", {
  expect_equal(lang_dir("ar"), "rtl")
  expect_equal(lang_dir("ar-EG"), "rtl")
  expect_equal(lang_dir("AR"), "rtl")
  expect_equal(lang_dir("en"), "ltr")
  expect_equal(lang_dir(), "ltr")
  expect_equal(lang_dir(NA), "ltr")
  expect_equal(lang_code("ar"), "ar-EG")
  expect_equal(lang_attrs("ar"), list(lang = "ar-EG", dir = "rtl"))
})

test_that("trf() and tr_n() format and pick plural forms", {
  expect_equal(trf("q.progress", "en", 3, 10), "Question 3 of 10")
  expect_equal(trf("q.progress", "ar", 3, 10), "السؤال 3 من 10")
  expect_equal(tr_n("q.count", 1, "en"), "1 question")
  expect_equal(tr_n("q.count", 5, "en"), "5 questions")
  expect_equal(tr_n("q.count", 1, "ar"), "سؤال واحد")
  expect_equal(tr_n("q.count", 2, "ar"), "سؤالين")
  expect_equal(tr_n("q.count", 7, "ar"), "7 أسئلة")
  expect_equal(tr_n("q.count", 11, "ar"), "11 سؤال")
  expect_equal(tr_n("q.count", 100, "ar"), "100 سؤال")
})

test_that("bidi helpers wrap Latin runs", {
  h <- as.character(tr_html("quest.s3", "ar"))
  expect_match(h, "<bdi>t-test</bdi>", fixed = TRUE)
  expect_match(h, "<bdi>H0</bdi>", fixed = TRUE)
  expect_match(as.character(tr_html("quest.rev", "ar")), "<bdi>SST = SSR + SSE</bdi>", fixed = TRUE)
  expect_match(as.character(tr_html("game.h0.how", "ar")), "<bdi>H0</bdi>.", fixed = TRUE)
  expect_false(grepl("<bdi>", as.character(tr_html("quest.s3", "en")), fixed = TRUE))
  expect_match(as.character(bdi("R\u00b2")), "<bdi>R\u00b2</bdi>", fixed = TRUE)
  expect_equal(bidi_iso("x"), "\u2068x\u2069")
})

test_that("tutor_lang_instruction()", {
  expect_equal(tutor_lang_instruction("en"), "")
  ar <- tutor_lang_instruction("ar")
  expect_true(nzchar(ar))
  expect_match(ar, "Egyptian Arabic", fixed = TRUE)
  for (term in c("t-test", "S.E", "R\u00b2", "H0", "F-test", "SSR")) expect_match(ar, term, fixed = TRUE)
  expect_match(tutor_lang_instruction("ar-EG"), "Egyptian", fixed = TRUE)
})
