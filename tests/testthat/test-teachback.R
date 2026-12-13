tb_facts <- local({ f <- NULL; function() { if (is.null(f)) f <<- teachback_facts_cached(lab, logit = TRUE); f } })
tb_p <- function(id, lang = "en") teachback_prompt(id, tb_facts(), lang)
tb_reply <- function(json) function(body) list(content = list(list(type = "text", text = json)))
tb_good_json <- paste0('{"scores":{"correctness":20,"terms":18,"numbers":15,"clarity":22},',
                       '"feedback":{"correctness":"Right idea.","terms":"Good terms.","numbers":"Add R2 = 0.835.","clarity":"Clear."},',
                       '"follow_up":"What is SSE?","model_answer":"R2 = SSR / SST = 0.835."}')

test_that("there are 20+ prompts, with unique ids and both languages", {
  ids <- teachback_prompt_ids()
  expect_gte(length(ids), 20)
  expect_equal(anyDuplicated(ids), 0)
  for (d in TB_DEFS) {
    expect_length(d$q, 2); expect_length(d$m, 2); expect_length(d$fu, 2); expect_length(d$topic, 2)
    expect_gte(length(d$concepts), 4); expect_gte(length(d$nums), 1)
  }
})

test_that("the prompts carry live numbers from the lab, not typed ones", {
  skip_if_no_lab()
  f <- tb_facts()
  ci <- course_inference(lab$stable)
  expect_equal(f$r2, ci$anova$r2)
  expect_equal(f$knee, saturation_knee(lab$stable, boot = 0)$ms$knee)
  expect_equal(f$att_cv_auc, logistic_models(lab)$attack$cv_auc)
  expect_match(tb_p("r2")$text, formatC(ci$anova$r2, format = "f", digits = 3), fixed = TRUE)
  expect_match(tb_p("knee")$text, formatC(f$knee, format = "f", digits = 1), fixed = TRUE)
  expect_match(tb_p("reject_ac")$model, formatC(ci$coef$table$t[4], format = "f", digits = 1), fixed = TRUE)
  expect_match(tb_p("auc")$model, formatC(f$att_cv_auc, format = "f", digits = 3), fixed = TRUE)
  for (l in c("en", "ar")) for (id in teachback_prompt_ids()) {
    p <- tb_p(id, l)
    for (txt in c(p$text, p$model, p$follow_up)) {
      expect_false(grepl("[?", txt, fixed = TRUE), info = paste(id, l))
      expect_false(grepl("[{}]", txt), info = paste(id, l))
      expect_false(grepl("NA|NaN|Inf", txt), info = paste(id, l))
    }
    expect_true(all(vapply(p$nums, function(n) is.finite(n$value), NA)), info = id)
  }
  expect_true(grepl("[؀-ۿ]", tb_p("r2", "ar")$text))
  expect_false(grepl("[؀-ۿ]", tb_p("r2", "en")$text))
})

test_that("the text normaliser folds Arabic digits, diacritics and notation", {
  expect_equal(tb_norm("R² = ٠٫٨٣٥"), "r2 0.835")
  expect_equal(tb_norm("(X'X)^-1 X'Y"), "xx 1 xy")
  expect_equal(tb_norm("الـR2 بيفسِّر"), "ال r2 بيفسر")
  expect_equal(tb_norm("t_critical"), "t critical")
})

test_that("numbers match within the rounding of what was written", {
  hit <- function(v, txt) .tb_num_hit(v, .tb_numbers(txt))
  expect_true(hit(0.835, "R2 is 0.835")); expect_true(hit(0.835, "R2 is 0.84")); expect_true(hit(0.835, "it is 83.5%"))
  expect_true(hit(0.835, "نسبة ٨٣٫٥٪")); expect_true(hit(81.6, "the knee is at 82")); expect_true(hit(-0.005033, "b = -0.005"))
  expect_false(hit(0.835, "R2 is 0.5")); expect_false(hit(81.6, "knee at 70")); expect_false(hit(0.835, "no numbers"))
})

test_that("the offline grader: the model answer scores high, empty and irrelevant score low", {
  skip_if_no_lab()
  for (l in c("en", "ar")) for (id in teachback_prompt_ids()) {
    p <- tb_p(id, l)
    good <- teachback_grade_offline(p, p$model, l)
    expect_gte(good$score, 85, label = paste("model answer", id, l))
    expect_lte(good$score, 100)
    expect_equal(good$source, "offline"); expect_equal(good$model_answer, p$model)
    expect_equal(sum(good$scores), good$score)
    expect_true(all(good$scores >= 0 & good$scores <= 25))
    expect_true(all(vapply(good$feedback, function(x) nzchar(x), NA)))
    empty <- teachback_grade_offline(p, "", l)
    expect_equal(empty$score, 0, info = paste(id, l))
    junk <- teachback_grade_offline(p, "I like pizza and my cat sleeps all day long, and the weather was nice at the beach on Sunday afternoon.", l)
    expect_lt(junk$score, 25, label = paste("irrelevant", id, l))
  }
  p <- tb_p("r2")
  half <- teachback_grade_offline(p, "R squared is the variation explained by the model, so 83.5% of response time is explained.", "en")
  expect_gt(half$score, 25); expect_lt(half$score, teachback_grade_offline(p, p$model, "en")$score)
  wrong <- teachback_grade_offline(p, gsub("83.5", "50", gsub("0.835", "0.5", p$model, fixed = TRUE), fixed = TRUE), "en")
  expect_lt(wrong$scores[["numbers"]], 25)
})

test_that("an Arabic answer with Arabic-Indic digits is graded too", {
  skip_if_no_lab()
  p <- tb_p("r2", "ar")
  r <- teachback_grade_offline(p, "الـ R² معناه نسبة التباين المفسر في response time: ٨٣٫٥٪ بيفسرها الموديل، والباقي residual (SSE). SSR على SST = 0.835.", "ar")
  expect_gte(r$scores[["correctness"]], 15); expect_gte(r$scores[["numbers"]], 12)
  expect_match(r$feedback$clarity, "[؀-ۿ]")
})

test_that("the JSON parser takes fences, text around it and trailing commas, and refuses the rest", {
  a <- teachback_parse_json(tb_good_json)
  expect_equal(unname(a$scores), c(20, 18, 15, 22)); expect_equal(a$follow_up, "What is SSE?")
  b <- teachback_parse_json(paste0("Here you go:\n```json\n", sub('"clarity":22}', '"clarity":22,}', tb_good_json, fixed = TRUE), "\n```\nDone."))
  expect_equal(unname(b$scores), c(20, 18, 15, 22))
  c <- teachback_parse_json('{"scores":{"correctness":"30","terms":-4,"numbers":12.6,"clarity":"7"}}')
  expect_equal(unname(c$scores), c(25, 0, 13, 7)); expect_equal(c$feedback$terms, "")
  expect_null(teachback_parse_json("I cannot grade this."))
  expect_null(teachback_parse_json('{"scores":{"correctness":20}}'))
  expect_null(teachback_parse_json('{"scores": [1,2,3,4]}'))
  expect_null(teachback_parse_json('{"scores":{"correctness":'))
  expect_null(teachback_parse_json(NULL)); expect_null(teachback_parse_json(character(0)))
})

test_that("online grading uses the reply; any failure falls back to the offline grader", {
  skip_if_no_lab()
  p <- tb_p("r2"); ans <- "R2 is the share of variation in response time explained by the model."
  on <- teachback_grade(p, ans, "en", transport = tb_reply(tb_good_json), mode = "claude")
  expect_equal(on$source, "online"); expect_equal(on$score, 75L)
  expect_equal(on$feedback$numbers, "Add R2 = 0.835.")
  expect_equal(on$model_answer, "R2 = SSR / SST = 0.835.")
  off <- teachback_grade_offline(p, ans, "en")
  bad <- teachback_grade(p, ans, "en", transport = tb_reply("sorry, no JSON here"), mode = "claude")
  expect_equal(bad$source, "offline"); expect_equal(bad$score, off$score)
  boom <- teachback_grade(p, ans, "en", transport = function(body) stop("network down"), mode = "claude")
  expect_equal(boom$source, "offline")
  invented <- sub("Right idea.", "Right idea, worth 97.31 points.", tb_good_json, fixed = TRUE)
  expect_equal(teachback_grade(p, ans, "en", transport = tb_reply(invented), mode = "claude")$source, "offline")
  expect_equal(teachback_grade(p, ans, "en", transport = tb_reply(tb_good_json), mode = "offline")$source, "offline")
  expect_equal(teachback_grade(p, "", "en", transport = tb_reply(tb_good_json), mode = "claude")$score, 0)
  seen <- NULL
  teachback_grade(p, ans, "ar", transport = function(body) { seen <<- body; tb_reply(tb_good_json)(body) }, mode = "claude")
  expect_match(seen$messages[[1]]$content, "<<<R2 is the share", fixed = TRUE)
  expect_match(seen$system[[1]]$text, "Egyptian Arabic")
  expect_match(seen$system[[1]]$text, "ONE JSON object")
})

test_that("status for Boyle follows the score bands", {
  expect_equal(vapply(c(100, 85, 70, 69, 40, 39, 0), teachback_status, ""), c("ok", "ok", "ok", "risk", "risk", "breach", "breach"))
})

test_that("module smoke test (offline): pick, grade, result card", {
  skip_if_no_lab()
  old <- Sys.getenv("LAB_OFFLINE", NA); Sys.setenv(LAB_OFFLINE = "1")
  on.exit(if (is.na(old)) Sys.unsetenv("LAB_OFFLINE") else Sys.setenv(LAB_OFFLINE = old), add = TRUE)
  expect_equal(analyst_mode(), "offline")
  ui <- as.character(teachback_ui("tb"))
  expect_match(ui, "Grade me"); expect_match(ui, "Random prompt"); expect_match(ui, 'maxlength="1200"', fixed = TRUE)
  shiny::testServer(teachback_server, args = list(lab = lab), {
    expect_match(output$cards$html, "tb-card")
    expect_equal(length(gregexpr("class=\"tb-card\"", output$cards$html, fixed = TRUE)[[1]]), length(teachback_prompt_ids()))
    session$setInputs(grade = 1)
    expect_equal(rv$notice, "Pick a prompt first.")
    session$setInputs(pick = "r2")
    expect_equal(rv$pid, "r2")
    expect_match(output$question$html, "0.835", fixed = TRUE)
    session$setInputs(answer = "", grade = 2)
    expect_equal(rv$notice, "Write your answer first.")
    p <- teachback_prompt("r2", teachback_facts_cached(lab), "en")
    session$setInputs(answer = p$model, grade = 3)
    expect_null(rv$notice)
    expect_gte(rv$result$score, 85)
    html <- output$result$html
    expect_match(html, "Offline grading"); expect_match(html, "What she might ask next")
    expect_match(html, "Show model answer"); expect_match(html, "server-glyph is-ok")
    expect_match(html, sprintf('data-score="%d"', rv$result$score), fixed = TRUE)
    expect_equal(length(gregexpr("tb-bar", html, fixed = TRUE)[[1]]), 4)
    session$setInputs(answer = "I like pizza", grade = 4)
    expect_lt(rv$result$score, 25)
    expect_match(output$result$html, "server-glyph is-breach")
    session$setInputs(`next` = 1)
    expect_null(rv$result); expect_true(rv$pid %in% teachback_prompt_ids()); expect_false(identical(rv$pid, "r2"))
  })
})
