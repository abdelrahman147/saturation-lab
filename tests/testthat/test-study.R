num_in <- function(x) as.numeric(regmatches(x, gregexpr("-?[0-9]+\\.?[0-9]*", x))[[1]])

test_that("every quest builds 4 to 6 well-formed questions for many seeds", {
  skip_if_no_lab()
  qs <- study_quests()
  expect_equal(nrow(qs), 8)
  expect_true(all(c("s1", "s2", "s3", "s4", "s5", "s6", "revision", "beyond") %in% qs$id))
  for (id in qs$id) for (seed in 1:12) {
    q <- study_make(id, lab, seed)
    expect_gte(length(q), 4); expect_lte(length(q), 6)
    for (k in q) {
      expect_true(k$type %in% c("mc", "numeric", "reject_keep"))
      expect_true(nzchar(k$prompt)); expect_true(nzchar(k$explain))
      if (k$type == "numeric") { expect_true(is.finite(k$answer)); expect_gte(k$tol, 0) }
      if (k$type == "mc") { expect_true(k$answer %in% k$choices); expect_gte(length(k$choices), 2) }
      if (k$type == "reject_keep") expect_true(k$answer %in% c("reject", "keep"))
      expect_equal(k$quest, id)
    }
  }
})

test_that("study_question is deterministic and honours type", {
  skip_if_no_lab()
  a <- study_question("s3", 7, lab = lab); b <- study_question("s3", 7, lab = lab)
  expect_identical(a$prompt, b$prompt); expect_identical(a$answer, b$answer)
  for (ty in c("mc", "numeric", "reject_keep")) expect_equal(study_question("beyond", 3, ty, lab = lab)$type, ty)
  expect_error(study_question("s1", 1, "reject_keep", lab = lab))
  expect_true(all(c("id", "quest", "type", "prompt", "answer", "explain") %in% names(a)))
})

test_that("the simple-regression hand calculator matches lm()", {
  set.seed(5)
  d <- study_tiny_xy(5)
  h <- d$h; m <- stats::lm(d$y ~ d$x); s <- summary(m)
  expect_equal(unname(c(h$b0, h$b1)), unname(stats::coef(m)), tolerance = 1e-10)
  expect_equal(h$r2, s$r.squared, tolerance = 1e-10)
  expect_equal(h$se, s$sigma, tolerance = 1e-10)
  expect_equal(h$se_b1, s$coefficients[2, 2], tolerance = 1e-10)
  expect_equal(h$se_b0, s$coefficients[1, 2], tolerance = 1e-10)
  expect_equal(h$t1, s$coefficients[2, 3], tolerance = 1e-10)
  expect_equal(unname(h$ci1), unname(stats::confint(m)[2, ]), tolerance = 1e-10)
  expect_equal(h$ssr + h$sse, h$sst, tolerance = 1e-10)
  expect_equal(h$F, unname(s$fstatistic[1]), tolerance = 1e-10)
})

test_that("the matrix b equals coef(lm), with matching t and F", {
  set.seed(9)
  d <- study_tiny_mlr(5); m <- d$m
  fit <- stats::lm(d$y ~ d$X[, 1] + d$X[, 2]); s <- summary(fit)
  expect_equal(unname(m$b), unname(stats::coef(fit)), tolerance = 1e-9)
  expect_equal(unname(m$se), unname(s$coefficients[, 2]), tolerance = 1e-9)
  expect_equal(unname(m$t), unname(s$coefficients[, 3]), tolerance = 1e-9)
  expect_equal(m$F, unname(s$fstatistic[1]), tolerance = 1e-9)
  expect_equal(m$tcrit, stats::qt(0.975, fit$df.residual))
  expect_equal(m$fcrit, stats::qf(0.95, 2, fit$df.residual))
  X <- cbind(c(1, 2, 3, 4), c(1, 1, 2, 3)); y <- c(5, 6.1, 8, 9.5)
  s5 <- study_mlr(X, y)
  expect_equal(round(s5$b, 2), c(3.3, 1.17, 0.53))
  expect_equal(round(s5$rss, 4), 0.0267)
  expect_equal(round(s5$t, 2), c(16.5, 5.32, 1.78), tolerance = 0.01)
  expect_equal(round(s5$tcrit, 3), 12.706)
})

test_that("the generated Section 4 question answers equal the matrix solution", {
  skip_if_no_lab()
  for (seed in 1:10) {
    q <- study_make("s4", lab, seed)
    b <- num_in(sub(".*b = \\[([^]]*)\\].*", "\\1", q[[3]]$explain))
    expect_equal(q[[3]]$answer, b[2], tolerance = 0.01)
    expect_equal(q[[4]]$answer, b[3], tolerance = 0.01)
  }
})

test_that("reject or keep answers follow qt and qf", {
  skip_if_no_lab()
  for (seed in 1:25) {
    for (id in c("s3", "s5")) for (q in study_make(id, lab, seed)) if (q$type == "reject_keep") {
      v <- num_in(q$prompt)
      tcs <- regmatches(q$prompt, regexec("t = (-?[0-9]+(?:\\.[0-9]+)?).* t_critical = ([0-9]+(?:\\.[0-9]+)?)", q$prompt))[[1]]
      expect_equal(q$answer, if (abs(as.numeric(tcs[2])) > as.numeric(tcs[3])) "reject" else "keep")
    }
    for (q in study_make("s6", lab, seed)) {
      if (q$type == "reject_keep") {
        m <- regmatches(q$prompt, regexec("F = ([0-9,]+(?:\\.[0-9]+)?) and F_critical = ([0-9,]+(?:\\.[0-9]+)?)", q$prompt))[[1]]
        expect_equal(q$answer, if (as.numeric(gsub(",", "", m[2])) > as.numeric(gsub(",", "", m[3]))) "reject" else "keep")
      }
      if (q$type == "numeric" && grepl("F_critical", q$prompt)) {
        df <- as.numeric(sub(".*\\(2, ([0-9]+)\\).*", "\\1", q$prompt))
        expect_equal(q$answer, stats::qf(0.95, 2, df))
      }
    }
    for (q in study_make("s3", lab, seed)) if (q$type == "numeric" && grepl("t_critical for", q$prompt)) {
      df <- as.numeric(sub(".*df = n . 2 = ([0-9]+).*", "\\1", q$prompt))
      expect_equal(q$answer, stats::qt(0.975, df))
    }
  }
})

test_that("anova and lab questions are computed from the data", {
  skip_if_no_lab()
  rv <- study_make("revision", lab, 4)
  an <- Filter(function(q) q$type == "reject_keep", rv)[[1]]
  expect_true(an$answer %in% c("reject", "keep"))
  bd <- study_make("beyond", lab, 2)
  vif <- bd[[1]]; hi <- names(which.max(lab$diagnostics$mlr$vif))
  expect_equal(names(vif$choices)[match(vif$answer, vif$choices)], hi)
  lg <- bd[[5]]; expect_gt(lg$answer, 0); expect_lt(lg$answer, 1)
  s1 <- study_make("s1", lab, 2)[[6]]
  r2 <- vapply(PREDICTORS, function(p) summary(stats::lm(stats::reformulate(p, "Response_Time"), lab$stable))$r.squared, 0)
  expect_equal(names(s1$choices)[match(s1$answer, s1$choices)], names(which.max(r2)))
})

test_that("answers are checked with their tolerance", {
  q <- list(type = "numeric", answer = 2.5, tol = 0.05, unit = "")
  expect_true(study_check(q, 2.52)$correct)
  expect_false(study_check(q, 2.6)$correct)
  expect_false(study_check(q, NA)$valid)
  m <- list(type = "mc", answer = "b", choices = c("X" = "a", "Y" = "b"))
  expect_true(study_check(m, "b")$correct); expect_false(study_check(m, "a")$correct)
  expect_equal(study_check(m, "a")$answer_text, "Y")
  r <- list(type = "reject_keep", answer = "reject")
  expect_true(study_check(r, "reject")$correct); expect_equal(study_check(r, "keep")$answer_text, "Reject H0")
})

test_that("the speed cards and model rounds are decided by code", {
  skip_if_no_lab()
  set.seed(3)
  for (i in 1:60) {
    c <- study_speed_card()
    expect_equal(c$answer, if (abs(c$stat) > c$crit) "reject" else "keep")
    if (c$kind == "t") expect_equal(c$crit, round(stats::qt(0.975, c$df), 3))
  }
  r <- study_model_round(lab)
  expect_length(r$label, 4)
  expect_equal(r$winner, which.min(r$mape))
  expect_true(study_knee_score(81, 81.5, c(80, 82))$inside)
  expect_equal(study_knee_score(70, 81.5, c(80, 82))$score, 0)
})

test_that("XP, streak, level, stars and daily goal maths", {
  expect_equal(c(study_streak_mult(1), study_streak_mult(3), study_streak_mult(5), study_streak_mult(8)), c(1, 1.5, 2, 2.5))
  expect_equal(study_xp_award(TRUE, 1)$total, 10)
  expect_equal(study_xp_award(TRUE, 3)$total, 15); expect_equal(study_xp_award(TRUE, 3)$bonus, 5)
  expect_equal(study_xp_award(TRUE, 8)$total, 25)
  expect_equal(study_xp_award(FALSE, 0)$total, 0)
  expect_equal(study_level(0)$name, "Cold"); expect_equal(study_level(79)$name, "Cold")
  expect_equal(study_level(80)$name, "Warm"); expect_equal(study_level(380)$name, "Boil")
  expect_equal(study_level(9999)$name, "Full steam"); expect_equal(study_level(9999)$pct, 100)
  expect_equal(study_level(140)$pct, 50); expect_equal(study_level(140)$to_go, 60)
  expect_equal(c(study_stars(2, 6), study_stars(3, 6), study_stars(5, 6), study_stars(6, 6), study_stars(0, 0)), c(0, 1, 2, 3, 0))
  expect_equal(DAILY_GOAL, 10)
})

test_that("state survives JSON, answers feed XP and review, badges are earned", {
  skip_if_no_lab()
  s <- study_state_new()
  q <- study_make("s4", lab, 11)[[1]]
  r1 <- study_record_answer(s, q, FALSE, 0, today = "2026-12-13")
  expect_equal(r1$state$xp, 0); expect_length(r1$state$review, 1); expect_equal(r1$state$wrong, 1)
  r2 <- study_record_answer(r1$state, q, TRUE, 1, today = "2026-12-13")
  expect_equal(r2$state$xp, 10); expect_length(r2$state$review, 0)
  expect_equal(r2$state$daily$correct, 1)
  back <- study_state_parse(study_state_json(r1$state))
  expect_equal(back$review[[1]]$seed, 11); expect_equal(back$wrong, 1)
  expect_equal(study_state_parse("not json")$xp, 0)
  rb <- study_rebuild(q$quest, q$seed, q$index, lab)
  expect_identical(rb$answer, q$answer)
  f <- study_finish_quest(s, "s4", 5, 6); f <- study_finish_quest(f, "s4", 3, 6)
  expect_equal(f$quests$s4$best, 5); expect_equal(study_quest_stars(f, "s4"), 2L)
  expect_true("matrix_maker" %in% study_earned(f))
  f$h0_correct <- 5; expect_true("reject_h0" %in% study_earned(f))
  aw <- study_award_badges(f); expect_true(all(c("matrix_maker", "reject_h0") %in% aw$state$badges))
  expect_length(study_award_badges(aw$state)$new, 0)
  d <- study_touch_day(study_state_new(), "2026-12-10")
  expect_equal(study_touch_day(d, "2026-12-11")$days, 2)
  expect_equal(study_touch_day(d, "2026-12-12")$days, 2)
  expect_equal(study_touch_day(d, "2026-12-14")$days, 1)
})

test_that("Leitner boxes move up on a right answer, back to 1 on a wrong one", {
  skip_if_no_lab()
  q <- study_make("s2", lab, 5)[[2]]
  s <- study_state_new()
  t0 <- "2026-12-01"
  s <- study_card_update(s, q, TRUE, t0); expect_equal(s$cards[["s2#2"]]$box, 2); expect_equal(s$cards[["s2#2"]]$due, "2026-12-02")
  s <- study_card_update(s, q, TRUE, t0); expect_equal(s$cards[["s2#2"]]$box, 3); expect_equal(s$cards[["s2#2"]]$due, "2026-12-04")
  s <- study_card_update(s, q, TRUE, t0); s <- study_card_update(s, q, TRUE, t0); s <- study_card_update(s, q, TRUE, t0)
  expect_equal(s$cards[["s2#2"]]$box, 5); expect_equal(s$cards[["s2#2"]]$due, "2026-12-15")
  expect_equal(STUDY_BOX_DAYS, c(0, 1, 3, 7, 14))
  expect_length(study_due_cards(s, "2026-12-14"), 0); expect_length(study_due_cards(s, "2026-12-15"), 1)
  s <- study_card_update(s, q, FALSE, t0); expect_equal(s$cards[["s2#2"]]$box, 1)
  expect_equal(study_due_cards(s, t0), "s2#2")
  back <- study_state_parse(study_state_json(s)); expect_equal(back$cards[["s2#2"]]$box, 1)
  r <- study_record_answer(study_state_new(), q, FALSE, 0, today = t0)
  expect_equal(r$state$xp, 0); expect_equal(r$award$total, 0)
  s$sim <- 3; expect_equal(study_today_eff(s, "2026-12-10"), "2026-12-13")
})

test_that("the tutor falls back to the stored explanation and never shows a key", {
  withr_env <- Sys.getenv(c("LAB_OFFLINE", "ANTHROPIC_API_KEY", "LAB_LLM_BASE_URL", "LAB_LLM_API_KEY", "LAB_LLM_MODEL", "LAB_FAKE_LLM"), names = TRUE)
  on.exit(do.call(Sys.setenv, as.list(withr_env)), add = TRUE)
  Sys.setenv(LAB_OFFLINE = "1", LAB_FAKE_LLM = "")
  ex <- "t = 1.95 / 0.05 = 39, which is above 3.182."
  r <- tutor_explain("Find t.", "12", "39", ex)
  expect_equal(as.character(r), ex); expect_equal(tutor_source(r), "offline")
  a <- tutor_ask("why n - 2?", "s2")
  expect_match(as.character(a), "S.E = sqrt", fixed = TRUE)
  expect_match(as.character(tutor_ask("  ", "s2")), "Type a question")

  Sys.setenv(LAB_OFFLINE = "", LAB_FAKE_LLM = "", ANTHROPIC_API_KEY = "sk-secret-123",
             LAB_LLM_BASE_URL = "", LAB_LLM_API_KEY = "", LAB_LLM_MODEL = "")
  expect_equal(tutor_backend(), "claude")
  Sys.setenv(LAB_LLM_BASE_URL = "https://gw.example/v1", LAB_LLM_API_KEY = "gw-secret-456", LAB_LLM_MODEL = "m")
  expect_equal(tutor_backend(), "gateway")

  seen <- NULL
  good <- function(body) { seen <<- body; list(content = list(list(type = "text", text = "Your t used the wrong S.E. Use 1.95 / 0.05 = 39 and compare with 3.182.")), stop_reason = "end_turn") }
  r <- tutor_explain("Find t.", "12", "39", ex, transport = good, mode = "claude")
  expect_match(as.character(r), "wrong S.E"); expect_equal(tutor_source(r), "claude")
  expect_null(seen$tools); expect_length(seen$messages, 1)
  expect_false(grepl("secret", jsonlite::toJSON(seen, auto_unbox = TRUE)))
  bad <- function(body) list(content = list(list(type = "text", text = "The answer is 47.3 so you were close.")))
  r <- tutor_explain("Find t.", "12", "39", ex, transport = bad, mode = "gateway")
  expect_equal(as.character(r), ex); expect_equal(tutor_source(r), "offline")
  boom <- function(body) stop("HTTP 500 for key sk-secret-123")
  r <- tutor_explain("Find t.", "12", "39", ex, transport = boom, mode = "claude")
  expect_equal(as.character(r), ex); expect_false(grepl("secret", paste(as.character(r), tutor_source(r))))
  expect_true(tutor_numbers_ok("t is 39.0", "t = 39")); expect_false(tutor_numbers_ok("t is 40", "t = 39"))
})

test_that("the Study module answers a question and XP goes up", {
  skip_if_no_lab()
  expect_s3_class(study_ui("study"), c("shiny.tag", "shiny.tag.list"))
  shiny::testServer(study_server, args = list(lab = lab), {
    session$setInputs(q_s1 = 1)
    r <- run(); expect_equal(r$quest, "s1"); expect_equal(state()$xp, 0)
    for (o in c("header", "map", "card", "feedback", "badges")) expect_error(output[[o]], NA)
    q <- r$qs[[1]]
    do.call(session$setInputs, stats::setNames(list(q$answer), paste0("num_", r$serial)))
    session$setInputs(check = 1)
    expect_equal(state()$xp, 10); expect_equal(streak(), 1); expect_equal(state()$correct, 1)
    expect_true("first_sip" %in% state()$badges)
    expect_match(output$feedback$html, "Correct", fixed = TRUE)
    session$setInputs(next_q = 1)
    r <- run(); q2 <- r$qs[[2]]
    do.call(session$setInputs, stats::setNames(list(q2$answer + 100), paste0("num_", r$serial)))
    session$setInputs(check = 2)
    expect_equal(state()$xp, 10); expect_equal(streak(), 0); expect_length(state()$review, 1)
    expect_match(output$feedback$html, "Explain my mistake", fixed = TRUE)
    session$setInputs(next_q = 2)
    for (k in 3:5) {
      r <- run(); q <- r$qs[[r$i]]
      resp <- if (q$type == "mc") q$answer else q$answer
      id <- if (q$type == "mc") paste0("mc_", r$serial) else paste0("num_", r$serial)
      do.call(session$setInputs, stats::setNames(list(resp), id))
      session$setInputs(check = 10 + k)
      session$setInputs(next_q = 10 + k)
    }
    expect_gt(state()$xp, 10)
    expect_gte(length(study_due_cards(state(), study_today_eff(state()))), 1)
    session$setInputs(q_review = 1)
    expect_equal(run()$quest, "review"); expect_true(all(vapply(run()$qs, function(q) isTRUE(q$review), TRUE)))
    session$setInputs(sim_days = 1); expect_equal(state()$sim, 3)
    session$setInputs(rd_acc = TRUE, rd_start = 1)
    expect_true(rd$acc)
    session$setInputs(rd_start = 2)
    expect_true(rd$active)
    expect_equal(session$getReturned()$state()$xp, state()$xp)
  })
})

test_that("the course map's Practise links hand the Study tab a quest", {
  skip_if_no_lab()
  rows <- course_rows(lab)
  expect_true(all(rows$lectures$quest %in% study_quests()$id))
  shiny::testServer(course_server, args = list(lab = lab), {
    session$setInputs(pr_s4 = 1)
    expect_equal(go()$tab, "study"); expect_equal(go()$quest, "s4")
    session$setInputs(pr_rev_anova = 1)
    expect_equal(go()$quest, "revision")
    expect_match(output$lectures$html, "Practise", fixed = TRUE)
  })
})
