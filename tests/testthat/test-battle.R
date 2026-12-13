new_room <- function(n = 2, lab = NULL, now = 1000) {
  code <- battle_create("host-test", lab, now = now, n_questions = 3)
  pids <- character()
  for (i in seq_len(n)) pids <- c(pids, battle_join(code, paste0("P", i))$pid)
  list(code = code, pids = pids, room = battle_room(code))
}
cleanup <- function() for (cd in battle_codes()) battle_close(cd)

test_that("faster correct answers earn more, wrong earn zero, max 1000", {
  expect_equal(battle_points(TRUE, 0), 1000L)
  expect_equal(battle_points(TRUE, 20), 500L)
  expect_gt(battle_points(TRUE, 2), battle_points(TRUE, 10))
  expect_gt(battle_points(TRUE, 10), battle_points(TRUE, 19))
  expect_equal(battle_points(FALSE, 1), 0L)
  expect_equal(battle_points(NA, 1), 0L)
  expect_equal(battle_points(TRUE, -5), 1000L)
  expect_equal(battle_points(TRUE, 99), 500L)
})

test_that("nicknames are stripped of HTML, trimmed and capped at 16 characters", {
  expect_equal(battle_sanitize_name("<b>Sam</b>"), "Sam")
  expect_equal(battle_sanitize_name("<script>alert(1)</script>Eve"), "alert(1)Eve")
  expect_equal(battle_sanitize_name("  Nour   Hassan  "), "Nour Hassan")
  expect_equal(nchar(battle_sanitize_name(strrep("x", 40))), 16)
  expect_equal(battle_sanitize_name("a<img src=x onerror=1"), "aimg src=x onerr")
  expect_false(grepl("[<>\"'&]", battle_sanitize_name("<a href=\"x\">T&C 'q'</a>")))
  expect_equal(battle_sanitize_name("<i></i>"), "")
  expect_equal(battle_sanitize_name(NA), "")
  expect_equal(battle_sanitize_name(character()), "")
  expect_equal(battle_sanitize_name("a\tb\nc\001d"), "a b cd")
  expect_equal(battle_sanitize_name(paste0("ab", intToUtf8(0x200b), "cd", intToUtf8(0x202e))), "abcd")
})

test_that("rooms: create, join, leave, cap and cleanup", {
  on.exit(cleanup())
  code <- battle_create("h1", NULL, now = 1000, n_questions = 1)
  expect_match(code, "^[0-9]{4}$")
  expect_false(is.null(battle_room(code)))
  expect_null(battle_room("12a4")); expect_null(battle_room(NULL)); expect_null(battle_room("123"))

  j <- battle_join(code, "<b>Ann</b>")
  expect_true(j$ok); expect_equal(j$name, "Ann")
  expect_equal(battle_join(code, "ann")$name, "ann 2")
  expect_false(battle_join(code, "<i></i>")$ok)
  expect_false(battle_join("0000x", "Bob")$ok)
  expect_length(battle_room(code)$players, 2)

  expect_true(battle_leave(code, j$pid))
  expect_length(battle_room(code)$players, 1)
  expect_false(battle_leave(code, "nope"))

  for (i in 1:70) battle_join(code, paste0("Q", i))
  expect_equal(length(battle_room(code)$players), BATTLE_MAX_PLAYERS)
  full <- battle_join(code, "Late")
  expect_false(full$ok); expect_match(full$error, "full")

  battle_close(code)
  expect_null(battle_room(code))
  expect_false(battle_join(code, "X")$ok)
})

test_that("there is a cap on rooms and stale rooms are swept", {
  on.exit(cleanup())
  cleanup()
  codes <- character()
  for (i in seq_len(BATTLE_MAX_ROOMS)) codes <- c(codes, battle_create("h", NULL, now = 1000, n_questions = 1))
  expect_null(battle_create("h", NULL, now = 1000, n_questions = 1))
  expect_false(is.null(battle_create("h", NULL, now = 1000 + BATTLE_ROOM_TTL + 5, n_questions = 1)))
})

test_that("a round scores answers, fills the class gauge and decides the win", {
  on.exit(cleanup())
  r <- new_room(3); code <- r$code; room <- r$room
  expect_false(battle_start(battle_create("empty", NULL, now = 1000, n_questions = 1), 1000))
  expect_true(battle_start(code, now = 1000))
  expect_equal(room$phase, "question"); expect_equal(room$target, 2L)
  right <- room$questions[[1]]$correct; wrong <- if (right == 1) 2 else 1

  expect_true(battle_answer(code, r$pids[1], 1, right, now = 1002))
  expect_false(battle_answer(code, r$pids[1], 1, wrong, now = 1003))
  expect_false(battle_answer(code, r$pids[2], 2, right, now = 1003))
  expect_false(battle_answer(code, r$pids[2], 1, 9, now = 1003))
  expect_true(battle_answer(code, r$pids[2], 1, wrong, now = 1004))
  expect_false(battle_answer(code, r$pids[3], 1, right, now = 1000 + BATTLE_LIMIT + 5))
  expect_false(battle_advance(code, now = 1010))

  expect_true(battle_advance(code, now = 1000 + BATTLE_LIMIT))
  expect_equal(room$phase, "reveal")
  expect_equal(room$players[[r$pids[1]]]$score, battle_points(TRUE, 2))
  expect_equal(room$players[[r$pids[2]]]$score, 0L)
  expect_equal(room$players[[r$pids[3]]]$streak, 0L)
  expect_equal(room$players[[r$pids[1]]]$streak, 1L)
  rd <- room$rounds[[1]]
  expect_false(rd$won); expect_equal(rd$correct, 1L)
  expect_equal(room$counts[right], 1L)
  expect_equal(battle_ranks(room)[[r$pids[1]]], 1L)
})

test_that("the class wins when the gauge fills, and a perfect round needs everyone", {
  on.exit(cleanup())
  r <- new_room(3); code <- r$code; room <- r$room
  battle_start(code, now = 1000)
  right <- room$questions[[1]]$correct
  for (i in 1:3) battle_answer(code, r$pids[i], 1, right, now = 1001 + i)
  expect_true(battle_advance(code, now = 1006))
  expect_true(room$rounds[[1]]$won); expect_true(room$rounds[[1]]$perfect)
  expect_true(battle_next(code, now = 1010))
  expect_equal(room$qi, 2L); expect_equal(room$phase, "question")
  snap <- battle_snapshot("host", code, now = 1011)
  expect_equal(snap$gauge$filled, 0L)
  expect_null(snap$q$correct)
  ps <- battle_snapshot("player", code, r$pids[1], now = 1011)
  expect_null(ps$q$correct); expect_null(ps$board)
  expect_equal(ps$you$rank, 1L)
  expect_false("players" %in% names(ps))
})

test_that("a whole game ends in a final screen and a rematch resets it", {
  on.exit(cleanup())
  code <- battle_create("h", NULL, now = 1000, n_questions = 2)
  p <- battle_join(code, "Solo")$pid; room <- battle_room(code)
  battle_start(code, now = 1000); battle_answer(code, p, 1, room$questions[[1]]$correct, now = 1001)
  battle_advance(code, now = 1002); battle_next(code, now = 1003)
  battle_advance(code, now = 1003 + BATTLE_LIMIT); expect_true(battle_next(code, now = 1030))
  expect_equal(room$phase, "final")
  s <- battle_snapshot("host", code)
  expect_false(s$show_podium); expect_null(s$podium)
  battle_set_podium(code, TRUE)
  s <- battle_snapshot("host", code); expect_equal(s$podium[[1]]$name, "Solo")
  expect_true(battle_new_game(code))
  expect_equal(room$phase, "lobby"); expect_equal(room$players[[p]]$score, 0L)
})

many <- function(gen, n = 30, lab = NULL) { set.seed(42); lapply(seq_len(n), function(i) gen(lab)) }
chosen <- function(q) q$choices[q$correct]

test_that("every generator gives four distinct choices with one correct index", {
  skip_if_no_lab()
  for (nm in names(c(BQ_GENERATORS, BQ_LAB_GENERATORS))) {
    for (q in many(c(BQ_GENERATORS, BQ_LAB_GENERATORS)[[nm]], 25, lab)) {
      expect_length(q$choices, 4); expect_false(anyDuplicated(q$choices) > 0)
      expect_true(q$correct %in% 1:4); expect_true(nzchar(q$text))
    }
  }
})

test_that("simple-regression answers match lm() and matrix algebra", {
  chk <- function(gen, f, d = 2) for (q in many(gen)) {
    x <- q$args$x; y <- q$args$y; n <- length(x); m <- stats::lm(y ~ x)
    expect_equal(chosen(q), bq_fmt(f(m, x, y, n, q), d), info = q$key)
  }
  chk(bq_slope, function(m, x, y, n, q) unname(coef(m)[2]))
  chk(bq_intercept, function(m, x, y, n, q) unname(coef(m)[1]))
  chk(bq_predict, function(m, x, y, n, q) unname(predict(m, data.frame(x = q$args$x0))))
  chk(bq_sse, function(m, x, y, n, q) sum(resid(m)^2))
  chk(bq_sst, function(m, x, y, n, q) sum((y - mean(y))^2))
  chk(bq_ssr, function(m, x, y, n, q) sum((fitted(m) - mean(y))^2))
  chk(bq_r2, function(m, x, y, n, q) summary(m)$r.squared, 3)
  chk(bq_se, function(m, x, y, n, q) summary(m)$sigma, 3)
  chk(bq_seb1, function(m, x, y, n, q) summary(m)$coefficients[2, 2], 3)
  chk(bq_tstat, function(m, x, y, n, q) summary(m)$coefficients[2, 3])
})

test_that("matrix, critical-value, F and other answers are recomputed correctly", {
  for (q in many(bq_matrix)) {
    X <- cbind(1, q$args$x); b <- solve(t(X) %*% X, t(X) %*% q$args$y)
    expect_equal(chosen(q), bq_fmt(b[2], 2))
    expect_true(grepl(sprintf("X'Y = \\[%d; %d\\]", sum(q$args$y), sum(q$args$x * q$args$y)), q$text))
  }
  for (q in many(bq_xtx)) expect_equal(as.numeric(chosen(q)), if (q$args$pos == "sx") sum(q$args$x) else sum(q$args$x^2))
  for (q in many(bq_tcrit)) expect_equal(as.numeric(chosen(q)), round(qt(1 - q$args$alpha / 2, q$args$n - 2), 3))
  for (q in many(bq_fstat)) with(q$args, expect_equal(as.numeric(chosen(q)), round((ssr / k) / (sse / (n - k - 1)), 2)))
  for (q in many(bq_fcrit)) with(q$args, expect_equal(as.numeric(chosen(q)), round(qf(0.95, k, n - k - 1), 2)))
  for (q in many(bq_dfres)) with(q$args, expect_equal(as.numeric(chosen(q)), n - k - 1))
  for (q in many(bq_adjr2)) with(q$args, expect_equal(as.numeric(chosen(q)), round(1 - (1 - r2) * (n - 1) / (n - k - 1), 3)))
  for (q in many(bq_vif)) expect_equal(as.numeric(chosen(q)), round(1 / (1 - q$args$r2), 1))
  for (q in many(bq_logit_or)) expect_equal(as.numeric(chosen(q)), round(exp(q$args$b), 2))
  for (q in many(bq_logit_p)) with(q$args, expect_equal(as.numeric(chosen(q)), round(plogis(b0 + b1 * x), 2)))
  for (q in many(bq_ss_identity)) with(q$args, expect_equal(as.numeric(chosen(q)), c(SSE = sse, SSR = ssr, SST = sst)[[ask]]))
  for (q in many(bq_ci)) with(q$args, expect_true(grepl(sprintf("(%s, %s)", bq_fmt(b - qt(0.975, n - 2) * s, 2), bq_fmt(b + qt(0.975, n - 2) * s, 2)), chosen(q), fixed = TRUE)))
})

test_that("reject / keep questions decide from the numbers on screen", {
  for (q in many(bq_tdecision)) {
    tc <- qt(0.975, q$args$n - 2); rej <- abs(q$args$t) > tc
    expect_equal(startsWith(chosen(q), "Reject"), rej)
    expect_equal(grepl("bigger", chosen(q)), rej)
  }
  for (q in many(bq_fdecision)) {
    fc <- qf(0.95, q$args$k, q$args$n - q$args$k - 1)
    expect_equal(startsWith(chosen(q), "Reject"), q$args$f > fc)
  }
  for (q in many(bq_cidecision)) expect_equal(startsWith(chosen(q), "Reject"), !(q$args$lo <= 0 && q$args$hi >= 0))
})

test_that("lab questions read the lab's own results", {
  skip_if_no_lab()
  co <- bq_labfit(lab); tv <- co[, "t value"]
  for (q in many(bq_lab_t, 30, lab)) {
    expected <- switch(q$args$variant, big = names(which.max(abs(tv))), small = names(which.min(abs(tv))), neg = names(which.min(co[, "Estimate"])))
    expect_equal(chosen(q), expected)
  }
  for (q in many(bq_lab_ftest, 30, lab)) expect_equal(startsWith(chosen(q), "Reject"), q$args$F > qf(0.95, q$args$df1, q$args$df2))
  k <- saturation_knee(lab$stable, boot = 0)
  for (q in many(bq_lab_knee, 20, lab)) expect_equal(as.numeric(chosen(q)), round(if (q$args$log) k$log$knee else k$ms$knee))
  for (q in many(bq_lab_models, 20, lab)) {
    cr <- lab$classical$criteria
    expect_equal(chosen(q), if (q$args$col == "adj_r2") cr$model[which.max(cr$adj_r2)] else cr$model[which.min(cr$loo_rmse)])
  }
  q <- bq_lab_slopes(lab); expect_equal(chosen(q), lab$classical$slopes$predictor[which.min(lab$classical$slopes$p_difference)])
  q <- bq_lab_r2(lab); expect_equal(as.numeric(chosen(q)), round(100 * (1 - lab$classical$criteria$r2[1]), 1))
  q <- bq_lab_rss(lab); expect_equal(as.numeric(chosen(q)), round(100 * (1 - q$args$inter / q$args$mlr), 1))
  gs <- battle_pick_questions(8, lab)
  expect_length(gs, 8); expect_false(anyDuplicated(vapply(gs, function(g) g$key, "")) > 0)
})

test_that("a game can be built without the lab or the study bank", {
  gs <- battle_pick_questions(8, NULL)
  expect_length(gs, 8)
  expect_true(all(vapply(gs, function(g) length(g$choices) == 4, TRUE)))
})

test_that("bot accuracy and answer time follow the difficulty over 500 draws", {
  set.seed(7)
  for (lv in names(BATTLE_BOT_LEVELS)) {
    d <- lapply(1:500, function(i) battle_bot_draw(lv, correct = 3L))
    acc <- mean(vapply(d, function(x) x$choice == 3L, TRUE)); at <- vapply(d, function(x) x$at, 0)
    spec <- BATTLE_BOT_LEVELS[[lv]]
    expect_equal(acc, spec$acc, tolerance = 0.07, info = lv)
    expect_true(all(at >= spec$t[1] & at <= spec$t[2]), info = lv)
    expect_true(all(vapply(d, function(x) x$choice %in% 1:4, TRUE)))
  }
  expect_equal(BATTLE_BOT_LEVELS$easy$acc, 0.55); expect_equal(BATTLE_BOT_LEVELS$normal$acc, 0.75); expect_equal(BATTLE_BOT_LEVELS$hard$acc, 0.90)
  expect_equal(BATTLE_BOT_LEVELS$hard$t, c(2, 5)); expect_equal(BATTLE_BOT_LEVELS$normal$t, c(5, 9)); expect_equal(BATTLE_BOT_LEVELS$easy$t, c(8, 14))
})

test_that("solo: one human, 3 to 7 bots including Boyle AI, answered on timers", {
  on.exit({ cleanup(); options(battle.ai_mode = NULL) })
  options(battle.ai_mode = "offline")
  set.seed(11)
  j <- battle_create_solo("s", "Zed", NULL, n_bots = 5, now = 1000, n_questions = 2)
  room <- battle_room(j$code)
  bots <- Filter(battle_is_bot, room$players)
  expect_length(bots, 5); expect_length(room$players, 6)
  expect_true(any(vapply(bots, function(b) b$name == "Boyle AI", TRUE)))
  expect_true(all(vapply(bots, function(b) b$bot$level %in% c("easy", "normal", "hard"), TRUE)))
  expect_true(all(startsWith(setdiff(vapply(bots, function(b) b$name, ""), "Boyle AI"), "Bot ")))
  expect_false(battle_join(j$code, "Intruder")$ok)
  expect_true(battle_start(j$code, now = 1000))
  expect_false(battle_clock(j$code, now = 1001))
  expect_true(battle_clock(j$code, now = 1000 + 14.1))
  expect_equal(sum(vapply(names(room$players), function(id) !is.null(room$answers[[id]]) && battle_is_bot(room$players[[id]]), TRUE)), 5L)
  battle_answer(j$code, j$pid, 1, 1, now = 1000 + 15)
  battle_clock(j$code, now = 1000 + 15)
  expect_equal(room$phase, "reveal")
  s <- battle_snapshot("player", j$code, j$pid, lang = "en")
  expect_true(s$solo); expect_length(s$board, 6); expect_true(any(vapply(s$board, function(r) r$you, TRUE)))
  expect_false(is.null(s$counts)); expect_false(is.null(s$banter))
  ns <- vapply(1:25, function(i) { jj <- battle_create_solo("s", "A", NULL, now = 1000, n_questions = 1); length(Filter(battle_is_bot, battle_room(jj$code)$players)) }, 0L)
  expect_true(all(ns >= 3 & ns <= 7))
})

test_that("a host can add bots to fill a room, within the 60 player cap", {
  on.exit(cleanup())
  r <- new_room(1)
  expect_equal(battle_add_bots(r$room, 4, ai = TRUE), 4L)
  expect_equal(length(r$room$players), 5L)
  expect_equal(battle_add_bots(r$room, 100), 55L)
  expect_equal(length(r$room$players), BATTLE_MAX_PLAYERS)
  expect_equal(battle_add_bots(r$room, 3), 0L)
})

test_that("Boyle AI falls back to a hard bot when no LLM is configured", {
  on.exit({ cleanup(); options(battle.ai_mode = NULL, battle.ai_launcher = NULL) })
  options(battle.ai_mode = "offline", battle.ai_launcher = function(q, mode) stop("must not launch offline"))
  q <- list(text = "x = 1, 2, 3\nWhat is the slope?", choices = c("1", "2", "3", "4"))
  expect_null(battle_ai_ask(q, mode = "offline"))
  expect_null(battle_ai_ask(q))
  j <- battle_create_solo("s", "Zed", NULL, n_bots = 3, now = 1000, n_questions = 2)
  battle_start(j$code, now = 1000)
  room <- battle_room(j$code)
  ai_id <- names(Filter(function(p) isTRUE(p$bot$ai), room$players))
  expect_null(room$plans[[ai_id]]$job)
  expect_equal(room$players[[ai_id]]$bot$level, "hard")
  battle_clock(j$code, now = 1000 + 6)
  expect_false(is.null(room$answers[[ai_id]]))
  expect_lte(room$answers[[ai_id]]$t, 5)
  battle_reveal(j$code)
  expect_null(battle_snapshot("player", j$code, j$pid, lang = "en")$ai)
  set.seed(5)
  acc <- mean(vapply(1:500, function(i) battle_bot_draw("hard", 2L)$choice == 2L, TRUE))
  expect_equal(acc, 0.90, tolerance = 0.05)
})

test_that("Boyle AI answers for real through an injected model, and reveals its reason", {
  on.exit({ cleanup(); options(battle.ai_mode = NULL, battle.ai_launcher = NULL) })
  q <- list(text = "x = 1, 2, 3\nWhat is the slope?", choices = c("1", "2", "3", "4"))
  ok <- function(body) list(content = list(list(type = "text", text = "ANSWER: C\nREASON: The points rise by one each step.")))
  res <- battle_ai_ask(q, mode = "gateway", transport = ok)
  expect_equal(res$choice, 3L); expect_match(res$reason, "rise")
  bad <- function(body) stop("network down")
  expect_null(battle_ai_ask(q, mode = "gateway", transport = bad))
  junk <- function(body) list(content = list(list(type = "text", text = "I think it is probably fine.")))
  expect_null(battle_ai_ask(q, mode = "gateway", transport = junk))
  invented <- function(body) list(content = list(list(type = "text", text = "ANSWER: B\nREASON: Because 97.31 is the slope.")))
  expect_null(battle_ai_ask(q, mode = "gateway", transport = invented))

  options(battle.ai_mode = "gateway", battle.ai_launcher = function(q, mode) {
    pick <- (q$correct %% 4) + 1
    list(is_alive = function() FALSE, get_result = function() list(choice = pick, reason = "Read it off the table."), kill = function() NULL)
  })
  j <- battle_create_solo("s", "Zed", NULL, n_bots = 3, now = 1000, n_questions = 2)
  battle_start(j$code, now = 1000)
  room <- battle_room(j$code); ai_id <- names(Filter(function(p) isTRUE(p$bot$ai), room$players))
  expect_false(is.null(room$plans[[ai_id]]$job))
  battle_clock(j$code, now = 1000 + 6)
  expect_equal(room$answers[[ai_id]]$choice, (room$questions[[1]]$correct %% 4) + 1)
  battle_answer(j$code, j$pid, 1, 1, now = 1000 + 7); battle_reveal(j$code)
  s <- battle_snapshot("player", j$code, j$pid)
  expect_equal(s$ai$name, "Boyle AI"); expect_equal(s$ai$reason, "Read it off the table.")

  options(battle.ai_launcher = function(q, mode) NULL)
  j2 <- battle_create_solo("s", "Zed", NULL, n_bots = 3, now = 2000, n_questions = 2)
  battle_start(j2$code, now = 2000); r2 <- battle_room(j2$code)
  battle_clock(j2$code, now = 2000 + 6)
  expect_false(is.null(r2$answers[[names(Filter(function(p) isTRUE(p$bot$ai), r2$players))]]))
})

test_that("banter uses i18n keys when they exist and English otherwise", {
  expect_equal(battle_say("cb.no_such_key", "Fallback line", "ar"), "Fallback line")
  expect_equal(battle_say("cb.title", "Fallback", "en"), "Class battle")
  expect_false(identical(battle_say("cb.title", "Fallback", "ar"), "Fallback"))
})
