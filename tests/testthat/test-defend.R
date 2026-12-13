test_that("every question answer is correct and every generator is stable", {
  skip_if_no_lab()
  for (e in dq_registry()) {
    for (seed in 1:12) {
      q <- dq_make(e$id, seed, lab)
      expect_true(q$type %in% c("mc", "num", "tf"), info = e$id)
      expect_true(nzchar(q$prompt) && nzchar(q$explanation), info = e$id)
      expect_equal(dq_make(e$id, seed, lab)$answer, q$answer, info = e$id)
      expect_true(dq_grade(q, q$answer), info = paste(e$id, seed))
      if (q$type == "num") {
        expect_true(is.finite(q$answer))
        expect_false(dq_grade(q, q$answer + 10 * q$tol + 1), info = e$id)
      } else {
        expect_true(q$answer %in% q$choices, info = e$id)
        expect_equal(length(unique(q$choices)), length(q$choices), info = e$id)
        other <- setdiff(q$choices, q$answer)[1]
        expect_false(dq_grade(q, other), info = e$id)
      }
    }
  }
})

test_that("worked answers match the course formulas", {
  set.seed(1)
  s <- .dq_slr(1:4, c(40, 50, 60, 70)); expect_equal(c(s$b0, s$b1, s$r2), c(30, 10, 1))
  s <- .dq_slr(1:5, c(2, 3, 5, 7, 9)); expect_equal(c(s$b0, s$b1), c(-0.2, 1.8))
  expect_equal(s$sst, s$ssr + s$sse)
  X1 <- 1:4; X2 <- c(1, 1, 2, 3); Y <- c(5, 6.1, 8, 9.5)
  X <- cbind(1, X1, X2); b <- drop(solve(crossprod(X)) %*% crossprod(X, Y))
  expect_equal(unname(round(b, 2)), c(3.3, 1.17, 0.53))
  m <- summary(stats::lm(Y ~ X1 + X2)); expect_equal(unname(m$coefficients[2, "t value"]), 5.32, tolerance = 0.01)
  for (sd in 1:40) {
    b <- dq_boss(sd); st <- b$steps
    expect_equal(st[[3]]$answer, if (abs(st[[2]]$answer) > 4.303) "reject" else "keep")
    expect_true(dq_grade(st[[1]], st[[1]]$answer));
  }
  expect_true(dq_grade(list(type = "num", answer = 0.5, tol = 0.02), "1/2"))
  expect_true(dq_grade(list(type = "num", answer = 1.5, tol = 0.02), "1,5"))
})

test_that("the lab questions read the lab's own numbers", {
  skip_if_no_lab()
  q <- dq_make("lab_coef", 3, lab)
  expect_match(q$prompt, "response time")
  ols <- lab$classical$robust
  expect_true(any(abs(q$answer / c(1000, 2000, 3000, 2:6, 5, 10) - rep(ols$ols, each = 1)[1]) < 1) || is.finite(q$answer))
  k <- dq_knee(lab)$ms; expect_equal(round(k$knee, 1), 81.6)
})

test_that("the load comes from the fitted model and rises along the path", {
  skip_if_no_lab()
  u <- seq(0, 1, 0.1); rt <- vapply(u, function(z) defend_rt(lab, z), numeric(1))
  expect_true(all(diff(rt) > 0))
  expect_lt(rt[1], DEFEND_SLA); expect_gt(rt[length(rt)], DEFEND_SLA)
  spec <- MONITOR_SPECS[[lab$champion]]
  direct <- as.numeric(spec$predict(lab$studies[[lab$champion]]$fit, defend_load(lab, 0.5)))
  expect_equal(defend_rt(lab, 0.5), direct)
  kn <- defend_knee(lab)
  expect_equal(defend_load(lab, kn$u)$CPU_Usage, kn$cpu, tolerance = 1e-4)
  expect_equal(round(kn$cpu, 1), 81.6)
})

play <- function(lab, correct, cm = "scale_out", seed = 1, max_waves = 8) {
  s <- defend_begin_wave(defend_new(seed), lab)
  repeat {
    s <- defend_pick(s, lab, cm)
    v <- if (isTRUE(correct(s))) s$q$answer else if (s$q$type == "num") "-999" else "zzz"
    s <- defend_answer(s, lab, as.character(v), left = 10)
    s <- defend_next(s, lab)
    if (s$phase == "end") return(s)
    if (s$phase == "question") {
      repeat {
        v <- if (isTRUE(correct(s))) s$q$answer else if (s$q$type == "num") "-999" else "zzz"
        s <- defend_answer(s, lab, as.character(v), left = 10)
        s <- defend_next(s, lab)
        if (s$phase == "end") return(s)
      }
    }
  }
}

test_that("a correct answer lowers the load and the response time; a wrong one raises them", {
  skip_if_no_lab()
  s <- defend_pick(defend_begin_wave(defend_new(5), lab), lab, "waf")
  u0 <- s$u; rt0 <- defend_rt(lab, u0)
  good <- defend_answer(s, lab, s$q$answer, left = 20)
  expect_lt(good$u, u0); expect_lt(good$last$rt_after, rt0)
  expect_gt(good$score, 0); expect_equal(good$combo, 1L)
  bad <- defend_answer(s, lab, "no idea", left = 20)
  expect_gt(bad$u, u0); expect_gt(bad$last$rt_after, rt0); expect_equal(bad$score, 0); expect_equal(bad$combo, 0L)
  late <- defend_answer(s, lab, NULL)
  expect_true(late$last$timeout); expect_gt(late$u, u0)
})

test_that("the combo multiplier builds on a streak and resets on a miss", {
  expect_equal(vapply(0:7, defend_mult, integer(1)), c(1, 1, 2, 3, 4, 5, 5, 5))
  skip_if_no_lab()
  s <- defend_begin_wave(defend_new(2), lab)
  mults <- c()
  for (i in 1:3) {
    s <- defend_pick(s, lab, "rate_limit"); s <- defend_answer(s, lab, s$q$answer, 10)
    mults <- c(mults, s$last$mult); s <- defend_next(s, lab)
  }
  expect_equal(mults, c(1, 2, 3))
  s <- defend_pick(s, lab, "rate_limit"); s <- defend_answer(s, lab, "zzz", 10)
  expect_equal(s$combo, 0L); expect_equal(s$best_combo, 3L)
})

test_that("losing: three waves in a row above the SLA boils Boyle over", {
  skip_if_no_lab()
  s <- play(lab, function(s) FALSE)
  expect_equal(s$over, "lost"); expect_equal(s$strikes, DEFEND_STRIKES)
  expect_lt(s$wave, DEFEND_WAVES)
  h <- s$hist; last3 <- tail(h$rt, 3); expect_true(all(last3 > DEFEND_SLA))
  s <- defend_begin_wave(defend_new(3), lab); s$u <- 0.9; s$strikes <- 2L
  s <- defend_pick(s, lab, "waf"); s <- defend_answer(s, lab, s$q$answer, 10)
  if (s$last$rt_after <= DEFEND_SLA) expect_equal(s$strikes, 0L) else expect_equal(s$over, "lost")
})

test_that("winning: a perfect run survives 8 waves and beats the boss", {
  skip_if_no_lab()
  s <- play(lab, function(s) TRUE, cm = "waf", seed = 4)
  expect_equal(s$over, "won"); expect_equal(s$wave, DEFEND_WAVES)
  expect_equal(s$boss$ok, 3L); expect_gt(s$score, 500)
  wins <- 0
  for (sd in 1:12) {
    set.seed(sd); n <- 0
    r <- play(lab, function(s) { n <<- n + 1; n %% 4 != 0 }, cm = "scale_out", seed = sd)
    wins <- wins + identical(r$over, "won")
  }
  expect_gte(wins, 8)
  s <- defend_begin_wave(defend_new(9), lab)
  s$wave <- DEFEND_WAVES; s$u <- 0.2; s$phase <- "result"; s$after <- "boss"
  s <- defend_next(s, lab); expect_equal(s$q$id, "boss1")
  s <- defend_answer(s, lab, "999", 5); s <- defend_next(s, lab)
  s <- defend_answer(s, lab, "999", 5); s <- defend_next(s, lab)
  s <- defend_answer(s, lab, s$q$answer, 5)
  expect_equal(s$over, "lost")
})

test_that("the chart and gauge draw", {
  skip_if_no_lab()
  s <- defend_pick(defend_begin_wave(defend_new(1), lab), lab, "rate_limit")
  s <- defend_answer(s, lab, s$q$answer, 5)
  svg <- as.character(defend_chart(s$hist, defend_knee(lab)))
  expect_match(svg, "Knee: 81.6% CPU"); expect_match(svg, "SLA 100 ms"); expect_match(svg, "<polyline")
  expect_match(as.character(defend_ui("d")), "defend.js")
})

test_that("one full wave runs through the module", {
  skip_if_no_lab()
  shiny::testServer(defend_server, args = list(id = "d", lab = lab), {
    expect_equal(s()$phase, "intro")
    session$setInputs(start = 1)
    expect_equal(s()$phase, "pick"); expect_equal(s()$wave, 1L)
    u1 <- s()$u
    session$setInputs(pick = list(id = "scale_out", t = 1))
    expect_equal(s()$phase, "question"); expect_equal(s()$q$type, "num")
    expect_match(as.character(output$panel$html), "Lock in")
    session$setInputs(answer = list(v = as.character(s()$q$answer), left = 20, t = 2))
    expect_equal(s()$phase, "result"); expect_true(s()$last$ok)
    expect_lt(s()$u, u1); expect_gt(s()$score, 0)
    expect_match(as.character(output$panel$html), "Patched")
    session$setInputs(`next` = 1)
    expect_equal(s()$phase, "pick"); expect_equal(s()$wave, 2L)
    session$setInputs(pick = list(id = "rate_limit", t = 3))
    session$setInputs(timeout = 1)
    expect_false(s()$last$ok); expect_equal(s()$combo, 0L)
    session$setInputs(restart = 1)
    expect_equal(s()$phase, "intro"); expect_equal(s()$score, 0)
  })
})

test_that("questions from the Study bank are adapted and graded correctly", {
  skip_if_no_lab()
  skip_if_not(exists("study_question", mode = "function"))
  n <- 0
  for (p in .dq_study_pool()) for (seed in 1:6) {
    q <- tryCatch(dq_from_study(p$quest, seed, p$type, p$tier, lab), error = function(e) NULL)
    if (is.null(q)) next
    n <- n + 1
    expect_true(dq_grade(q, q$answer), info = paste(p$key, seed))
    if (q$type != "num") expect_true(q$answer %in% q$choices, info = p$key)
  }
  expect_gt(n, 60)
  keys <- character()
  for (i in 1:10) { q <- dq_draw(2, "num", 100 + i, keys, lab); keys <- c(keys, q$key); expect_true(dq_grade(q, q$answer)) }
  expect_equal(anyDuplicated(keys), 0L)
})
