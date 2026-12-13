test_that("R2 generator matches summary(lm)", {
  for (s in c(1, 7, 42)) {
    g <- arcade_gen_r2(s)
    expect_equal(g$r2, summary(lm(g$y ~ g$x))$r.squared, tolerance = 1e-12)
    expect_equal(c(g$a, g$b), unname(coef(lm(g$y ~ g$x))), tolerance = 1e-10)
  }
  expect_equal(arcade_gen_r2(5)$r2, arcade_gen_r2(5)$r2)
  expect_false(isTRUE(all.equal(arcade_gen_r2(5)$r2, arcade_gen_r2(6)$r2)))
  skip_if_no_lab()
  g <- arcade_gen_r2(3, lab, use_lab = TRUE)
  expect_equal(g$source, "lab"); expect_true(g$xlab %in% PRETTY)
  expect_equal(g$r2, summary(lm(g$y ~ g$x))$r.squared, tolerance = 1e-12)
  r <- arcade_make_round("r2", 2, 11, lab); expect_equal(r$pub$source, "lab")
  expect_null(r$pub$r2)
})

test_that("the random stream is restored after seeding", {
  set.seed(99); a <- runif(1); set.seed(99); invisible(arcade_gen_r2(1)); b <- runif(1)
  expect_equal(a, b)
})

test_that("OLS by (X'X)^-1 X'Y matches coef(lm) and the SSE is minimal", {
  g <- arcade_gen_fit(12)
  expect_equal(c(g$ols$a, g$ols$b), unname(coef(lm(g$y ~ g$x))), tolerance = 1e-9)
  expect_equal(g$ols$sse, sum(resid(lm(g$y ~ g$x))^2), tolerance = 1e-9)
  expect_equal(g$ols$sst, sum((g$y - mean(g$y))^2))
  expect_equal(g$ols$xtx, unname(crossprod(cbind(1, g$x))))
  expect_true(arcade_sse(g$x, g$y, g$ols$a + 0.1, g$ols$b) > g$ols$sse)
  expect_true(arcade_sse(g$x, g$y, g$ols$a, g$ols$b - 0.05) > g$ols$sse)
  expect_equal(g$se_b, summary(lm(g$y ~ g$x))$coefficients[2, 2], tolerance = 1e-9)
})

test_that("residual violations are detectable", {
  hits <- sapply(1:6, function(s) {
    f <- arcade_gen_resid("funnel", s); x <- f$x
    lmtest::bptest(lm(f$y ~ x))$p.value < 0.01
  })
  expect_gte(sum(hits), 5)
  f <- arcade_gen_resid("funnel", 3)
  expect_equal(f$stats$bp_p, lmtest::bptest(lm(f$y ~ f$x), studentize = TRUE)$p.value |> unname(), tolerance = 1e-8)
  nf <- arcade_gen_resid("none", 3)$stats; expect_gt(nf$bp_p, 0.001)

  cu <- sapply(1:6, function(s) arcade_gen_resid("curve", s)$stats$quad_p < 0.001); expect_gte(sum(cu), 5)
  ac <- sapply(1:6, function(s) { g <- arcade_gen_resid("autocorr", s); lmtest::dwtest(lm(g$y ~ g$x))$p.value < 0.01 })
  expect_gte(sum(ac), 5)
  g <- arcade_gen_resid("autocorr", 2); expect_equal(g$stats$dw, unname(lmtest::dwtest(lm(g$y ~ g$x))$statistic), tolerance = 1e-8)
  expect_equal(g$plot, "order")
  ou <- sapply(1:6, function(s) { g <- arcade_gen_resid("outlier", s); g$stats$cook_max > g$stats$cook_cut * 3 }); expect_gte(sum(ou), 5)
  g <- arcade_gen_resid("outlier", 4); expect_equal(g$stats$which_max, which.max(cooks.distance(lm(g$y ~ g$x))))
  expect_match(arcade_resid_explain(g), "Cook")
  expect_match(arcade_resid_explain(arcade_gen_resid("funnel", 1)), "WLS")
  expect_match(arcade_resid_explain(arcade_gen_resid("curve", 1)), "polynomial")
  expect_match(arcade_resid_explain(arcade_gen_resid("autocorr", 1)), "Durbin")
})

test_that("each round offers four choices that include the truth", {
  for (i in 1:12) {
    r <- arcade_make_round("resid", i, 5)
    ids <- vapply(r$pub$choices, function(c) c$id, "")
    expect_length(unique(ids), 4); expect_true(r$key$type %in% ids)
  }
  expect_null(arcade_make_round("resid", 1, 5)$pub$type)
})

test_that("scoring", {
  expect_equal(arcade_score_r2(0.5, 0.5), 100)
  expect_gt(arcade_score_r2(0.55, 0.5), arcade_score_r2(0.7, 0.5))
  expect_lt(arcade_score_r2(0.95, 0.1), 5)
  expect_equal(arcade_score_fit(10, 10), 100); expect_lt(arcade_score_fit(20, 10), 15)
  expect_equal(arcade_round_points(100, 0), 100); expect_equal(arcade_round_points(100, 40), 80)
  expect_equal(arcade_round_points(0, 1), 0)
  expect_equal(arcade_combo(c(90, 80, 10, 70, 70, 70))$best, 3); expect_equal(arcade_combo(c(90, 10))$current, 0)
  expect_gt(arcade_xp(800, 3, TRUE), arcade_xp(800, 3, FALSE))
  expect_gt(arcade_score_memory(8, 30), arcade_score_memory(20, 30)); expect_gte(arcade_score_memory(99, 999), 100)
  k <- arcade_make_round("fit", 1, 3)$key
  b <- arcade_check("fit", list(slope = k$ols$b, intercept = k$ols$a), k); expect_equal(b$acc, 100)
  expect_lt(arcade_check("fit", list(slope = 0, intercept = mean(k$y)), k)$acc, 60)
  rr <- arcade_make_round("resid", 1, 3)
  expect_equal(arcade_check("resid", rr$key$type, rr$key)$acc, 100)
  expect_equal(arcade_check("resid", "zzz", rr$key)$acc, 0)
})

test_that("the formula deck is consistent and every identity holds on a fitted model", {
  z <- arcade_formula_numbers()
  expect_equal(z$sst, z$ssr + z$sse); expect_equal(z$r2, summary(z$fit)$r.squared)
  expect_equal(z$mse, summary(z$fit)$sigma^2); expect_equal(z$F, unname(summary(z$fit)$fstatistic[1]))
  expect_equal(unname(z$t), unname(summary(z$fit)$coefficients[, 3])); expect_equal(unname(z$b), unname(coef(z$fit)))
  expect_equal(z$adj, summary(z$fit)$adj.r.squared); expect_equal(unname(z$ci), unname(confint(z$fit)))
  expect_equal(z$dw, unname(lmtest::dwtest(z$fit)$statistic))
  expect_equal(z$vif, 1 / (1 - summary(lm(x1 ~ x2, z$fit$model))$r.squared))
  d <- arcade_deck(4, 8)
  expect_length(d$cards, 16); expect_equal(sort(unique(vapply(d$cards, `[[`, 1, "pair"))), 1:8)
  expect_true(all(table(vapply(d$cards, `[[`, 1, "pair")) == 2))
  expect_setequal(vapply(d$cards, `[[`, "", "kind"), c("formula", "meaning"))
  expect_equal(sort(vapply(d$cards, `[[`, 1, "id")), 1:16)
  expect_length(arcade_formula_examples(), 10)
})

test_that("the Bot's accuracy and speed follow its difficulty", {
  set.seed(1)
  acc <- sapply(names(ARCADE_BOTS), function(d) mean(replicate(500, arcade_bot_pick(2L, 4, d) == 2L)))
  for (d in names(ARCADE_BOTS)) expect_lt(abs(acc[[d]] - ARCADE_BOTS[[d]]$p), 0.06)
  expect_lt(acc[["easy"]], acc[["normal"]]); expect_lt(acc[["normal"]], acc[["hard"]])
  tm <- sapply(names(ARCADE_BOTS), function(d) replicate(500, arcade_bot_time(d)))
  expect_true(all(tm[, "easy"] >= 6 & tm[, "easy"] <= 10)); expect_true(all(tm[, "hard"] <= 4))
  expect_gt(mean(tm[, "easy"]), mean(tm[, "hard"]))
  g <- arcade_gen_r2(9)
  err <- sapply(names(ARCADE_BOTS), function(d) mean(abs(replicate(500, arcade_bot_answer("r2", list(r2 = 0.5), NULL, d)) - 0.5)))
  expect_lt(err[["hard"]], err[["normal"]]); expect_lt(err[["normal"]], err[["easy"]])
  k <- arcade_make_round("fit", 1, 3)$key
  sc <- sapply(names(ARCADE_BOTS), function(d) mean(replicate(200, {
    a <- arcade_bot_answer("fit", k, NULL, d); arcade_check("fit", a, k)$acc })))
  expect_gt(sc[["hard"]], sc[["easy"]])
  r <- arcade_make_round("resid", 2, 8)
  rc <- mean(replicate(500, arcade_bot_answer("resid", r$key, r$pub, "normal") == r$key$type))
  expect_lt(abs(rc - 0.75), 0.07)
  expect_equal(arcade_diff("nonsense"), "normal")
})

test_that("the AI answers through the LLM when one answers, else returns NULL", {
  pub <- arcade_make_round("r2", 1, 3)$pub
  mk <- function(txt) function(body) list(content = list(list(type = "text", text = txt)))
  a <- arcade_ai_answer("r2", pub, mode = "claude", transport = mk("About 0.62"))
  expect_equal(a$answer, 0.62); expect_equal(a$source, "llm")
  expect_equal(arcade_ai_answer("r2", pub, mode = "claude", transport = mk("62"))$answer, 0.62)
  fp <- arcade_make_round("fit", 1, 3)$pub
  f <- arcade_ai_answer("fit", fp, mode = "claude", transport = mk("slope=1.5, intercept=2.5"))
  expect_equal(f$answer, list(slope = 1.5, intercept = 2.5))
  rp <- arcade_make_round("resid", 1, 3)$pub
  expect_equal(arcade_ai_answer("resid", rp, mode = "claude", transport = mk("C"))$answer, rp$choices[[3]]$id)
  expect_null(arcade_ai_answer("r2", pub, mode = "offline"))
  expect_null(arcade_ai_answer("r2", pub, mode = "claude", transport = function(body) stop("network down")))
  expect_null(arcade_ai_answer("r2", pub, mode = "claude", transport = mk("no idea")))
  expect_null(arcade_ai_answer("fit", fp, mode = "claude", transport = mk("hmm")))
  expect_true(nzchar(arcade_banter("win", "en"))); expect_true(nzchar(arcade_banter("win", "ar")))
})

test_that("the Arcade module deals rounds, reveals and finishes", {
  skip_if_not(exists("server_glyph"))
  Sys.setenv(LAB_OFFLINE = "1"); on.exit(Sys.unsetenv("LAB_OFFLINE"))
  shiny::testServer(arcade_server, args = list(lab = if (exists("lab") && !is.null(lab)) lab else NULL), {
    session$setInputs(cmd = list(cmd = "start", game = "r2", mode = "ai", diff = "normal", seed = 5, nonce = 1))
    expect_true("round" %in% session$returned$log())
    session$setInputs(cmd = list(cmd = "answer", value = 0.5, secs = 4, nonce = 2))
    expect_true("reveal" %in% session$returned$log())
    for (i in 2:10) {
      session$setInputs(cmd = list(cmd = "next", nonce = 3 * i))
      session$setInputs(cmd = list(cmd = "answer", value = 0.3, secs = 3, nonce = 3 * i + 1))
    }
    session$setInputs(cmd = list(cmd = "next", nonce = 999))
    expect_equal(tail(session$returned$log(), 1), "final")
    session$setInputs(cmd = list(cmd = "start", game = "match", mode = "bot", diff = "easy", seed = 5, nonce = 1000))
    expect_true("deck" %in% session$returned$log())
    session$setInputs(cmd = list(cmd = "mem_done", moves = 12, secs = 50, mine = 5, theirs = 3, nonce = 1001))
    expect_equal(tail(session$returned$log(), 1), "final")
    expect_true(session$returned$mood() %in% c("ok", "cheer", "risk"))
  })
})

test_that("overlays and payloads serialise as plain arrays", {
  for (ty in ARCADE_VIOLATIONS) {
    ov <- arcade_resid_overlay(arcade_gen_resid(ty, 2))
    for (k in c("x", "y")) if (!is.null(ov[[k]])) expect_null(names(ov[[k]]))
  }
  js <- jsonlite::toJSON(arcade_make_round("resid", 1, 3)$pub, auto_unbox = TRUE)
  expect_false(grepl("\\{\"1\"", js))
})
