test_that("coefficient table matches summary() and confint(), with the decision rule", {
  skip_if_no_lab()
  d <- lab$stable
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  ct <- course_coef_table(d)
  expect_equal(ct$table$estimate, unname(coef(m)))
  expect_equal(ct$table$se, unname(summary(m)$coefficients[, 2]))
  expect_equal(ct$table$t, unname(summary(m)$coefficients[, 3]))
  expect_equal(ct$table$p, unname(summary(m)$coefficients[, 4]))
  expect_equal(unname(as.matrix(ct$table[, c("lower", "upper")])), unname(confint(m)))
  expect_equal(ct$table$lower, ct$table$estimate - ct$table$t_crit * ct$table$se)
  expect_equal(ct$table$t_crit, rep(qt(0.975, 361 - 4 - 1), 5))
  expect_equal(ct$table$reject, abs(ct$table$t) > qt(0.975, 356))
  expect_equal(ct$table$reject, ct$table$p < 0.05)
  expect_equal(ct$strongest, "Active_Connections")
  expect_match(ct$sentence, "Active connections")
})

test_that("ANOVA table: SST = SSR + SSE, F, R-squared and p match summary()", {
  skip_if_no_lab()
  d <- lab$stable
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  s <- summary(m)
  a <- course_anova(d)
  expect_equal(a$sst, a$ssr + a$sse)
  expect_equal(a$sse, sum(resid(m)^2))
  expect_equal(a$F, unname(s$fstatistic[1]))
  expect_equal(c(a$df1, a$df2), unname(s$fstatistic[2:3]))
  expect_equal(a$r2, s$r.squared)
  expect_equal(a$adj_r2, s$adj.r.squared)
  expect_equal(a$msr, a$ssr / 4)
  expect_equal(a$mse, s$sigma^2)
  expect_equal(a$F_crit, qf(0.95, 4, 356))
  expect_equal(a$p, pf(a$F, 4, 356, lower.tail = FALSE))
  expect_true(a$reject)
  expect_equal(a$table$df, c(4, 356, 360))
})

test_that("matrix solution b = (X'X)^-1 X'Y equals coef(lm)", {
  skip_if_no_lab()
  d <- lab$stable
  mx <- course_matrix(d)
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  expect_equal(drop(mx$b), coef(m), tolerance = 1e-8)
  expect_lt(mx$max_diff, 1e-6)
  expect_equal(dim(mx$XtX), c(5, 5))
  expect_equal(dim(mx$XtY), c(5, 1))
  expect_equal(mx$XtX[1, 1], nrow(d))
  expect_equal(unname(mx$XtX %*% mx$XtX_inv), diag(5), tolerance = 1e-6)
  se <- sqrt(course_anova(d)$mse * diag(mx$XtX_inv))
  expect_equal(unname(se), course_coef_table(d)$table$se, tolerance = 1e-6)
})

test_that("confidence band sits inside the prediction band and matches predict()", {
  skip_if_no_lab()
  d <- lab$stable
  b <- course_bands(d)
  g <- b$grid
  expect_true(all(g$pi_lwr < g$ci_lwr & g$ci_upr < g$pi_upr))
  expect_true(all(g$ci_lwr < g$fit & g$fit < g$ci_upr))
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  nd <- as.data.frame(lapply(d[PREDICTORS], mean)); nd$CPU_Usage <- g$x[10]
  expect_equal(unname(predict(m, nd, interval = "prediction")[, c("lwr", "upr")]), unname(c(g$pi_lwr[10], g$pi_upr[10])))
  expect_gt(b$pi_width_mid, b$ci_width_mid)
})

test_that("simple regression matches lm() and cor()", {
  skip_if_no_lab()
  d <- lab$stable
  s <- course_simple(d)
  m <- lm(Response_Time ~ Packet_Rate, d)
  expect_equal(s$slope, unname(coef(m)[2]))
  expect_equal(s$t, unname(summary(m)$coefficients[2, 3]))
  expect_equal(s$p, unname(summary(m)$coefficients[2, 4]))
  expect_equal(s$r^2, s$r2)
  expect_equal(c(s$lower, s$upper), unname(confint(m)[2, ]))
  expect_lt(s$r2, 0.05)
  expect_true(s$verdict %in% c("not significant", "significant but not useful"))
})

test_that("extra diagnostics match lmtest, kappa and the WLS refit improves Breusch-Pagan", {
  skip_if_no_lab()
  d <- lab$stable
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  dg <- course_diagnostics(d)
  expect_equal(dg$dw, unname(lmtest::dwtest(m)$statistic))
  expect_equal(dg$bp, unname(lmtest::bptest(m)$statistic))
  expect_equal(dg$white_df, 14)
  expect_gt(dg$white, dg$bp)
  expect_equal(dg$condition_number, kappa(scale(as.matrix(d[PREDICTORS])), exact = TRUE))
  expect_lt(dg$condition_number, 30)
  w <- course_wls(d)
  expect_lt(w$bp_after, w$bp_before)
  expect_gt(w$bp_after_p, 0.05)
  expect_lt(w$bp_before_p, 0.05)
  expect_equal(nrow(w$table), 5)
  expect_true(all(is.finite(w$table$se_wls)))
})

test_that("the module renders every output", {
  skip_if_no_lab()
  expect_s3_class(basics_ui("basics"), "shiny.tag.list")
  shiny::testServer(basics_server, args = list(lab = lab), {
    for (o in c("coef", "coef_note", "anova", "matrix", "matrix_line", "bands", "bands_line", "simple",
                "simple_table", "simple_line", "equation", "r2_line", "compare", "effects", "effect_verdicts", "diag", "wls", "wls_line")) {
      res <- tryCatch({ output[[o]]; "ok" }, error = function(e) conditionMessage(e))
      expect_equal(res, "ok", info = o)
    }
    expect_match(output$matrix_line, "largest absolute difference")
    expect_match(output$wls_line, "Breusch")
  })
})

test_that("effect sizes match lm() and a hand-made standardized beta", {
  skip_if_no_lab()
  d <- lab$stable
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  es <- course_effect_sizes(d)
  s <- summary(m)$coefficients[PREDICTORS, ]
  expect_equal(es$term, PREDICTORS)
  expect_equal(es$estimate, unname(s[, 1]))
  expect_equal(unname(as.matrix(es[, c("lower", "upper")])), unname(confint(m)[PREDICTORS, ]))
  z <- as.data.frame(scale(d[c("Response_Time", PREDICTORS)]))
  mz <- lm(Response_Time ~ ., z)
  expect_equal(es$beta, unname(coef(mz)[PREDICTORS]))
  expect_equal(es$partial_r2, unname(s[, 3]^2 / (s[, 3]^2 + df.residual(m))))
  expect_equal(es$t_crit, rep(qt(0.975, df.residual(m)), 4))
  expect_equal(es$p, unname(s[, 4]))
  expect_equal(es$term[es$biggest], "Packet_Rate")
  expect_equal(sum(es$biggest), 1)
})

test_that("assumption checker returns six honest rows", {
  skip_if_no_lab()
  a <- course_assumptions(lab$stable)
  expect_equal(nrow(a), 6)
  expect_true(all(a$status %in% c("ok", "watch", "fail")))
  expect_equal(a$assumption, c("Linearity", "Constant variance", "Normal residuals", "Independence",
                               "Multicollinearity", "Influential points"))
  expect_equal(a$statistic[2], course_diagnostics(lab$stable)$bp)
  expect_equal(a$status[a$assumption == "Constant variance"], "fail")
  expect_match(a$fix[2], "Weighted least squares")
  expect_equal(a$status[a$assumption == "Independence"], "ok")
  expect_true(all(nzchar(a$meaning)) && all(nzchar(a$fix)))
  vmax <- max(car::vif(lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, lab$stable)))
  expect_equal(a$statistic[5], vmax)
  expect_equal(a$status[5], if (vmax > 10) "fail" else if (vmax > 5) "watch" else "ok")
})

test_that("the effect table and the assumption checker render", {
  skip_if_no_lab()
  html <- as.character(basics_effect_table(course_effect_sizes(lab$stable)))
  expect_match(html, "Standardized β")
  expect_match(html, "Partial R²")
  expect_true(regexpr("Partial R", html) < regexpr("p-value", html))
  v <- as.character(basics_verdicts(course_effect_sizes(lab$stable)))
  expect_match(v, "Each extra open connection adds")
  expect_match(v, "the biggest effect")
  ui <- as.character(assumption_checker_ui(course_assumptions(lab$stable)))
  expect_match(ui, "The fix we used")
  expect_match(ui, "Weighted least squares")
  expect_match(ui, "Fail")
  shiny::testServer(basics_server, args = list(lab = lab), {
    expect_match(as.character(output$effects$html), "Effect in real units")
    expect_match(as.character(output$effect_verdicts$html), "biggest effect")
  })
})

test_that("equation, verbal R2, four sentences and the S.E. comparison are live", {
  skip_if_no_lab()
  d <- lab$stable
  m <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, d)
  eq <- course_equation(d)
  expect_match(eq, "^ŷ = ")
  expect_match(eq, sprintf("%s·Active_Connections", formatC(coef(m)[["Active_Connections"]], format = "g", digits = 3)), fixed = TRUE)
  expect_match(eq, "− 0.00503·Packet_Rate", fixed = TRUE)
  expect_match(course_r2_line(d), sprintf("%.1f%% of the variation", 100 * summary(m)$r.squared), fixed = TRUE)
  expect_length(course_coef_table(d)$sentences, 4)
  expect_equal(names(course_coef_table(d)$sentences), PREDICTORS)
  cmp <- course_model_compare(d)
  expect_equal(cmp$se[1], summary(m)$sigma)
  expect_equal(nrow(cmp), 3)
  expect_equal(course_anova(d)$sigma, summary(m)$sigma)
})
