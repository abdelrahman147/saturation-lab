KNOWN_TABS <- c("overview", "console", "live", "analyst", "modellab", "classical", "diagnostics",
                "drivers", "littles", "data", "basics", "logistic", "selection")

course_render_ok <- function(output, ids) {
  for (o in ids) {
    res <- tryCatch({ output[[o]]; "ok" }, error = function(e) conditionMessage(e))
    expect_equal(res, "ok", info = o)
  }
}

all_links <- function(rows) {
  rbind(data.frame(key = rows$lectures$key, tab = rows$lectures$tab),
        data.frame(key = rows$brief$key, tab = rows$brief$tab),
        data.frame(key = rows$beyond$key, tab = rows$beyond$tab))
}

test_that("every link targets a known tab, and keys are unique", {
  skip_if_no_lab()
  links <- all_links(course_rows(lab))
  expect_true(all(links$tab %in% KNOWN_TABS))
  expect_true(all(links$tab %in% names(COURSE_TABS)))
  expect_false(anyDuplicated(links$key) > 0)
})

test_that("the three blocks cover the lectures, the brief and the extras", {
  skip_if_no_lab()
  rows <- course_rows(lab)
  expect_true(all(c("Section 1", "Section 6", "Revision", "Assignment 3") %in% rows$lectures$lecture))
  expect_equal(nrow(rows$brief), 8)
  expect_true(all(rows$brief$ok))
  expect_equal(nrow(rows$beyond), 10)
  words <- vapply(strsplit(rows$beyond$why, "\\s+"), length, integer(1))
  expect_true(all(words <= 10))
})

test_that("live numbers come from the lab, not from typed values", {
  skip_if_no_lab()
  f <- course_facts(lab)
  expect_equal(f$r2, lab$classical$criteria$r2[1])
  m <- stats::lm(stats::reformulate(PREDICTORS, "Response_Time"), lab$stable)
  fs <- summary(m)$fstatistic
  expect_equal(f$f, unname(fs[["value"]]), tolerance = 1e-3)
  expect_equal(f$se_reg, summary(m)$sigma, tolerance = 1e-3)
  expect_gt(f$f, f$f_crit)
  rows <- course_rows(lab)
  expect_match(rows$lectures$value[rows$lectures$key == "s6"], sprintf("F = %s", fmt_num(f$f, 1)), fixed = TRUE)
  expect_false(any(is.na(unlist(rows$lectures[c("value", "label")]))))
})

test_that("the course map renders and its links set go()", {
  skip_if_no_lab()
  expect_s3_class(course_ui("course"), "shiny.tag")
  shiny::testServer(course_server, args = list(lab = lab), {
    course_render_ok(output, c("lectures", "brief", "beyond", "progress"))
    expect_match(output$lectures$html, "Overall F-test", fixed = TRUE)
    expect_match(output$lectures$html, "S.E of the regression", fixed = TRUE)
    expect_match(output$brief$html, "VIF with car", fixed = TRUE)
    expect_match(output$beyond$html, "EWMA early warning", fixed = TRUE)
    expect_null(session$getReturned()$go())

    session$setInputs(go_s6 = 1)
    expect_equal(session$getReturned()$go()$tab, "basics")
    n1 <- session$getReturned()$go()$n
    session$setInputs(go_x_ewma = 1)
    expect_equal(session$getReturned()$go()$tab, "live")
    expect_gt(session$getReturned()$go()$n, n1)
    session$setInputs(go_b_pred = 1)
    expect_equal(session$getReturned()$go()$tab, "console")
    session$setInputs(go_x_logit = 1)
    expect_equal(session$getReturned()$go()$tab, "logistic")
    session$setInputs(go_x_knee = 1)
    expect_equal(session$getReturned()$go()$tab, "selection")
    expect_true(session$getReturned()$go()$tab %in% KNOWN_TABS)

    expect_match(output$progress$html, "^<span[^>]*>0 of ")
    session$setInputs(tick_s1 = TRUE, tick_s2 = TRUE)
    expect_match(output$progress$html, ">2 of ")
  })
})
