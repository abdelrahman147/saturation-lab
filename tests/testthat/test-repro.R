test_that("repro helpers read seeds, versions and md5", {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
  s <- repro_seeds(root); expect_true(nrow(s) > 0); expect_true(any(grepl("2026", s$code)))
  v <- repro_versions(root); expect_equal(v$item[1], "R"); expect_match(v$version[1], "^[0-9]+[.]")
  m <- repro_md5(root); expect_match(m$md5[1], "^[0-9a-f]{32}$")
})
test_that("the bundle never holds secrets", {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
  tmp <- tempfile(); dir.create(tmp)
  for (d in c("scripts", "R", "data")) dir.create(file.path(tmp, d))
  for (f in c("app.R", "renv.lock", "README.md", ".Renviron", ".env", ".env.local", "R/key.pem", "R/ok.R", "scripts/a.R",
              "data/ddos_runs.csv", "data/api_token.csv", "scripts/.Renviron")) writeLines("x", file.path(tmp, f))
  fs <- repro_bundle_files(tmp)
  expect_false(any(grepl("renviron|^\\.env|\\.env|\\.pem|token", fs, ignore.case = TRUE)))
  expect_true(all(c("app.R", "renv.lock", "R/ok.R", "scripts/a.R", "data/ddos_runs.csv") %in% fs))
  z <- tempfile(fileext = ".zip"); repro_make_bundle(z, tmp)
  expect_false(any(grepl("renviron|\\.env|\\.pem|token", zip::zip_list(z)$filename, ignore.case = TRUE)))
  real <- repro_bundle_files(root); expect_false(any(vapply(real, repro_is_secret, logical(1))))
})
test_that("limitations quote the lab's numbers", {
  skip_if_no_lab()
  it <- limitations_items(lab); expect_length(it, 4)
  expect_match(it[2], "95[.]6%"); expect_match(it[3], "Breusch-Pagan.*WLS and HC3")
})
