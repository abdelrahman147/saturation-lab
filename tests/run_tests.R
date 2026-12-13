args <- commandArgs(trailingOnly = TRUE)
if ("e2e" %in% args) Sys.setenv(LAB_E2E = "1", NOT_CRAN = "true")
res <- testthat::test_dir("tests/testthat", reporter = testthat::ProgressReporter$new(show_praise = FALSE),
                          stop_on_failure = FALSE)
df <- as.data.frame(res)
cat(sprintf("\n%d test blocks, %d expectations: %d failed, %d skipped, %d warnings\n",
            nrow(df), sum(df$nb), sum(df$failed), sum(df$skipped), sum(df$warning)))
if (sum(df$failed) > 0 || any(df$error)) quit(status = 1)
