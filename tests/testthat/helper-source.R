root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in sort(list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE))) source(f)
for (pkg in c("mgcv", "glmnet", "quantreg", "minpack.lm", "ranger")) loadNamespace(pkg)

lab_path <- file.path(root, "artifacts", "lab.rds")
lab <- if (file.exists(lab_path)) readRDS(lab_path) else NULL
skip_if_no_lab <- function() testthat::skip_if(is.null(lab), "artifacts/lab.rds not built")

scenario_ctx <- function(pr = 12000, bw = 70, conn = 20, cpu = 85, sla = 100, model = "gam", attack = "get_flood") {
  list(scenario = scenario_frame(pr, bw, conn, cpu), sla = sla, model = model, attack = attack)
}
