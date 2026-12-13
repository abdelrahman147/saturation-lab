make_rf <- function(preds, id = "rf", label = "Random forest (machine learning)", rung = 10) {
  list(
    id = id, label = label, rung = rung, scale = "additive", preds = preds,
    note = "Black-box benchmark (500 trees). Cannot predict beyond the slowest run it was trained on.",
    fit = function(d, seed = 13) {
      m <- ranger::ranger(lin_formula(preds), data = d[c(preds, "Response_Time")],
                          num.trees = 500, seed = seed, num.threads = 1)
      list(model = m, max_seen = max(d$Response_Time))
    },
    predict = function(fit, nd) {
      unname(stats::predict(fit$model, data = nd[preds], num.threads = 1)$predictions)
    }
  )
}
