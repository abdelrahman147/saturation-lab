.rp <- function(authors, year, title, source, detail, doi, url, topic, short, relevance) {
  data.frame(authors = authors, year = as.integer(year), title = title, source = source, detail = detail,
             doi = doi, url = url, topic = topic, short = short, relevance = relevance,
             stringsAsFactors = FALSE)
}

RESEARCH_TOPICS <- c("Queueing and victim impact", "Application-layer detection", "Scalability and the knee",
                     "Tail latency", "Change points", "Conformal prediction", "Early warning")

research_papers <- function() {
  p <- rbind(
    .rp("Bhardwaj, A., Alsharabi, N., Alhamazani, K. T., & Alshammari, D.", 2026,
        "Queueing-theoretic victim-side impact modeling of distributed denial-of-service attacks",
        "International Journal of Advanced Computer Science and Applications", "17(11)",
        "10.14569/ijacsa.2026.0171165", "", RESEARCH_TOPICS[1], "Bhardwaj et al.",
        "Closed-form queueing delay misses bursty botnet traffic by 25 to 86%, so our queueing law is a benchmark, not the truth."),
    .rp("de Pedro, L., Rosu, A. M., & Lopez de Vergara, J. E.", 2023,
        "Server load estimation by Burr distribution mixture analysis of TCP SYN response time",
        "Journal of Network and Computer Applications", "218, Article 103694",
        "10.1016/j.jnca.2023.103694", "", RESEARCH_TOPICS[1], "de Pedro et al.",
        "Response time is heavy-tailed and load-dependent, which is why we model its spread and not only its mean."),
    .rp("Molnar, V., & Sabodashko, D.", 2025,
        "Pragmatic DDoS detection on AWS cloud with lightweight machine learning",
        "CEUR Workshop Proceedings", "4145, Paper 14",
        "", "https://ceur-ws.org/Vol-4145/paper14.pdf", RESEARCH_TOPICS[2], "Molnar & Sabodashko",
        "A linear detector failed under distribution shift, so we validate on an attack type the model never saw."),
    .rp("Wei, Y., Jang-Jaccard, J., Singh, A., Sabrina, F., & Camtepe, S.", 2023,
        "Classification and explanation of distributed denial-of-service (DDoS) attack detection using machine learning and Shapley additive explanation (SHAP) methods",
        "arXiv", "Article 2306.17190",
        "", "https://arxiv.org/abs/2306.17190", RESEARCH_TOPICS[2], "Wei et al.",
        "SHAP explains a DDoS classifier; we explain a regression of response time against a known mechanism."),
    .rp("Luckow, A., & Jha, S.", 2019,
        "Performance characterization and modeling of serverless and HPC streaming applications",
        "2019 IEEE International Conference on Big Data (Big Data)", "",
        "10.1109/bigdata47090.2019.9006530", "", RESEARCH_TOPICS[3], "Luckow & Jha",
        "A modern applied use of the Universal Scalability Law, the family of laws that explains why throughput stops scaling."),
    .rp("Hamann, H., & Reina, A.", 2022,
        "Scalability in computing and robotics",
        "IEEE Transactions on Computers", "71(6), 1453-1465",
        "10.1109/TC.2021.3089044", "", RESEARCH_TOPICS[3], "Hamann & Reina",
        "Theory for why a system saturates, and can even lose performance, as load or units are added."),
    .rp("Hou, Q., Park, S., Zecchin, M., Cai, Y., Yu, G., & Simeone, O.", 2024,
        "What if we had used a different app? Reliable counterfactual KPI analysis in wireless systems",
        "arXiv", "Article 2410.00150",
        "", "https://arxiv.org/abs/2410.00150", RESEARCH_TOPICS[6], "Hou et al.",
        "Predictions at load levels not seen in training need shift-aware conformal intervals; the networking precedent for our what-if slider."),
    .rp("Rafiu, H. A., Adesina, O. S., & Adekeye, K. S.", 2024,
        "Modelling the response rate of Apache web server using extreme value theory",
        "Scientific African", "23, Article e02086",
        "10.1016/j.sciaf.2024.e02086", "", RESEARCH_TOPICS[4], "Rafiu et al.",
        "A web-server precedent for modelling the tail of response time with extreme value theory."),
    .rp("Helm, M., Wiedner, F., & Carle, G.", 2022,
        "Flow-level tail latency estimation and verification based on extreme value theory",
        "2022 18th International Conference on Network and Service Management (CNSM)", "359-363",
        "10.23919/cnsm55787.2022.9964525", "", RESEARCH_TOPICS[4], "Helm et al.",
        "A template for checking a tail model on data it was not fitted to, as our stress test does."),
    .rp("Mostafavi, S., Sharma, G. P., & Gross, J.", 2023,
        "Data-driven latency probability prediction for wireless networks: Focusing on tail probabilities",
        "arXiv", "Article 2307.10648",
        "", "https://arxiv.org/abs/2307.10648", RESEARCH_TOPICS[4], "Mostafavi et al.",
        "Predicts the whole latency distribution from network parameters, the direction our quantile and Gamma models point to."),
    .rp("Fruth, M., Scherzinger, S., Mauerer, W., & Ramsauer, R.", 2022,
        "Tell-tale tail latencies: Pitfalls and perils in database benchmarking",
        "Performance Evaluation and Benchmarking (TPCTC 2021), Lecture Notes in Computer Science", "",
        "10.1007/978-3-030-94437-7_8", "", RESEARCH_TOPICS[4], "Fruth et al.",
        "Averages hide the tail and benchmark tools can distort it, which is why we report tail behaviour and not the mean alone."),
    .rp("Daly, D., Brown, W., Ingo, H., O'Leary, J., & Bradford, D.", 2020,
        "The use of change point detection to identify software performance regressions in a continuous integration system",
        "Proceedings of the ACM/SPEC International Conference on Performance Engineering (ICPE '20)", "67-75",
        "10.1145/3358960.3375791", "", RESEARCH_TOPICS[5], "Daly et al.",
        "Change-point detection replaced fixed thresholds on noisy performance data, the engineering side of our early-warning tab."),
    .rp("Kim, T., Lee, H., Kim, M., & Choi, H.", 2024,
        "Improved identification of breakpoints in piecewise regression and its applications",
        "arXiv", "Article 2408.13751",
        "", "https://arxiv.org/abs/2408.13751", RESEARCH_TOPICS[5], "Kim et al.",
        "A recent method for locating breakpoints in piecewise regression, the family our saturation knee belongs to."),
    .rp("Tibshirani, R. J., Foygel Barber, R., Candes, E. J., & Ramdas, A.", 2019,
        "Conformal prediction under covariate shift",
        "Advances in Neural Information Processing Systems", "32",
        "", "https://arxiv.org/abs/1904.06019", RESEARCH_TOPICS[6], "Tibshirani et al.",
        "Coverage can be restored when test inputs differ from training inputs, exactly our train-on-low-load, predict-high-load test."),
    .rp("Barber, R. F., Candes, E. J., Ramdas, A., & Tibshirani, R. J.", 2023,
        "Conformal prediction beyond exchangeability",
        "The Annals of Statistics", "51(2), 816-845",
        "10.1214/23-AOS2276", "", RESEARCH_TOPICS[6], "Barber et al.",
        "Bounds how much coverage is lost when data are not exchangeable, as in a live request stream."),
    .rp("Gibbs, I., & Candes, E.", 2021,
        "Adaptive conformal inference under distribution shift",
        "Advances in Neural Information Processing Systems", "34",
        "", "https://arxiv.org/abs/2106.00170", RESEARCH_TOPICS[6], "Gibbs & Candes",
        "A one-parameter online update that keeps long-run coverage while an attack ramps up."),
    .rp("Angelopoulos, A. N., Candes, E. J., & Tibshirani, R. J.", 2023,
        "Conformal PID control for time series prediction",
        "Advances in Neural Information Processing Systems", "36",
        "", "https://arxiv.org/abs/2307.16895", RESEARCH_TOPICS[6], "Angelopoulos et al.",
        "Treats the conformal score as a control signal; the same feedback idea as our EWMA early-warning detector."),
    .rp("Zhang, Z., Wang, S., Taha, A., Bou-Harb, E., & Tao, X.", 2026,
        "When time meets space: Entropy integration and dynamic threshold for adaptive DDoS detection in SDN",
        "arXiv", "Article 2608.15642",
        "", "https://arxiv.org/abs/2608.15642", RESEARCH_TOPICS[7], "Zhang et al.",
        "An EWMA threshold that freezes its baseline during an alarm, a design rule we can cite for the detector.")
  )
  p$id <- seq_len(nrow(p))
  p$link <- ifelse(nzchar(p$doi), paste0("https://doi.org/", p$doi), p$url)
  p$link_label <- ifelse(nzchar(p$doi), paste0("doi:", p$doi), sub("^https?://", "", p$url))
  p <- p[order(-p$year, p$authors), ]
  rownames(p) <- NULL
  p
}

research_apa <- function(p, html = FALSE) {
  one <- function(i) {
    r <- p[i, ]
    ttl <- sub("([^.?!])$", "\\1.", r$title)
    src <- if (html) as.character(htmltools::tags$em(r$source)) else r$source
    det <- if (nzchar(r$detail)) paste0(", ", r$detail) else ""
    if (html) {
      det <- htmltools::htmlEscape(det)
      ttl <- htmltools::htmlEscape(ttl)
      a <- htmltools::htmlEscape(r$authors)
      lnk <- sprintf("<a href=\"%s\" target=\"_blank\" rel=\"noopener\">%s</a>", r$link, htmltools::htmlEscape(r$link))
      sprintf("%s (%d). %s %s%s. %s", a, r$year, ttl, src, det, lnk)
    } else {
      sprintf("%s (%d). %s %s%s. %s", r$authors, r$year, ttl, src, det, r$link)
    }
  }
  vapply(seq_len(nrow(p)), one, character(1))
}

research_roles <- function() {
  data.frame(
    role = c("R1", "R2", "R3", "R4", "R5"),
    title = c("Lead and story", "Hand calculation", "Model comparison", "Assumptions and transforms", "Beyond the syllabus"),
    topics = c("Brief, why simulated, the console, the AI analyst, Boyle, related work",
               "b = (X'X)^-1 X'Y, SSR/SSE/SST, R², S.E, t-tests, F-test, CIs, ANOVA",
               "Polynomial, adding a variable, interactions, VIF, ridge, model ladder",
               "Residual tests, WLS, Box-Cox, GAM, influence, prediction vs confidence interval",
               "Knee, logistic regression, lasso, early warning, Course map, Study mode"),
    stringsAsFactors = FALSE)
}

research_numbers <- function(lab) {
  f <- course_facts(lab)
  st <- lab$stable
  ft <- lab$classical$ftests
  fc <- ft[grepl("^Is curvature needed", ft$question), , drop = FALSE][1, ]
  kn <- saturation_knee(st, boot = 0)$ms
  lg <- logistic_models(lab)$attack
  cs <- lab$coverage_splits
  champ <- lab$champion
  cov_of <- function(band) cs$mean_coverage[cs$model == champ & cs$method == "Conformal" & cs$band == band][1]
  xm <- lab$extrap$monitor$metrics
  mape <- function(m) xm$mape[xm$model == m][1]
  tests <- lab$diagnostics$mlr$tests
  ew <- lab$early_warning$replay
  lead <- function(a) { z <- ew[[a]]$lead_s; if (length(z) == 1 && is.finite(z)) z else NA_real_ }
  list(
    n_runs = f$n_runs, n_stable = f$n, k = f$k, df = f$df,
    r2 = f$r2, f_mlr = f$f, f_mlr_crit = f$f_crit, df1_mlr = f$k, df2_mlr = f$df,
    p_mlr = stats::pf(f$f, f$k, f$df, lower.tail = FALSE),
    se_reg = f$se_reg,
    f_poly = fc$F, f_poly_crit = stats::qf(0.95, fc$df1, fc$df2), df1_poly = fc$df1, df2_poly = fc$df2,
    p_poly = fc$p_value, r2_poly = f$r2_poly, poly_degree = f$poly_degree,
    knee = kn$knee, knee_lo = kn$ci[1], knee_hi = kn$ci[2], knee_f = kn$F,
    knee_slope_before = kn$slopes$slope[1], knee_slope_after = kn$slopes$slope[2],
    r2_line = kn$r2_line, r2_broken = kn$r2_broken, knee_fit = kn,
    auc = lg$cv_auc, auc_apparent = lg$apparent_auc, lr = lg$lrt$statistic, lr_df = lg$lrt$df,
    lr_crit = stats::qchisq(0.95, lg$lrt$df), lr_p = lg$lrt$p_value, n_attack_pos = lg$n_pos,
    champion = champ, champion_label = MONITOR_SPECS[[champ]]$label,
    coverage_all = cov_of("All test runs"), coverage_high = cov_of("High load (CPU > 80%)"),
    coverage_splits = lab$coverage_split_seeds,
    stress_champ = mape(champ), stress_mlr = mape("mlr"), stress_poly = mape("poly"),
    loo_mlr = f$loo_mlr, loo_poly = f$loo_poly,
    diag_fail = sum(tests$p_value < 0.05, na.rm = TRUE), diag_n = nrow(tests),
    vif_max = f$vif_max, vif_name = f$vif_name,
    lead_get = lead("get_flood"), lead_query = lead("query_flood"),
    log_bandwidth_f = ft$F[grepl("^Does bandwidth add anything\\? \\(log", ft$question)][1]
  )
}

research_search_local <- function(p, query) {
  q <- tolower(trimws(query %||% ""))
  if (!nzchar(q)) return(p)
  words <- strsplit(q, "[[:space:],;]+")[[1]]
  words <- words[nzchar(words)]
  hay <- tolower(paste(p$title, p$authors, p$source, p$topic, p$relevance, p$year))
  keep <- vapply(hay, function(h) all(vapply(words, grepl, logical(1), x = h, fixed = TRUE)), logical(1))
  p[keep, , drop = FALSE]
}

research_online_search <- function(query) {
  if (!exists("web_search", mode = "function")) {
    return(list(ok = FALSE, reason = "missing"))
  }
  r <- tryCatch(web_search(query, kind = "papers"), error = function(e) e)
  if (inherits(r, "error")) return(list(ok = FALSE, reason = "error"))
  items <- r$results %||% (if (is.list(r) && length(r) && is.list(r[[1]])) r else NULL)
  if (!length(items) || !is.null(r$error)) return(list(ok = FALSE, reason = "empty"))
  pick <- function(w, ...) { for (k in c(...)) { v <- w[[k]]; if (!is.null(v) && length(v) && !is.na(v[[1]]) && nzchar(as.character(v[[1]]))) return(as.character(v[[1]])) }; "" }
  d <- do.call(rbind, lapply(items, function(w) data.frame(
    title = pick(w, "title"), year = pick(w, "year"), venue = pick(w, "venue", "source"),
    link = pick(w, "doi_or_url", "url", "link", "doi"), stringsAsFactors = FALSE)))
  d <- d[nzchar(d$title), , drop = FALSE]
  if (!nrow(d)) return(list(ok = FALSE, reason = "empty"))
  list(ok = TRUE, results = d, source = r$source %||% "the open web")
}
