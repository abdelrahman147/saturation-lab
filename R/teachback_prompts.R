.TB_FACT_INFO <- list(
  n = c("n", 0), n_runs = c("runs", 0), df = c("df", 0), r2 = c("R²", 3), adj_r2 = c("adjusted R²", 3),
  F = c("F", 1), F_crit = c("F_critical", 2), df2 = c("df", 0), sst = c("SST", 1), ssr = c("SSR", 1), sse = c("SSE", 1),
  sigma = c("σ", 1), b_pr = c("b(Packet_Rate)", 4), b_ac = c("b(Active_Connections)", 2), b_cpu = c("b(CPU_Usage)", 2),
  t_ac = c("t", 1), t_crit = c("t_critical", 2), lo_ac = c("CI lower", 2), hi_ac = c("CI upper", 2),
  simple_slope = c("simple slope", 5), cor_pr_bw = c("r", 2), vif_pr = c("VIF", 1),
  bp = c("BP", 1), bp_after = c("BP after WLS", 2), weight_ratio = c("weight ratio", 0),
  p_wls_bw = c("p after WLS", 2), p_ols_bw = c("p under OLS", 5), dw = c("DW", 2), dw_p = c("p", 2),
  ci_w = c("confidence band width", 1), pi_w = c("prediction band width", 1),
  knee = c("knee", 1), slope_before = c("slope before", 2), slope_after = c("slope after", 2), knee_F = c("F", 0),
  cp_full = c("Cp", 0), att_cv_auc = c("AUC", 3), att_cpu_or = c("OR", 2), att_cpu_lo = c("CI lower", 2),
  att_cpu_hi = c("CI upper", 2), glm_cpu_or = c("glm OR", 0), sat_lrt = c("LR", 0), sat_df = c("df", 0), sat_mcf = c("McFadden R²", 2))

teachback_facts <- function(lab) {
  st <- lab$stable
  ci <- course_inference(st)
  kn <- saturation_knee(st, boot = 0)$ms
  tb <- ci$coef$table
  row <- function(term) as.list(tb[tb$term == term, , drop = FALSE])
  ac <- row("Active_Connections"); pr <- row("Packet_Rate"); bw <- row("Bandwidth")
  cpu <- row("CPU_Usage"); b0 <- row("(Intercept)")
  w <- ci$wls$table; wbw <- w[w$term == "Bandwidth", ]
  vif <- diag(solve(lab$collinearity$cor))
  sub <- all_subsets(st)
  an <- ci$anova
  num <- function(x) unname(as.numeric(x))[1]
  f <- list(
    n = ci$n, n_runs = nrow(lab$runs), df = ci$coef$df, p_coef = nrow(tb),
    r2 = an$r2, r2pct = 100 * an$r2, rest_pct = 100 * (1 - an$r2), adj_r2 = an$adj_r2,
    F = an$F, F_crit = an$F_crit, df1 = an$df1, df2 = an$df2, msr = an$msr, mse = an$mse,
    sst = an$sst, ssr = an$ssr, sse = an$sse, sigma = an$sigma,
    b0 = b0$estimate, b_pr = pr$estimate, b_bw = bw$estimate, b_ac = ac$estimate, b_cpu = cpu$estimate,
    se_ac = ac$se, t_ac = ac$t, t_pr = pr$t, t_crit = ac$t_crit, lo_ac = ac$lower, hi_ac = ac$upper,
    simple_slope = ci$simple$slope, simple_r2 = ci$simple$r2, simple_p = ci$simple$p,
    cor_pr_bw = lab$collinearity$cor["Packet_Rate", "Bandwidth"],
    vif_pr = vif[["Packet_Rate"]], vif_bw = vif[["Bandwidth"]], sqrt_vif = sqrt(vif[["Packet_Rate"]]),
    cond = ci$diag$condition_number,
    bp = ci$diag$bp, bp_df = ci$diag$bp_df, bp_after = ci$wls$bp_after, bp_after_p = ci$wls$bp_after_p,
    weight_ratio = ci$wls$weight_ratio, p_ols_bw = wbw$p_ols, p_wls_bw = wbw$p_wls,
    dw = ci$diag$dw, dw_p = ci$diag$dw_p,
    ci_w = ci$bands$ci_width_mid, pi_w = ci$bands$pi_width_mid, pi_half = ci$bands$pi_width_mid / 2,
    knee = kn$knee, knee_lo = kn$ci[1], knee_hi = kn$ci[2],
    slope_before = kn$slopes$slope[1], slope_after = kn$slopes$slope[2], knee_F = kn$F,
    r2_line = kn$r2_line, r2_broken = kn$r2_broken,
    cp_full = sub$cp[sub$k == max(sub$k)][1])
  lapply(f, num)
}

teachback_facts_logit <- function(lab) {
  m <- logistic_models(lab)
  a <- m$attack; s <- m$saturated
  r <- a$ridge[a$ridge$term == "CPU_Usage", ]
  g <- a$odds[a$odds$term == "CPU_Usage", ]
  num <- function(x) unname(as.numeric(x))[1]
  lapply(list(att_cv_auc = a$cv_auc, att_cpu_or = r$odds_ratio, att_cpu_lo = r$lo, att_cpu_hi = r$hi,
              att_cpu_sd = r$sd, glm_cpu_or = g$odds_ratio,
              sat_lrt = s$lrt$statistic, sat_df = s$lrt$df, sat_mcf = s$mcfadden), num)
}

.tb_cache <- new.env()
teachback_facts_cached <- function(lab, logit = FALSE) {
  key <- paste(nrow(lab$stable), nrow(lab$runs), round(sum(lab$stable$Response_Time), 3))
  if (!identical(.tb_cache$key, key)) { rm(list = ls(.tb_cache), envir = .tb_cache); .tb_cache$key <- key }
  if (is.null(.tb_cache$base)) .tb_cache$base <- teachback_facts(lab)
  if (!logit) return(.tb_cache$base)
  if (is.null(.tb_cache$logit)) .tb_cache$logit <- teachback_facts_logit(lab)
  c(.tb_cache$base, .tb_cache$logit)
}

.tb_fill <- function(tpl, facts) {
  m <- gregexpr("\\{[A-Za-z0-9_]+(\\|[0-9])?\\}", tpl)
  regmatches(tpl, m) <- lapply(regmatches(tpl, m), function(tok) vapply(tok, function(t) {
    parts <- strsplit(substr(t, 2, nchar(t) - 1), "|", fixed = TRUE)[[1]]
    v <- facts[[parts[1]]]
    d <- if (length(parts) > 1) as.integer(parts[2]) else 2L
    if (is.null(v) || !is.finite(v)) paste0("[?", parts[1], "]") else formatC(v, format = "f", digits = d, big.mark = "")
  }, ""))
  tpl
}

.cn <- function(en, ar, syn) list(en = en, ar = ar, syn = strsplit(syn, "|", fixed = TRUE)[[1]])
.tb_def <- function(id, topic, q, m, fu, concepts, terms, nums, logit = FALSE) {
  list(id = id, topic = topic, q = q, m = m, fu = fu, concepts = concepts, terms = terms, nums = nums, logit = logit)
}

TB_DEFS <- list(

  .tb_def("r2", c("Fit", "الـ fit"),
    q = c("Explain what R² = {r2|3} means for our server.",
          "شرح معنى R² = {r2|3} بالنسبة للسيرفر بتاعنا."),
    m = c("R² = SSR / SST = {ssr|0} / {sst|0} = {r2|3}. So {r2pct|1}% of the variation in response time is explained by packet rate, bandwidth, active connections and CPU usage together. The other {rest_pct|1}% is the residual variation (SSE) that the model leaves unexplained. R² measures how well the model fits, it does not prove that any one predictor causes the delay.",
          "الـ R² = SSR / SST = {ssr|0} / {sst|0} = {r2|3}. يعني {r2pct|1}% من التباين في response time بيفسره الموديل، بالـ packet rate والـ bandwidth والـ active connections والـ CPU usage مع بعض. الـ {rest_pct|1}% الباقيين هما التباين المتبقي (SSE) اللي الموديل مش قادر يفسره. الـ R² بيقيس جودة الـ fit بس، ومش بيثبت إن متغير معين هو السبب في التأخير."),
    fu = c("Would adding a useless predictor raise R²? What would you look at instead?",
           "لو ضفنا predictor ملوش لازمة، الـ R² هيزيد؟ وإيه اللي نبص عليه بدله؟"),
    concepts = list(
      .cn("variation explained", "التباين المفسَّر", "variation explained|variance explained|explained variation|explained variance|explained by|proportion of variation|proportion of the variation|percent of the variation|percentage of variation|نسبة التباين|التباين المفسر|بيفسر|بتفسر|مفسر"),
      .cn("SSR over SST", "SSR على SST", "ssr sst|sse sst|ssr over sst|ssr على sst|sse على sst|sst على"),
      .cn("the unexplained part (residual)", "الجزء غير المفسَّر (residual)", "unexplained|not explained|residual|left over|leftover|sse|غير مفسر|مش مفسر|مش قادر يفسر|المتبقي|الباقي|البواقي"),
      .cn("response time", "response time", "response time|response|latency|delay|زمن الاستجابة|وقت الاستجابة|الاستجابة"),
      .cn("fit, not causation", "fit مش سببية", "not caus|doesn't prove|does not prove|goodness|how well|fit|مش سبب|مش بيثبت|جودة|بيقيس")),
    terms = c("r2|r squared|coefficient of determination|معامل التحديد", "ssr", "sst", "sse|residual"),
    nums = c("r2", "ssr")),

  .tb_def("reject_ac", c("Inference", "الـ inference"),
    q = c("Why do we reject H0 for Active_Connections?",
          "ليه بنرفض الـ H0 بالنسبة لـ Active_Connections؟"),
    m = c("H0: b = 0, so Active_Connections has no effect on response time once the other three predictors are held fixed. We compute t = b / S.E = {b_ac|2} / {se_ac|3} = {t_ac|1}. With {df|0} degrees of freedom, t_critical = {t_crit|2}. Since |t| > t_critical, we reject H0. The 95% CI, {lo_ac|2} to {hi_ac|2}, does not contain 0 either, and the p-value is far below 0.05. Each extra open connection adds about {b_ac|2} ms.",
          "الـ H0 هي b = 0، يعني Active_Connections ملوش تأثير على response time لما باقي الـ predictors تفضل ثابتة. بنحسب t = b / S.E = {b_ac|2} / {se_ac|3} = {t_ac|1}. والـ t_critical عند {df|0} degrees of freedom بـ {t_crit|2}. وبما إن |t| أكبر من t_critical يبقى بنرفض الـ H0. كمان الـ 95% CI من {lo_ac|2} لـ {hi_ac|2} مش شامل صفر، والـ p-value أقل بكتير من 0.05. يعني كل connection مفتوح زيادة بيزود حوالي {b_ac|2} ms."),
    fu = c("If |t| were 1.5 instead, what would we decide and what could we claim?",
           "لو |t| طلع 1.5، هنقرر إيه وإيه اللي نقدر نقوله؟"),
    concepts = list(
      .cn("H0: b = 0, no effect", "H0: b = 0، مفيش تأثير", "h0|null hypothesis|b 0|slope is zero|no effect|zero effect|الفرضية الصفرية|فرضية العدم|مفيش تأثير|ملوش تأثير|بيساوي صفر|يساوي صفر"),
      .cn("t = b / S.E", "t = b / S.E", "b s e|b se|standard error|s e|الخطأ المعياري|مقسوم على"),
      .cn("t_critical", "t_critical", "t critical|critical value|tcritical|t crit|القيمة الحرجة"),
      .cn("|t| > t_critical, so reject H0", "|t| أكبر من t_critical يبقى نرفض", "reject|rejected|نرفض|بنرفض|رفض"),
      .cn("CI or p-value", "الـ CI أو الـ p-value", "confidence interval|ci|p value|0.05|doesn't contain 0|does not contain 0|not contain 0|exclude|فترة الثقة|مش شامل صفر|مش فيها صفر|أقل من 0.05"),
      .cn("meaning: ms per connection, others fixed", "المعنى: ms لكل connection والباقي ثابت", "holding|fixed|each extra|per connection|extra connection|every connection|ms|كل connection|ثابتة|ثابتين|ثابت")),
    terms = c("h0", "t critical|tcritical", "s e|standard error", "p value", "ci|confidence interval"),
    nums = c("t_ac", "t_crit", "b_ac")),

  .tb_def("vif", c("Collinearity", "الـ collinearity"),
    q = c("What does the VIF tell us here?",
          "الـ VIF بيقولنا إيه هنا؟"),
    m = c("VIF_j = 1 / (1 − R²_j), where R²_j comes from regressing predictor j on the other predictors. It tells us how much collinearity inflates the variance of b_j. Packet_Rate and Bandwidth are strongly correlated (r = {cor_pr_bw|2}), so their VIFs are {vif_pr|1} and {vif_bw|1}, which means their S.E are inflated by about √VIF = {sqrt_vif|1} times. Both are below the rule-of-thumb threshold of 10, so the collinearity is real but tolerable. The condition number, {cond|1}, agrees. Those two coefficients are just less stable.",
          "الـ VIF_j = 1 / (1 − R²_j)، والـ R²_j بتيجي من عمل regression للـ predictor j على باقي الـ predictors. بيقيس الـ collinearity بتضخّم variance الـ b_j قد إيه. Packet_Rate و Bandwidth مرتبطين جدًا (r = {cor_pr_bw|2})، فالـ VIF بتاعهم {vif_pr|1} و {vif_bw|1}، يعني الـ S.E بتاعتهم متضخمة حوالي {sqrt_vif|1} مرة (√VIF). الاتنين تحت حد الـ 10 المتعارف عليه، يبقى الـ collinearity موجودة بس مقبولة. والـ condition number = {cond|1} بيأكد ده. بس معاملات الاتنين دول أقل ثباتًا."),
    fu = c("If we dropped Packet_Rate, what would happen to the S.E of Bandwidth?",
           "لو شلنا Packet_Rate، إيه اللي هيحصل للـ S.E بتاع Bandwidth؟"),
    concepts = list(
      .cn("VIF = 1 / (1 − R²_j)", "VIF = 1 / (1 − R²_j)", "1 1 r2|1 over 1|r2 j|regress a predictor on|regress each predictor|regressing predictor|regressing each|on the other predictors|على باقي"),
      .cn("collinearity inflates variance", "الـ collinearity بتضخّم الـ variance", "collinearity|multicollinearity|correlated|correlation|inflat|variance inflation|تضخم|مرتبط|ارتباط"),
      .cn("the rule of thumb (10)", "الحد المتعارف عليه (10)", "10|rule of thumb|threshold|below 10|above 10|under 10|أقل من 10|حد الـ 10|حد 10"),
      .cn("Packet_Rate and Bandwidth", "Packet_Rate و Bandwidth", "packet rate|bandwidth"),
      .cn("less stable coefficients / S.E", "معاملات أقل ثباتًا / S.E", "s e|standard error|unstable|less stable|variance of b|variance|ثبات|مش ثابتة")),
    terms = c("vif|variance inflation", "r2|r squared", "collinearity|multicollinearity", "s e|standard error", "condition number"),
    nums = c("vif_pr", "cor_pr_bw")),

  .tb_def("knee", c("Saturation", "الـ saturation"),
    q = c("Explain the knee at {knee|1}% CPU.",
          "شرح الـ knee عند {knee|1}% CPU."),
    m = c("Response time against CPU usage is not one straight line, so we fit a broken (piecewise-linear) line: Y = b0 + b1·X + b2·(X − k)+. The knee k = {knee|1}% CPU (95% CI {knee_lo|1} to {knee_hi|1}) is where the slope changes: {slope_before|2} ms per CPU point before it and {slope_after|2} ms after it. Past the knee the server saturates, a queue builds up and response time climbs fast. The broken line gets R² = {r2_broken|2} against {r2_line|2} for one straight line, so a single line would hide the saturation point.",
          "العلاقة بين CPU usage و response time مش خط مستقيم واحد، فبنعمل fit لخط مكسور (piecewise linear): Y = b0 + b1·X + b2·(X − k)+. الـ knee k = {knee|1}% CPU (الـ 95% CI من {knee_lo|1} لـ {knee_hi|1}) هو النقطة اللي الـ slope بيتغير عندها: {slope_before|2} ms لكل نقطة CPU قبلها و {slope_after|2} ms بعدها. بعد الـ knee السيرفر بيعمل saturation، بيتكوّن queue وزمن الاستجابة بيطلع بسرعة. الخط المكسور بيجيب R² = {r2_broken|2} مقابل {r2_line|2} للخط المستقيم، يعني خط واحد كان هيخبي نقطة الـ saturation."),
    fu = c("How sure are we about where the knee sits, and what does the CI tell us?",
           "إحنا متأكدين قد إيه من مكان الـ knee، والـ CI بيقول إيه؟"),
    concepts = list(
      .cn("a broken (piecewise) line, slope changes", "خط مكسور، الـ slope بيتغير", "piecewise|broken line|broken|hinge|segmented|two slopes|two lines|two segments|slope changes|change in slope|changes slope|breakpoint|change point|مكسور|بيتغير|خطين"),
      .cn("slope before and after", "الـ slope قبل وبعد", "before|after|قبل|بعد"),
      .cn("saturation and queueing", "الـ saturation والـ queue", "saturat|queue|queueing|bottleneck|overload|congestion|طابور|إشباع|تشبع"),
      .cn("one straight line would fail", "خط مستقيم واحد مش كفاية", "straight line|single line|one line|one straight|not linear|hide|خط واحد|خط مستقيم|مش خطي"),
      .cn("the CI of the knee", "الـ CI بتاع الـ knee", "ci|confidence interval|interval|فترة الثقة|الفترة")),
    terms = c("knee", "slope|b1|b2", "piecewise|broken line", "r2|r squared", "ci|confidence interval"),
    nums = c("knee", "slope_before", "slope_after")),

  .tb_def("wls", c("Diagnostics", "الـ diagnostics"),
    q = c("Why WLS after the Breusch–Pagan test?",
          "ليه بنستخدم WLS بعد اختبار Breusch–Pagan؟"),
    m = c("Breusch–Pagan tests H0: the residual variance is constant (homoscedasticity). Here BP = {bp|1} on {bp_df|0} df with p < 0.001, so we reject H0: the variance changes with the predictors (heteroscedasticity). OLS stays unbiased, but its S.E and t-tests are no longer trustworthy. WLS gives each run a weight of 1/variance, so noisy runs count less, which gives efficient estimates and valid S.E. After WLS the BP statistic falls to {bp_after|2} (p = {bp_after_p|3}), so the problem is fixed.",
          "اختبار Breusch–Pagan الـ H0 بتاعه إن الـ variance بتاع الـ residuals ثابت (homoscedasticity). هنا BP = {bp|1} على {bp_df|0} df والـ p < 0.001، يبقى بنرفض الـ H0: الـ variance بيتغير مع الـ predictors (heteroscedasticity). الـ OLS لسه unbiased بس الـ S.E والـ t-tests مبقوش يتوثق فيهم. الـ WLS بيدي كل run وزن 1/variance، فالـ runs الـ noisy بتتحسب أقل، وبكده الـ estimates تبقى efficient والـ S.E سليمة. بعد الـ WLS الـ BP بينزل لـ {bp_after|2} (p = {bp_after_p|3}) يعني المشكلة اتحلت."),
    fu = c("Does WLS fix bias or something else? What exactly did the weights change?",
           "الـ WLS بيصلّح bias ولا حاجة تانية؟ والأوزان غيّرت إيه بالظبط؟"),
    concepts = list(
      .cn("heteroscedasticity (variance not constant)", "الـ heteroscedasticity (الـ variance مش ثابت)", "heteroscedastic|heteroskedastic|non constant variance|not constant|variance changes|unequal variance|changing variance|مش ثابت|بيتغير"),
      .cn("H0 = constant variance, rejected", "الـ H0 = variance ثابت، ومرفوضة", "constant variance|homoscedastic|reject|p 0.001|نرفض|بنرفض|ثابت"),
      .cn("OLS S.E and tests are unreliable", "الـ S.E والـ tests في OLS مش موثوقة", "unbiased|s e|standard error|t tests|not trustworthy|unreliable|invalid|wrong|مبقوش|مش سليمة|مش موثوق|يتوثق|غلط"),
      .cn("weights of 1/variance", "أوزان 1/variance", "weight|1 variance|inverse variance|down weight|أوزان|وزن|الأوزان"),
      .cn("BP after WLS is small: fixed", "الـ BP بعد WLS صغير: اتحل", "after wls|bp falls|bp drops|fixed|solved|bp after|اتحلت|اتصلحت|بينزل|بعد الـ wls")),
    terms = c("breusch pagan|bp", "wls|weighted least squares", "ols", "h0", "heteroscedasticity|heteroskedasticity", "s e|standard error"),
    nums = c("bp", "bp_after")),

  .tb_def("sst", c("Sums of squares", "مجاميع المربعات"),
    q = c("SST = SSR + SSE: what is each one?",
          "SST = SSR + SSE: كل واحد فيهم يعني إيه؟"),
    m = c("SST = Σ(y − mean of y)² is the total variation of response time around its mean: {sst|1}. SSR = Σ(ŷ − mean of y)² is the part the regression explains: {ssr|1}. SSE = Σ(y − ŷ)² is the leftover residual part: {sse|1}. They add up: {ssr|1} + {sse|1} = {sst|1}. So R² = SSR / SST = {r2|3}.",
          "الـ SST = Σ(y − mean of y)² هو التباين الكلي في response time حوالين المتوسط: {sst|1}. الـ SSR = Σ(ŷ − mean of y)² هو الجزء اللي الـ regression بتفسره: {ssr|1}. الـ SSE = Σ(y − ŷ)² هو الجزء الباقي (residual): {sse|1}. مجموعهم متظبط: {ssr|1} + {sse|1} = {sst|1}. وعلى كده R² = SSR / SST = {r2|3}."),
    fu = c("Which of the three shrinks when we add a predictor, and what happens to R²?",
           "أي واحد من التلاتة بيقل لما نضيف predictor، وإيه اللي بيحصل للـ R²؟"),
    concepts = list(
      .cn("SST: total variation around the mean", "الـ SST: التباين الكلي حوالين المتوسط", "total variation|total variability|total sum|around the mean|about the mean|from the mean|total|التباين الكلي|الكلي|حوالين المتوسط|المتوسط"),
      .cn("SSR: explained by the regression", "الـ SSR: اللي الـ regression بتفسره", "explained|explains|by the regression|by the model|regression sum|المفسر|بتفسر|بيفسر"),
      .cn("SSE: residual, unexplained", "الـ SSE: الـ residual غير المفسَّر", "residual|error|unexplained|left over|leftover|not explained|الباقي|المتبقي|البواقي|الخطأ"),
      .cn("they add up", "مجموعهم متظبط", "add up|adds up|adding|sum to|together make|مجموعهم|بيساوي|بيجمعوا|ssr sse sst|ssr sse"),
      .cn("R² = SSR / SST", "R² = SSR / SST", "r2|r squared|ssr sst|sse sst")),
    terms = c("sst|total sum of squares", "ssr|regression sum of squares", "sse|error sum of squares|residual sum of squares", "r2|r squared", "residual"),
    nums = c("sst", "ssr", "sse")),

  .tb_def("matrix", c("Matrix form", "الـ matrix form"),
    q = c("What does b = (X'X)^-1 X'Y compute?",
          "المعادلة b = (X'X)^-1 X'Y بتحسب إيه؟"),
    m = c("It computes the OLS estimates: the vector b of {p_coef|0} coefficients (the intercept plus four slopes) that minimises SSE. X is the {n|0} × {p_coef|0} design matrix with a column of ones for the intercept, and Y is the vector of response times. X'X holds the sums of squares and cross-products of the predictors, and its inverse also gives the variances: S.E of b_j = s × √[(X'X)^-1]_jj. For our data b = ({b0|2}, {b_pr|4}, {b_bw|2}, {b_ac|2}, {b_cpu|2}), exactly what lm() reports.",
          "بتحسب الـ OLS estimates: الـ vector b اللي فيه {p_coef|0} coefficients (الـ intercept وأربع slopes) واللي بتقلل الـ SSE. الـ X هي الـ design matrix حجمها {n|0} × {p_coef|0} وفيها عمود كله واحد للـ intercept، والـ Y هو vector زمن الاستجابة. الـ X'X فيها مجاميع المربعات وحاصل ضرب الـ predictors، ومقلوبها (inverse) هو اللي بيطلّع الـ variances: الـ S.E بتاع b_j = s × √[(X'X)^-1]_jj. وعندنا b = ({b0|2}, {b_pr|4}, {b_bw|2}, {b_ac|2}, {b_cpu|2})، ودي نفس اللي lm() بيطلعه."),
    fu = c("Why must X'X be invertible, and when would it fail?",
           "ليه لازم X'X يكون ليه inverse، وإمتى ده مش هيحصل؟"),
    concepts = list(
      .cn("OLS: minimises SSE", "الـ OLS: بتقلل الـ SSE", "ols|least squares|minimi|smallest sse|sse|أقل مربعات|بتقلل|يقلل|أصغر"),
      .cn("the vector of coefficients b", "الـ vector بتاع الـ coefficients", "coefficient|estimates|vector b|b vector|slopes|intercept|beta|معاملات|الـ vector"),
      .cn("X: the design matrix with a column of ones", "الـ X: design matrix وفيها عمود واحدات", "design matrix|matrix x|column of ones|ones|x matrix|الماتريكس|عمود"),
      .cn("Y: the response vector", "الـ Y: vector الـ response", "response|y is|vector of|y vector|الاستجابة|response time"),
      .cn("the inverse gives the variances / S.E", "الـ inverse بيطلّع الـ variances / S.E", "inverse|variance|s e|standard error|مقلوب|inverse|variances")),
    terms = c("xx|x x|x transpose x|xx 1|مقلوب", "inverse|xx 1|مقلوب", "ols|least squares", "design matrix", "s e|standard error"),
    nums = c("b_ac", "b_cpu", "n")),

  .tb_def("glm", c("Logistic", "الـ logistic"),
    q = c("Why is the logistic model's plain glm untrustworthy here?",
          "ليه الـ glm العادي في الـ logistic model مش موثوق هنا؟"),
    m = c("In the 'which attack?' model the two classes are almost perfectly separated by the predictors (cross-validated AUC = {att_cv_auc|3}). With separation, maximum likelihood has no finite answer: the coefficients drift towards ±infinity, glm warns that fitted probabilities are numerically 0 or 1, and the odds ratios explode (CPU usage alone gets {glm_cpu_or|0} per 1 SD). The S.E and Wald p-values then mean nothing. A penalty such as ridge (or Firth) keeps the coefficients finite and gives a believable OR of {att_cpu_or|2} for CPU usage.",
          "في موديل 'which attack?' الـ predictors بتفصل بين الـ classes تقريبًا فصل كامل (الـ cross-validated AUC = {att_cv_auc|3}). مع الـ separation مفيش maximum likelihood finite: الـ coefficients بتجري ناحية ±infinity، والـ glm بيحذّر إن الـ fitted probabilities بقت 0 أو 1، والـ odds ratios بتنفجر (CPU usage لوحده طلع {glm_cpu_or|0} لكل 1 SD). فالـ S.E والـ Wald p-values تبقى ملهاش معنى. أما الـ penalty زي ridge (أو Firth) فبتخلي الـ coefficients finite وبتدي OR معقول = {att_cpu_or|2} للـ CPU usage."),
    fu = c("How would you detect separation before trusting the output?",
           "إزاي نكتشف الـ separation قبل ما نثق في النتيجة؟"),
    concepts = list(
      .cn("(near) perfect separation", "فصل (شبه) كامل بين الـ classes", "separation|separated|perfectly|perfect|فصل|بتفصل"),
      .cn("no finite maximum likelihood, coefficients blow up", "مفيش maximum likelihood finite والـ coefficients بتنفجر", "infinity|infinite|no finite|finite|diverge|drift|blow|explode|huge|بتجري|بتنفجر"),
      .cn("glm warns: probabilities 0 or 1", "الـ glm بيحذّر: probabilities 0 أو 1", "0 or 1|numerically|fitted probabilities|warning|warns|بيحذر|تحذير"),
      .cn("S.E and Wald p-values are meaningless", "الـ S.E والـ Wald p-values ملهاش معنى", "s e|standard error|wald|p value|unreliable|meaningless|mean nothing|ملهاش معنى|مش موثوق"),
      .cn("a penalty (ridge or Firth)", "الـ penalty (ridge أو Firth)", "ridge|firth|penal|shrink|regulari|بينالتي")),
    terms = c("glm|maximum likelihood|mle", "odds ratio", "separation", "ridge|firth|penal", "wald|s e"),
    nums = c("att_cv_auc", "att_cpu_or"), logit = TRUE),

  .tb_def("ftest", c("Inference", "الـ inference"),
    q = c("What is the F-test telling us: F = {F|1} against F_critical = {F_crit|2}?",
          "الـ F-test بيقولنا إيه: F = {F|1} مقابل F_critical = {F_crit|2}؟"),
    m = c("The F-test checks H0: b1 = b2 = b3 = b4 = 0, meaning no predictor helps explain response time. F = MSR / MSE = {msr|0} / {mse|1} = {F|1}, with ({df1|0}, {df2|0}) degrees of freedom. Since F > F_critical = {F_crit|2}, we reject H0: at least one predictor matters, so the model as a whole is useful. It does not say which predictor; that is what the individual t-tests are for.",
          "الـ F-test بيختبر الـ H0: b1 = b2 = b3 = b4 = 0، يعني ولا predictor بيفيد في تفسير response time. F = MSR / MSE = {msr|0} / {mse|1} = {F|1} عند ({df1|0}, {df2|0}) degrees of freedom. وبما إن F أكبر من F_critical = {F_crit|2} يبقى بنرفض الـ H0: فيه predictor واحد على الأقل مؤثر، فالموديل ككل مفيد. بس ده مش بيقول أنهي predictor، ودي شغلة الـ t-tests الفردية."),
    fu = c("If the F-test is significant but every t-test is not, what would you suspect?",
           "لو الـ F معنوي بس كل الـ t-tests مش معنوية، هنشك في إيه؟"),
    concepts = list(
      .cn("H0: all slopes are zero", "H0: كل الـ slopes أصفار", "all slopes|b1 b2|all coefficients|every coefficient|no predictor|none of the|ولا predictor|كلهم صفر"),
      .cn("F = MSR / MSE", "F = MSR / MSE", "msr mse|msr over mse|mean square|msr|mse"),
      .cn("compare with F_critical", "المقارنة بـ F_critical", "f critical|critical value|f crit|القيمة الحرجة"),
      .cn("reject H0", "نرفض الـ H0", "reject|نرفض|بنرفض"),
      .cn("at least one predictor matters (overall)", "فيه predictor مؤثر على الأقل (overall)", "at least one|overall|model as a whole|whole model|ككل|على الأقل"),
      .cn("it does not say which (t-tests do)", "مش بيقول أنهي واحد (الـ t-tests بتقول)", "individual|t tests|which predictor|doesn't say which|not which|الفردية|أنهي")),
    terms = c("f test|f statistic", "h0", "msr", "mse", "df|degrees of freedom", "f critical"),
    nums = c("F", "F_crit", "df2")),

  .tb_def("adjr2", c("Fit", "الـ fit"),
    q = c("Why report adjusted R² = {adj_r2|3} next to R² = {r2|3}?",
          "ليه بنعرض adjusted R² = {adj_r2|3} جنب R² = {r2|3}؟"),
    m = c("R² never goes down when we add a predictor, even a useless one, so it can reward over-fitting. Adjusted R² = 1 − (1 − R²)(n − 1) / (n − k − 1) charges a penalty for every extra predictor: with n = {n|0} and k = 4 it is {adj_r2|3}. It is only slightly below R² = {r2|3}, so all four predictors earn their place and there is no sign of over-fitting. Adjusted R² is the fair number for comparing models of different sizes.",
          "الـ R² عمره ما بيقل لما نضيف predictor، حتى لو ملوش لازمة، فممكن يكافئ الـ over-fitting. الـ adjusted R² = 1 − (1 − R²)(n − 1) / (n − k − 1) بيحط penalty على كل predictor زيادة: مع n = {n|0} و k = 4 بيطلع {adj_r2|3}. هو أقل من R² = {r2|3} بفرق بسيط، يعني الأربع predictors كلهم مستاهلين مكانهم ومفيش over-fitting. الـ adjusted R² هو الرقم العادل لمقارنة موديلات بأحجام مختلفة."),
    fu = c("When can adjusted R² go down although R² goes up?",
           "إمتى الـ adjusted R² ممكن يقل مع إن الـ R² بيزيد؟"),
    concepts = list(
      .cn("R² never decreases when adding predictors", "الـ R² عمره ما بيقل لما نضيف predictors", "never goes down|never decreases|never falls|always increases|always goes up|goes up|increase|never|عمره ما بيقل|بيزيد|مش بيقل|دايما بيزيد"),
      .cn("a penalty for extra predictors", "penalty على الـ predictors الزيادة", "penalt|penalis|penaliz|charges|n k 1|degrees of freedom|عقوبة|بينالتي"),
      .cn("over-fitting", "الـ over-fitting", "over fitting|overfitting|over fit|overfit|useless predictor|extra predictor|ملوش لازمة"),
      .cn("compare models of different sizes", "مقارنة موديلات بأحجام مختلفة", "compare|comparing|different sizes|different number|model selection|مقارنة|أحجام مختلفة|أعداد مختلفة"),
      .cn("a small gap means all predictors earn their place", "الفرق الصغير يعني كل الـ predictors مستاهلين", "slightly|only a little|small gap|close|tiny|earn|بفرق بسيط|قريب|مستاهل")),
    terms = c("adjusted r2|adj r2|adjusted r squared|adjusted", "r2|r squared", "over fitting|overfitting|overfit|over fit", "penalty|penalise|penalize|penalt"),
    nums = c("adj_r2", "r2", "n")),

  .tb_def("ci", c("Inference", "الـ inference"),
    q = c("Interpret the 95% confidence interval for Active_Connections: {lo_ac|2} to {hi_ac|2}.",
          "تفسير الـ 95% confidence interval لـ Active_Connections: من {lo_ac|2} لـ {hi_ac|2}."),
    m = c("The interval is b ± t_critical × S.E = {b_ac|2} ± {t_crit|2} × {se_ac|3}, which gives {lo_ac|2} to {hi_ac|2}. If we repeated the whole experiment many times, about 95% of intervals built this way would contain the true slope. In our data each extra open connection adds between {lo_ac|2} and {hi_ac|2} ms to response time, holding the other predictors fixed. The interval does not contain 0, which matches rejecting H0 at the 5% level.",
          "الـ interval = b ± t_critical × S.E = {b_ac|2} ± {t_crit|2} × {se_ac|3}، يعني من {lo_ac|2} لـ {hi_ac|2}. لو كررنا التجربة كلها مرات كتير، حوالي 95% من الـ intervals المتحسبة بالطريقة دي هتحتوي على الـ slope الحقيقي. في بياناتنا كل connection مفتوح زيادة بيزود response time بين {lo_ac|2} و {hi_ac|2} ms، مع تثبيت باقي الـ predictors. والـ interval مش شامل صفر، وده نفس قرار رفض الـ H0 عند مستوى 5%."),
    fu = c("Is it correct to say there is a 95% probability that the true slope is inside this interval?",
           "صح نقول إن فيه احتمال 95% إن الـ slope الحقيقي جوه الـ interval ده؟"),
    concepts = list(
      .cn("b ± t_critical × S.E", "b ± t_critical × S.E", "b t critical s e|t critical s e|critical s e|plus or minus|margin|الهامش|زائد وناقص"),
      .cn("repeated sampling: 95% of such intervals", "لو كررنا التجربة: 95% من الـ intervals", "repeat|many times|repeated|long run|95 of|95 percent|95 out of|كررنا|مرات كتير"),
      .cn("meaning: ms per extra connection", "المعنى: ms لكل connection زيادة", "each extra|per connection|extra connection|every connection|ms|كل connection"),
      .cn("0 is not inside the interval", "الصفر مش جوه الـ interval", "doesn't contain 0|does not contain 0|not contain 0|not include 0|exclude|doesn't include|zero is not|مش شامل صفر|مش فيها صفر|مش جواه صفر|مش بيشمل صفر"),
      .cn("same decision as rejecting H0", "نفس قرار رفض الـ H0", "reject|5 level|0.05|نرفض|رفض")),
    terms = c("ci|confidence interval", "t critical", "s e", "h0", "slope|b"),
    nums = c("lo_ac", "hi_ac", "b_ac")),

  .tb_def("flip", c("Collinearity", "الـ collinearity"),
    q = c("Why is Packet_Rate's slope {b_pr|4} in the full model but {simple_slope|5} on its own?",
          "ليه slope الـ Packet_Rate بـ {b_pr|4} في الموديل الكامل لكن {simple_slope|5} لوحده؟"),
    m = c("On its own, Packet_Rate has a slope of {simple_slope|5} with R² = {simple_r2|3} and p = {simple_p|2}, which is not even significant. But Packet_Rate is strongly correlated with Bandwidth (r = {cor_pr_bw|2}) and moves together with the connections and CPU that really drive the delay. In multiple regression each b is the effect holding the other predictors fixed, so once connections and CPU are in, the packet rate gets a different, even negative, coefficient ({b_pr|4}, t = {t_pr|1}). This is collinearity, not a physical benefit of packets, so a single coefficient should not be read as a stand-alone cause.",
          "لوحده، الـ Packet_Rate عنده slope = {simple_slope|5} و R² = {simple_r2|3} و p = {simple_p|2}، يعني مش معنوي أصلًا. لكن الـ Packet_Rate مرتبط جدًا بالـ Bandwidth (r = {cor_pr_bw|2}) وبيتحرك مع الـ connections والـ CPU اللي هما اللي بيسببوا التأخير فعلًا. في الـ multiple regression كل b هو التأثير مع تثبيت باقي الـ predictors، فبعد ما الـ connections والـ CPU يدخلوا الموديل بياخد الـ packet rate coefficient مختلف وحتى سالب ({b_pr|4}، t = {t_pr|1}). ده collinearity مش فايدة حقيقية للـ packets، فمينفعش نقرا coefficient واحد على إنه سبب مستقل."),
    fu = c("Which diagnostic would you show to support this explanation?",
           "إيه الـ diagnostic اللي نعرضه علشان ندعم الشرح ده؟"),
    concepts = list(
      .cn("each b holds the other predictors fixed", "كل b مع تثبيت باقي الـ predictors", "holding|held fixed|fixed|other predictors|partial|controlling|ceteris|ثابتة|تثبيت|باقي الـ predictors|باقي المتغيرات"),
      .cn("Packet_Rate is correlated with Bandwidth (collinearity)", "الـ Packet_Rate مرتبط بالـ Bandwidth (collinearity)", "collinear|correlated|correlation|multicollinear|related|مرتبط|ارتباط"),
      .cn("simple versus multiple regression", "الـ simple مقابل الـ multiple regression", "alone|on its own|simple regression|simple|multiple regression|full model|لوحده|الكامل|بسيطة"),
      .cn("the sign changes", "الإشارة بتتغير", "sign|negative|flip|reverse|different|سالب|اتعكس|مختلف|الإشارة"),
      .cn("not a stand-alone cause", "مش سبب مستقل", "not causal|cause|causal|stand alone|independent|interpret|سبب|مستقل|تفسير")),
    terms = c("slope|coefficient", "collinearity|multicollinearity|vif", "multiple regression", "simple regression|simple", "holding|ceteris|partial"),
    nums = c("simple_slope", "b_pr", "cor_pr_bw")),

  .tb_def("bands", c("Prediction", "الـ prediction"),
    q = c("Confidence band versus prediction band: why is one {ci_w|1} ms wide and the other {pi_w|1} ms?",
          "الـ confidence band مقابل الـ prediction band: ليه واحد عرضه {ci_w|1} ms والتاني {pi_w|1} ms؟"),
    m = c("The confidence band is for the mean response at given predictor values, so it carries only the uncertainty of the fitted line: it is narrow, {ci_w|1} ms wide in the middle. The prediction band is for one new run. It adds the residual variance σ² of a single observation (σ = {sigma|1} ms) on top, so it is much wider, {pi_w|1} ms. Both are narrowest near the mean of the data and widen towards the edges.",
          "الـ confidence band بتخص متوسط الـ response عند قيم predictors معينة، فبتشيل بس عدم يقين الخط المقدّر: ضيقة، عرضها {ci_w|1} ms في النص. أما الـ prediction band فبتخص run واحد جديد. فبتضيف فوق كده الـ residual variance σ² لمشاهدة واحدة (σ = {sigma|1} ms)، علشان كده أعرض بكتير، {pi_w|1} ms. الاتنين أضيق ما يمكن قريب من متوسط البيانات وبيتوسعوا ناحية الأطراف."),
    fu = c("Which band would an SLA promise to a customer need, and why?",
           "أنهي band نستخدمها لو هنوعد عميل بـ SLA، وليه؟"),
    concepts = list(
      .cn("mean response versus one new run", "متوسط الـ response مقابل run واحد جديد", "mean response|average response|expected|one new|single new|new run|single observation|individual|new observation|متوسط|مشاهدة واحدة|run واحد|جديد"),
      .cn("the prediction band adds the residual variance σ²", "الـ prediction band بتضيف الـ residual variance σ²", "residual variance|sigma|extra variance|adds|noise|extra|σ|residual|variance|بتضيف|زيادة"),
      .cn("the confidence band only carries the uncertainty of the fitted line", "الـ confidence band فيها عدم يقين الخط بس", "fitted line|uncertainty|regression line|line itself|estimate of the line|عدم يقين|الخط"),
      .cn("narrowest near the mean, wider at the edges", "أضيق عند المتوسط وأعرض عند الأطراف", "narrowest|mean of the data|edges|widen|extrapolat|center|middle|النص|الأطراف|أضيق"),
      .cn("the prediction band is much wider", "الـ prediction band أعرض بكتير", "wider|much wider|narrow|ضيقة|أعرض")),
    terms = c("confidence band|confidence interval", "prediction band|prediction interval", "sigma|residual standard error|σ", "variance"),
    nums = c("ci_w", "pi_w", "sigma")),

  .tb_def("dw", c("Diagnostics", "الـ diagnostics"),
    q = c("What does the Durbin–Watson statistic {dw|2} say?",
          "الـ Durbin–Watson = {dw|2} بيقول إيه؟"),
    m = c("Durbin–Watson tests H0: no first-order autocorrelation in the residuals. DW ranges from 0 to 4 and sits near 2 when the residuals are independent. Ours is {dw|2} with p = {dw_p|2}, so we keep H0: there is no sign of autocorrelation, and the independence assumption behind the OLS S.E holds. Values near 0 would mean positive and values near 4 negative autocorrelation.",
          "الـ Durbin–Watson بيختبر الـ H0: مفيش first-order autocorrelation في الـ residuals. قيمته من 0 لـ 4 وبتبقى قريبة من 2 لما الـ residuals مستقلة. عندنا {dw|2} و p = {dw_p|2}، يبقى بنقبل الـ H0 (keep H0): مفيش علامة على autocorrelation، وفرض الاستقلال اللي بيقوم عليه الـ S.E بتاع الـ OLS متحقق. القيم القريبة من 0 معناها autocorrelation موجبة، والقريبة من 4 سالبة."),
    fu = c("Would DW matter more for time-ordered data? Why?",
           "الـ DW هيفرق أكتر مع بيانات مرتبة زمنيًا؟ ليه؟"),
    concepts = list(
      .cn("autocorrelation of the residuals", "الـ autocorrelation في الـ residuals", "autocorrelation|auto correlation|serial correlation|correlated residuals|correlation between residuals|residuals are correlated|ارتباط ذاتي"),
      .cn("the scale 0 to 4, about 2 means none", "المقياس من 0 لـ 4 والقريب من 2 يعني مفيش", "0 to 4|0 and 4|near 2|about 2|around 2|close to 2|2 means|من 0 لـ 4|قريبة من 2|حوالي 2"),
      .cn("keep H0: no sign of autocorrelation", "نقبل الـ H0: مفيش علامة على autocorrelation", "keep h0|don't reject|do not reject|fail to reject|no sign|no evidence|not significant|no autocorrelation|نقبل|مفيش علامة|مش معنوي|مفيش ارتباط"),
      .cn("independence of the errors", "استقلال الـ errors", "independen|independence|مستقل|استقلال"),
      .cn("the OLS S.E are valid", "الـ S.E بتاعة OLS سليمة", "ols|s e|standard error|valid|holds|متحقق|سليم")),
    terms = c("durbin watson|dw", "autocorrelation", "h0", "residual", "ols"),
    nums = c("dw", "dw_p")),

  .tb_def("rse", c("Fit", "الـ fit"),
    q = c("What is the residual standard error, {sigma|1} ms, and what is it used for?",
          "الـ residual standard error بـ {sigma|1} ms يعني إيه، وبيتستخدم في إيه؟"),
    m = c("σ̂ = √MSE = √(SSE / (n − k − 1)) = √({sse|0} / {df|0}) = {sigma|2} ms. It is the typical distance between an observed response time and the fitted value, in the response's own units. It feeds every S.E and interval: S.E of b_j = σ̂ × √[(X'X)^-1]_jj, and a prediction interval is roughly ŷ ± t_critical × σ̂, so a single prediction is uncertain by about ±{pi_half|0} ms.",
          "الـ σ̂ = √MSE = √(SSE / (n − k − 1)) = √({sse|0} / {df|0}) = {sigma|2} ms. هو المسافة المعتادة بين response time المقاس والقيمة المقدّرة (fitted)، بنفس وحدة الـ response. وبيدخل في كل S.E وكل interval: الـ S.E بتاع b_j = σ̂ × √[(X'X)^-1]_jj، والـ prediction interval تقريبًا ŷ ± t_critical × σ̂، يعني أي prediction لوحده عدم اليقين فيه حوالي ±{pi_half|0} ms."),
    fu = c("Why do we divide SSE by n − k − 1 and not by n?",
           "ليه بنقسم SSE على n − k − 1 مش على n؟"),
    concepts = list(
      .cn("the square root of MSE = SSE / df", "الجذر التربيعي لـ MSE = SSE / df", "mse|sqrt|square root|root|sse n k 1|sse df|sse over|الجذر|جذر|sse على"),
      .cn("the typical distance of an observation from the fit", "المسافة المعتادة بين المشاهدة والـ fit", "typical|average distance|distance|spread|size of the residual|typical error|how far|بعد|المسافة|المعتادة|متوسط الخطأ"),
      .cn("in ms (the response's own units)", "بوحدة ms (نفس وحدة الـ response)", "ms|units|same units|milliseconds|بنفس الوحدة|وحدة"),
      .cn("it feeds every S.E and interval", "بيدخل في كل S.E وكل interval", "s e|standard error|interval|feeds|used in|بيدخل"),
      .cn("the uncertainty of a single prediction", "عدم اليقين في prediction واحد", "prediction|predict|prediction interval|single")),
    terms = c("residual standard error|sigma|σ|s e", "mse", "sse", "df|degrees of freedom|n k 1", "prediction interval"),
    nums = c("sigma", "sse", "df")),

  .tb_def("wls_bw", c("Diagnostics", "الـ diagnostics"),
    q = c("Why does Bandwidth stop being significant after WLS (p = {p_wls_bw|2})?",
          "ليه Bandwidth بيبطل يبقى معنوي بعد الـ WLS (p = {p_wls_bw|2})؟"),
    m = c("Under OLS, Bandwidth looks significant (p = {p_ols_bw|5}). OLS gives every run the same weight, including the noisy high-load ones, and its S.E are wrong when the variance is not constant. WLS down-weights the noisy runs (the weight ratio is {weight_ratio|0} to 1) and gives correct S.E. Bandwidth is almost a copy of Packet_Rate (r = {cor_pr_bw|2}), so once the noise is handled it adds nothing: p = {p_wls_bw|2}, and we keep H0 for Bandwidth. Active_Connections stays highly significant. The lesson: significance depends on the S.E, so fix the assumptions first.",
          "مع الـ OLS الـ Bandwidth باين معنوي (p = {p_ols_bw|5}). الـ OLS بيدي كل run نفس الوزن، حتى الـ runs الـ noisy اللي load بتاعها عالي، والـ S.E بتاعته غلط لما الـ variance مش ثابت. الـ WLS بيقلل وزن الـ runs الـ noisy (نسبة الأوزان {weight_ratio|0} لـ 1) وبيدي S.E سليمة. الـ Bandwidth تقريبًا نسخة من Packet_Rate (r = {cor_pr_bw|2})، فبعد معالجة الـ noise مبقاش بيضيف حاجة: p = {p_wls_bw|2} وبنقبل الـ H0 للـ Bandwidth. أما Active_Connections فلسه معنوي جدًا. الدرس: الـ significance بتعتمد على الـ S.E، فنصلّح الـ assumptions الأول."),
    fu = c("Does this mean Bandwidth has no effect on response time? What would you say instead?",
           "ده معناه إن Bandwidth ملوش تأثير على response time؟ كنا هنقول إيه بدل كده؟"),
    concepts = list(
      .cn("OLS gives every run the same weight", "الـ OLS بيدي كل run نفس الوزن", "same weight|equal weight|every run|all runs|ols gives|نفس الوزن|كل run"),
      .cn("the OLS S.E are wrong", "الـ S.E بتاعة OLS غلط", "s e|standard error|wrong|unreliable|not constant|heterosc|غلط|مش ثابت"),
      .cn("WLS down-weights the noisy runs", "الـ WLS بيقلل وزن الـ runs الـ noisy", "down weight|downweight|noisy|weights|weight|less weight|أوزان|وزن"),
      .cn("Bandwidth is correlated with Packet_Rate", "الـ Bandwidth مرتبط بـ Packet_Rate", "packet rate|correlated|collinear|copy|redundant|r 0.93|مرتبط|نسخة"),
      .cn("keep H0: it adds nothing", "نقبل الـ H0: مبيضيفش حاجة", "keep h0|not significant|no longer significant|adds nothing|doesn't add|fail to reject|نقبل|مش معنوي|بيضيف"),
      .cn("fix the assumptions first", "نصلّح الـ assumptions الأول", "assumption|assumptions|depends on the s e|fix the assumptions|الدرس")),
    terms = c("wls|weighted least squares", "ols", "s e|standard error", "h0", "heteroscedasticity|non constant variance|noisy"),
    nums = c("p_wls_bw", "weight_ratio", "cor_pr_bw")),

  .tb_def("knee_boot", c("Saturation", "الـ saturation"),
    q = c("Why does the knee need a bootstrap test instead of the usual F-test?",
          "ليه الـ knee محتاج bootstrap test بدل الـ F-test العادي؟"),
    m = c("We did not fix the knee k in advance: we searched the data for the break point that fits best. The usual F-test treats k as known, so it is far too optimistic (the naive p-value is practically zero). Under H0 (a straight line, no knee) the parameter k is not even identified, so the F distribution is wrong. A parametric bootstrap simulates new data from the straight-line fit, repeats the search for k every time, and compares our F = {knee_F|0} with that distribution. That gives the honest p-value we should report.",
          "إحنا ماثبتناش الـ knee k مقدمًا: دورنا في البيانات على نقطة الكسر اللي بتديلنا أحسن fit. الـ F-test العادي بيعتبر k معروف، فنتيجته متفائلة زيادة عن اللزوم (الـ naive p-value تقريبًا صفر). تحت الـ H0 (خط مستقيم من غير knee) الـ k أصلًا مش identified، فالـ F distribution غلط. الـ parametric bootstrap بيولّد بيانات جديدة من الخط المستقيم، ويعيد البحث عن k كل مرة، ويقارن F = {knee_F|0} بالتوزيع ده. وبكده نطلع الـ p-value الصادقة اللي المفروض نعرضها."),
    fu = c("What does the bootstrap p-value mean, in one sentence?",
           "الـ bootstrap p-value معناها إيه في جملة واحدة؟"),
    concepts = list(
      .cn("k was searched in the data, not fixed", "الـ k اتدوّر عليه في البيانات مش ثابت", "searched|search|estimated from the data|chosen from the data|best break|data driven|not fixed|not known|مش معروف|دورنا|بحثنا|ماثبتناش|اخترناه"),
      .cn("the naive F-test is too optimistic", "الـ F-test العادي متفائل زيادة", "optimistic|too small|too good|naive|inflated|wrong p|متفائل|غلط"),
      .cn("under H0 (no knee) the F distribution is wrong", "تحت الـ H0 (من غير knee) توزيع F غلط", "h0|straight line|no knee|null|not identified|identified|خط مستقيم"),
      .cn("the bootstrap simulates and repeats the search", "الـ bootstrap بيولّد بيانات ويعيد البحث", "bootstrap|simulate|simulates|resample|resampling|repeat|repeats|يولد|محاكاة|يعيد"),
      .cn("an honest p-value", "p-value صادقة", "honest|valid|p value|proper|correct p|الصادقة")),
    terms = c("knee", "bootstrap", "f test|f statistic", "h0", "p value"),
    nums = c("knee_F")),

  .tb_def("tcrit", c("Inference", "الـ inference"),
    q = c("Where does t_critical = {t_crit|2} come from?",
          "الـ t_critical = {t_crit|2} جاية منين؟"),
    m = c("t_critical is the cut-off of a t distribution that leaves 2.5% in each tail, for a two-sided test at α = 0.05. The degrees of freedom are n − k − 1 = {n|0} − 4 − 1 = {df|0}. In R this is qt(0.975, {df|0}) = {t_crit|3}. We reject H0 when |t| > t_critical. With {df|0} df the t distribution is almost the normal one, whose cut-off is 1.96.",
          "الـ t_critical هو الحد في توزيع t اللي بيسيب 2.5% في كل ذيل (tail)، لاختبار two-sided عند α = 0.05. الـ degrees of freedom = n − k − 1 = {n|0} − 4 − 1 = {df|0}. وفي R بتتحسب qt(0.975, {df|0}) = {t_crit|3}. بنرفض الـ H0 لما |t| > t_critical. ومع {df|0} df توزيع t بيقرب جدًا من الـ normal اللي حدّه 1.96."),
    fu = c("What happens to t_critical when the sample is small, and why?",
           "إيه اللي بيحصل للـ t_critical لما العينة تبقى صغيرة، وليه؟"),
    concepts = list(
      .cn("2.5% in each tail, two-sided, α = 0.05", "2.5% في كل ذيل، two-sided، α = 0.05", "2.5|0.025|two sided|two tailed|tail|alpha|α|0.05|ذيل|ذيلين"),
      .cn("df = n − k − 1", "df = n − k − 1", "degrees of freedom|df|n k 1|درجات الحرية"),
      .cn("the t distribution (qt)", "توزيع t (الدالة qt)", "t distribution|student|qt|توزيع t|توزيع"),
      .cn("reject H0 when |t| > t_critical", "نرفض الـ H0 لما |t| > t_critical", "reject|نرفض|بنرفض"),
      .cn("close to the normal (1.96)", "قريب من الـ normal (1.96)", "normal|1.96|طبيعي")),
    terms = c("t critical", "degrees of freedom|df", "alpha|α|0.05", "qt|t distribution", "h0"),
    nums = c("t_crit", "df")),

  .tb_def("cp", c("Selection", "الـ selection"),
    q = c("In all-subsets selection the full model always gets Cp = {cp_full|0}. Why is that built in?",
          "في all-subsets selection الموديل الكامل دايمًا بياخد Cp = {cp_full|0}. ليه ده مبني في الحساب؟"),
    m = c("Mallows' Cp = SSE_p / s² − n + 2p, where s² is the error variance estimated from the full model. For the full model SSE_p / s² is exactly n − p, so Cp = (n − p) − n + 2p = p = {cp_full|0}. A good subset has Cp close to p, meaning little bias. A Cp far above p means the subset left out something important. So for the full model Cp = p tells us nothing; the real comparison is whether a smaller model also has Cp ≤ p.",
          "الـ Mallows' Cp = SSE_p / s² − n + 2p، والـ s² هي تقدير الـ error variance من الموديل الكامل. في الموديل الكامل SSE_p / s² بتساوي n − p بالظبط، فبيطلع Cp = (n − p) − n + 2p = p = {cp_full|0}. الـ subset الكويس بيبقى Cp بتاعه قريب من p، يعني bias قليل. لو Cp أكبر بكتير من p يبقى الـ subset سايب حاجة مهمة بره. فللموديل الكامل Cp = p مش بتقولنا حاجة؛ المقارنة الحقيقية هي: هل موديل أصغر كمان عنده Cp ≤ p؟"),
    fu = c("If the goal is prediction, would you pick by AIC or BIC, and why?",
           "لو الهدف prediction نختار بـ AIC ولا BIC، وليه؟"),
    concepts = list(
      .cn("Cp = SSE_p / s² − n + 2p", "Cp = SSE_p / s² − n + 2p", "sse p s2|sse p|s2|error variance|n 2p|2p|sse على"),
      .cn("s² comes from the full model", "الـ s² من الموديل الكامل", "full model|الموديل الكامل|full"),
      .cn("for the full model Cp = p exactly", "للموديل الكامل Cp = p بالظبط", "cp p|equals p|cp equals|exactly p|بتساوي p|بالظبط"),
      .cn("a good subset has Cp close to p (little bias)", "الـ subset الكويس Cp قريب من p (bias قليل)", "close to p|near p|little bias|no bias|bias|قريب من p"),
      .cn("Cp far above p: something important is missing", "Cp أكبر بكتير من p: ناقص حاجة مهمة", "far above|much larger|larger than p|left out|important|missing|أكبر بكتير|سايب")),
    terms = c("cp|mallows", "sse", "s2|error variance", "bias", "subset"),
    nums = c("cp_full")),

  .tb_def("simulated", c("Method", "الـ method"),
    q = c("Our data are simulated. What does that allow us to claim, and what does it limit?",
          "بياناتنا محاكاة (simulated). ده بيسمحلنا نقول إيه، وبيحدد إيه؟"),
    m = c("The {n_runs|0} runs come from a discrete-event simulation of a web server, not from real traffic. So the coefficients, the knee at {knee|1}% CPU and R² = {r2|3} describe this model server only. The strength is that we know the design and the truth, so we can test assumptions honestly and check our methods. The limit is external validity: real traffic could move the knee, change the variance pattern and the attack mix. So we should not extrapolate or make causal claims about production; we would re-estimate the models on real logs.",
          "الـ {n_runs|0} runs جايين من discrete-event simulation لسيرفر ويب، مش من traffic حقيقي. فالـ coefficients والـ knee عند {knee|1}% CPU والـ R² = {r2|3} بيوصفوا السيرفر ده (الموديل) بس. نقطة القوة إننا عارفين التصميم والحقيقة، فنقدر نختبر الـ assumptions بصدق ونراجع طرقنا. والحد هو الـ external validity: الـ traffic الحقيقي ممكن يحرك الـ knee ويغير نمط الـ variance وخليط الهجمات. فمينفعش نعمل extrapolate ولا ندّعي نتايج سببية على production؛ هنعيد تقدير الموديلات على logs حقيقية."),
    fu = c("Which result in the project would you trust least on real traffic, and why?",
           "أنهي نتيجة في المشروع نثق فيها أقل على traffic حقيقي، وليه؟"),
    concepts = list(
      .cn("simulated, not real traffic", "محاكاة مش traffic حقيقي", "simulat|discrete event|not real|model server|محاكاة|مش حقيقي"),
      .cn("external validity: real traffic may differ", "الـ external validity: الـ traffic الحقيقي ممكن يختلف", "generalis|generaliz|external validity|real traffic|real world|production|real logs|حقيقي|logs"),
      .cn("no extrapolation or causal claims", "من غير extrapolation أو ادعاء سببية", "extrapolat|causal|cause|claims|سببية"),
      .cn("the strength: we know the design and the truth", "نقطة القوة: عارفين التصميم والحقيقة", "known|we know|truth|control|honest|design|strength|عارفين|الحقيقة|التصميم"),
      .cn("re-estimate on real logs", "نعيد التقدير على logs حقيقية", "re estimate|reestimate|re fit|refit|real logs|validate|validation|نعيد|هنعيد|logs")),
    terms = c("simulation|simulated", "external validity|generalise|generalize", "extrapolate|extrapolation", "causal"),
    nums = c("n_runs", "knee", "r2")),

  .tb_def("or", c("Logistic", "الـ logistic"),
    q = c("Interpret the odds ratio of CPU usage in the 'which attack?' model.",
          "تفسير الـ odds ratio بتاع CPU usage في موديل 'which attack?'."),
    m = c("Logistic regression models log(odds) = b0 + b1 X1 + …, so e^b is the odds ratio. For CPU usage the OR is {att_cpu_or|2} per 1 SD ({att_cpu_sd|0} CPU points), with a 95% CI of {att_cpu_lo|2} to {att_cpu_hi|2}. Holding the other indicators fixed, each extra SD of CPU multiplies the odds of an expensive-query flood by {att_cpu_or|2}. OR > 1 raises the odds, OR < 1 lowers them, and OR = 1 means no effect. The CI excludes 1, so CPU usage matters. The effect is multiplicative on the odds, not additive on the probability.",
          "الـ logistic regression بتعمل model لـ log(odds) = b0 + b1 X1 + …، فـ e^b هو الـ odds ratio. بالنسبة للـ CPU usage الـ OR = {att_cpu_or|2} لكل 1 SD ({att_cpu_sd|0} نقطة CPU)، والـ 95% CI من {att_cpu_lo|2} لـ {att_cpu_hi|2}. مع تثبيت باقي المؤشرات، كل SD زيادة في الـ CPU بتضرب الـ odds بتاعة expensive-query flood في {att_cpu_or|2}. لو OR أكبر من 1 الـ odds بتزيد، وأقل من 1 بتقل، ولو يساوي 1 يبقى مفيش تأثير. الـ CI مش شامل 1، فالـ CPU usage مؤثر. التأثير ده مضاعِف على الـ odds مش جمع على الـ probability."),
    fu = c("How does an odds ratio differ from a relative risk?",
           "الـ odds ratio بيختلف عن الـ relative risk إزاي؟"),
    concepts = list(
      .cn("e^b, from log odds", "e^b، من الـ log odds", "log odds|logit|e b|exp|exponent|e^b|odds ratio is e|log odds"),
      .cn("each SD multiplies the odds", "كل SD بتضرب الـ odds", "multipl|times|factor|each extra|per 1 sd|per sd|بتضرب|مضاعف|كل sd"),
      .cn("holding the other indicators fixed", "مع تثبيت باقي المؤشرات", "holding|fixed|other indicators|other predictors|ثابتة|تثبيت|باقي"),
      .cn("OR > 1 raises, < 1 lowers, = 1 no effect", "OR أكبر من 1 يزيد، أقل من 1 يقل، يساوي 1 مفيش تأثير", "greater than 1|above 1|more than 1|less than 1|below 1|equals 1|no effect|أكبر من 1|أقل من 1|يساوي 1|مفيش تأثير|raises|lowers"),
      .cn("the CI excludes 1", "الـ CI مش شامل 1", "ci|confidence interval|excludes 1|doesn't contain 1|not contain 1|not include 1|exclude 1|مش شامل 1|فترة الثقة"),
      .cn("odds, not probability", "الـ odds مش الـ probability", "not probability|not the probability|odds not|not additive|multiplicative|مش probability|مش جمع|مضاعف")),
    terms = c("odds ratio", "log odds|logit|odds", "sd|standard deviation", "ci|confidence interval", "logistic"),
    nums = c("att_cpu_or", "att_cpu_lo", "att_cpu_hi"), logit = TRUE),

  .tb_def("auc", c("Logistic", "الـ logistic"),
    q = c("What does the cross-validated AUC mean, and why cross-validate?",
          "الـ cross-validated AUC معناها إيه، وليه بنعمل cross-validation؟"),
    m = c("AUC is the probability that a randomly chosen expensive-query flood gets a higher predicted probability than a randomly chosen GET flood. 0.5 is a coin flip and 1 is perfect ranking. Our cross-validated AUC is {att_cv_auc|3}, so the model ranks the two attacks correctly almost every time. Cross-validation (K = 10 folds) predicts every run from a model that never saw it, so the AUC is not inflated by over-fitting. The apparent AUC on the training data is optimistic.",
          "الـ AUC هي احتمال إن expensive-query flood مختار عشوائيًا ياخد predicted probability أعلى من GET flood مختار عشوائيًا. 0.5 يعني coin flip و 1 يعني ترتيب مثالي. الـ cross-validated AUC عندنا = {att_cv_auc|3}، يعني الموديل بيرتب الهجومين صح تقريبًا كل مرة. الـ cross-validation (K = 10 folds) بتتنبأ بكل run من موديل ماشافوش، فالـ AUC مش متضخمة بالـ over-fitting. أما الـ apparent AUC على بيانات الـ training فمتفائلة."),
    fu = c("What would an AUC of 0.5 tell us about the indicators?",
           "لو الـ AUC طلعت 0.5 ده يقول إيه عن المؤشرات؟"),
    concepts = list(
      .cn("the probability of ranking a positive above a negative", "احتمال ترتيب الـ positive فوق الـ negative", "probability|randomly|rank|ranks|ranking|higher predicted|احتمال|عشوائي|بيرتب|ترتيب"),
      .cn("0.5 is a coin flip", "0.5 يعني coin flip", "0.5|coin flip|random guess|chance|عملة"),
      .cn("1 is perfect", "1 يعني مثالي", "1 is perfect|perfect|1 means|perfect ranking|مثالي|كامل"),
      .cn("cross-validation: held-out folds", "الـ cross-validation: folds ماشافهاش الموديل", "held out|never saw|unseen|folds|k fold|fold|each run|predicts every run|ماشافوش|بتتنبأ"),
      .cn("the apparent (training) AUC is optimistic", "الـ apparent AUC (training) متفائلة", "over fitting|overfit|optimistic|inflated|apparent|training|متفائل|متضخم")),
    terms = c("auc", "cross validation|cross validated", "over fitting|overfitting|overfit", "fold", "roc|ranking"),
    nums = c("att_cv_auc"), logit = TRUE),

  .tb_def("lrt", c("Logistic", "الـ logistic"),
    q = c("What does the likelihood-ratio test say in the 'will it saturate?' model?",
          "الـ likelihood-ratio test بيقول إيه في موديل 'will it saturate?'؟"),
    m = c("The LR test compares the model with the predictors against the intercept-only model: LR = 2 (logL_full − logL_null) = null deviance − residual deviance. Under H0 (all slopes are zero) it follows a χ² distribution with {sat_df|0} df. Ours is {sat_lrt|0}, far past the cut-off, so we reject H0: packet rate, bandwidth and attack type together predict saturation. It is the logistic version of the overall F-test. McFadden's R² = {sat_mcf|2} shows a moderate fit.",
          "الـ LR test بيقارن الموديل اللي فيه الـ predictors بموديل الـ intercept بس: LR = 2 (logL_full − logL_null) = null deviance − residual deviance. تحت الـ H0 (كل الـ slopes أصفار) بيتبع توزيع χ² بـ {sat_df|0} df. عندنا {sat_lrt|0}، أبعد بكتير من الـ cut-off، فبنرفض الـ H0: الـ packet rate والـ bandwidth والـ attack type مع بعض بيتنبأوا بالـ saturation. ده النسخة الـ logistic من الـ overall F-test. والـ McFadden R² = {sat_mcf|2} بيدل على fit متوسط."),
    fu = c("Why do we use a chi-square and not an F distribution here?",
           "ليه بنستخدم chi-square مش F distribution هنا؟"),
    concepts = list(
      .cn("compared with the intercept-only (null) model", "مقارنة بموديل الـ intercept بس (null)", "intercept only|null model|null|compares|compare|without the predictors|intercept بس|بموديل"),
      .cn("the deviance / log-likelihood", "الـ deviance / log-likelihood", "deviance|log likelihood|logl|likelihood"),
      .cn("a chi-square distribution", "توزيع chi-square", "chi square|chi squared|χ2|χ|chisq"),
      .cn("reject H0: the predictors together matter", "نرفض الـ H0: الـ predictors مع بعض مؤثرة", "reject|together|jointly|نرفض|بنرفض|مع بعض"),
      .cn("the overall F-test, logistic version", "الـ overall F-test، نسخة الـ logistic", "overall|f test|all slopes")),
    terms = c("likelihood ratio|lr test|lr", "deviance", "chi square|χ2|χ", "df|degrees of freedom", "mcfadden"),
    nums = c("sat_lrt", "sat_df", "sat_mcf"), logit = TRUE),

  .tb_def("assumptions", c("Diagnostics", "الـ diagnostics"),
    q = c("List the OLS assumptions and say which ones our data pass.",
          "ذكر الـ OLS assumptions وأنهي واحدة بتنجح فيها بياناتنا."),
    m = c("The assumptions are linearity, independent errors, constant variance, normally distributed errors and no perfect collinearity. Independence passes: Durbin–Watson = {dw|2}. Collinearity is tolerable: the largest VIF is {vif_pr|1}. Constant variance fails: Breusch–Pagan = {bp|1} with p < 0.001, so we use WLS. Linearity fails for CPU usage because of the knee at {knee|1}%, so we add a hinge term. Normality of the residuals we check with a Q-Q plot, and it matters less with n = {n|0} observations.",
          "الـ assumptions هي linearity، واستقلال الـ errors، وثبات الـ variance، وتوزيع الـ errors طبيعي (normal)، وعدم وجود perfect collinearity. الاستقلال بينجح: Durbin–Watson = {dw|2}. الـ collinearity مقبولة: أكبر VIF = {vif_pr|1}. ثبات الـ variance بيفشل: Breusch–Pagan = {bp|1} و p < 0.001، فبنستخدم WLS. الـ linearity بتفشل مع CPU usage بسبب الـ knee عند {knee|1}%، فبنضيف hinge term. أما الـ normality للـ residuals فبنفحصها بـ Q-Q plot، وبتفرق أقل مع n = {n|0} مشاهدة."),
    fu = c("Which of these failures biases the coefficients, and which only damages the S.E?",
           "أنهي فشل من دول بيعمل bias للـ coefficients، وأنهي بيبوّظ الـ S.E بس؟"),
    concepts = list(
      .cn("linearity (and the knee)", "الـ linearity (والـ knee)", "linearity|linear relationship|linear|knee|خطية|خطي"),
      .cn("independence (Durbin–Watson)", "الاستقلال (Durbin–Watson)", "independen|durbin|dw|autocorrelation|استقلال|مستقل"),
      .cn("constant variance (Breusch–Pagan, WLS)", "ثبات الـ variance (Breusch–Pagan, WLS)", "constant variance|homosc|heterosc|breusch|bp|wls|ثبات|variance"),
      .cn("normality of the errors", "الـ normality للـ errors", "normal|q q|qq|normality|طبيعي"),
      .cn("no perfect collinearity (VIF)", "مفيش perfect collinearity (VIF)", "collinear|vif|multicollinear")),
    terms = c("linearity", "homoscedasticity|constant variance|heteroscedasticity", "independence|autocorrelation|durbin watson", "normality|normal", "collinearity|vif"),
    nums = c("dw", "bp", "knee"))
)

teachback_prompt_ids <- function() vapply(TB_DEFS, function(d) d$id, "")

.tb_lang <- function(lang) if (identical(tolower(substr(as.character(lang)[1], 1, 2)), "ar")) "ar" else "en"

teachback_prompt <- function(id, facts, lang = "en") {
  d <- TB_DEFS[[match(id, teachback_prompt_ids())]]
  l <- .tb_lang(lang); i <- if (l == "ar") 2L else 1L
  nums <- lapply(d$nums, function(nm) {
    info <- .TB_FACT_INFO[[nm]] %||% c(nm, 2)
    list(name = nm, value = facts[[nm]] %||% NA_real_, label = info[1], digits = as.integer(info[2]))
  })
  list(id = d$id, topic = d$topic[i], text = .tb_fill(d$q[i], facts), model = .tb_fill(d$m[i], facts),
       follow_up = .tb_fill(d$fu[i], facts),
       concepts = lapply(d$concepts, function(cn) list(label = cn[[l]], syn = cn$syn)),
       terms = d$terms, nums = nums, logit = isTRUE(d$logit), lang = l)
}

teachback_prompts <- function(facts, lang = "en") lapply(teachback_prompt_ids(), teachback_prompt, facts = facts, lang = lang)
