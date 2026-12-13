kb_entry <- function(id, title, keys, text, lecture = "", viva = "") {
  list(id = id, title = title, keys = keys, text = text, lecture = lecture, viva = viva)
}

COURSE_KB <- list(
  kb_entry("slr", "Simple linear regression (SLR)",
    "simple linear regression line slope intercept least squares one predictor fitted y-hat beta1 beta0 sxy sxx scatter",
    "One predictor X and one response Y. The least-squares line ŷ = b0 + b1·x makes the sum of squared residuals as small as possible. Slope b1 = Σ(x − x̄)(y − ȳ) / Σ(x − x̄)² and intercept b0 = ȳ − b1·x̄, so the line always passes through (x̄, ȳ).",
    "Sections 1 to 3 and the revision deck. Example 1 (x = 1 to 5, y = 2, 3, 5, 7, 9) gives x̄ = 3, ȳ = 5.2, b1 = 18/10 = 1.8, b0 = 5.2 − 1.8×3 = −0.2, so ŷ = −0.2 + 1.8x. She always starts from a scatter plot and the table x, y, x − x̄, y − ȳ, products, squares.",
    "Fit the line by hand for a small table and say what the slope means in the cyberattack setting. Use b1 = Sxy/Sxx, then b0 = ȳ − b1·x̄."),
  kb_entry("coef_meaning", "Reading the slope and the intercept",
    "interpret interpretation slope intercept coefficient meaning unit increase holding constant ceteris paribus",
    "Slope: for every 1-unit increase in x, the predicted value ŷ changes by b1 (in MLR: holding the other predictors constant). Intercept: the predicted y when x = 0, which only means something if x = 0 lies inside the data range.",
    "Her phrasing: 'for every 1-unit increase in x, the predicted value (ŷ) increases by 1.8'. Section 4 adds 'holding the other variables constant' for multiple regression.",
    "What does b1 mean here, and is the intercept meaningful? Say the unit, the direction, and whether x = 0 is realistic."),
  kb_entry("mlr", "Multiple linear regression (MLR)",
    "multiple linear regression several predictors packet rate bandwidth active connections cpu usage response time model equation",
    "Y = b0 + b1·X1 + b2·X2 + … + bk·Xk + ε with k predictors. Each b_j is the change in the expected Y for a one-unit increase in X_j with the others fixed. The project brief's model is Response_Time = b0 + b1(Packet_Rate) + b2(Bandwidth) + b3(Connections) + b4(CPU_Usage) + ε.",
    "Section 4 (matrix OLS) and the Project 3 brief: multiple linear regression first, then polynomial regression to look for non-linearity. In the lab this is the Regression basics tab and rung 1 of the Model lab.",
    "Write the equation for this project and interpret one coefficient. Then say which assumptions you checked."),
  kb_entry("ols_matrix", "Matrix OLS: b = (X'X)^-1 X'Y",
    "matrix ols ordinary least squares design matrix normal equations xtx x'x inverse estimator b hat column of ones",
    "In matrix form b = (X'X)^-1 (X'Y). X is the design matrix: a column of ones for the intercept, then one column per predictor. The normal equations (X'X) b = X'Y give the same answer without inverting: solve them by hand or with solve().",
    "Section 4, two routes. Method 1: invert X'X and multiply by X'Y. Method 2: solve the normal equations. Both give the same b. Section 5 then uses the fitted b to get residuals, standard errors and t-tests by hand.",
    "Write b in matrix form, build X for a small data set, and say why X has a column of ones."),
  kb_entry("rsquared", "R² (coefficient of determination)",
    "r squared r2 rsquared coefficient of determination explained variation fit percentage ssr sst perfect fit",
    "R² = SSR / SST = Σ(ŷ − ȳ)² / Σ(y − ȳ)². It is the share of the variation in y that the model explains, between 0 and 1: R² = 1 is a perfect fit, near 1 is a near-perfect fit, 0 means x explains nothing. It never goes down when you add a predictor, so it cannot choose between models of different size.",
    "Revision deck: Model 1 (ŷ = −0.2 + 1.8x) has SSR = 32.4, SST = 32.8, so R² = 98.8%. Model 2 (ŷ = 1.2 + 1.6x) has R² = 87.8%, so Model 1 fits better.",
    "Compute R² from SSR and SST and say what it means. Then: is a higher R² enough to prefer a model?"),
  kb_entry("adj_rsquared", "Adjusted R²",
    "adjusted r squared adj r2 adjusted penalty number of predictors compare models",
    "Adjusted R² = 1 − (1 − R²)(n − 1)/(n − k − 1). It charges a penalty for every predictor, so it only rises when a new variable improves the fit by more than chance. Use it, together with S.E, RMSE or AIC/BIC, to compare models with different numbers of predictors.",
    "The project brief asks to compare models using RMSE and adjusted R². Plain R² is for one model; adjusted R² is for comparing.",
    "Why can R² go up while adjusted R² goes down? Because the new variable adds less than the penalty it costs."),
  kb_entry("sums_squares", "SSR, SSE and SST",
    "ssr sse sst rss sum of squares decomposition regression error total variation explained unexplained",
    "SST = Σ(y − ȳ)² is the total variation around the mean. SSR = Σ(ŷ − ȳ)² is the part the regression explains. SSE = Σ(y − ŷ)² is what is left (she also calls it RSS). They add up: SST = SSR + SSE, and R² = SSR/SST.",
    "Revision deck, key formulas box 8, and Section 6. Check your arithmetic with SST = SSR + SSE.",
    "Give the three sums of squares, show SST = SSR + SSE, and compute R²."),
  kb_entry("standard_error", "S.E of the regression",
    "standard error se s.e residual standard error sigma rmse n-2 degrees of freedom predictions close to actual",
    "S.E = √( SSE / (n − k − 1) ), which is n − 2 for simple regression. It is the typical size of a residual in the units of y (R calls it the residual standard error, sigma). Smaller S.E means the predictions are closer to the actual values.",
    "Revision deck: Model 1 has SSE = 0.4 so S.E = √(0.4/3) = 0.365, against 1.15 for Model 2. Her rule: R² up and S.E down is the ideal direction.",
    "Compute S.E from SSE and df, and say why a smaller one is better."),
  kb_entry("se_coef", "Standard error of a coefficient",
    "standard error of slope se b1 se b0 coefficient stable precise estimate sxx",
    "S.E(b1) = S.E / √Σ(x − x̄)² and S.E(b0) = S.E · √(1/n + x̄²/Σ(x − x̄)²). A small S.E(b1) means the slope is estimated precisely ('the slope is stable'). More spread in x and more data shrink it; noisy data inflate it.",
    "Revision deck: Model 1 has S.E(b1) = 0.1154 and S.E(b0) = 0.383, boxed as 'slope is stable'. In MLR the formula comes from the diagonal of S.E² (X'X)^-1.",
    "What does a small S.E(b1) tell you, and what is it used for next? It is the denominator of t and the half-width of the CI."),
  kb_entry("ttest", "t-test for a coefficient",
    "t test ttest t statistic t critical significant slope b over se reject h0 keep h0 two sided alpha",
    "t = b_j / S.E(b_j). Compare |t| with t_critical (α = 0.05 two-sided, df = n − k − 1). If |t| > t_critical, reject H0: β_j = 0 and call the coefficient significant; otherwise keep H0. The p-value says the same thing: reject when p < 0.05.",
    "Revision deck: t = 1.8/0.1154 = 15.6 against t_critical = 3.182 (df = 3), so reject H0. Section 5: t_critical = 12.706 (df = 1), so t0 = 16.5 is significant but t1 = 5.32 and t2 = 1.78 are not.",
    "State H0 and H1, compute t, compare with t_critical and conclude in words ('the slope is significant')."),
  kb_entry("hypothesis", "Hypotheses and the decision rule",
    "hypothesis h0 h1 null alternative decision rule reject keep fail to reject critical value statistic alpha 0.05",
    "State H0 (e.g. β1 = 0) and H1 (β1 ≠ 0), compute the statistic, compare it with its critical value at α = 0.05, then decide. t: |t| > t_critical → reject H0. F: F > F_critical → reject H0. Always finish with a sentence in the context of the problem.",
    "Her hand-drawn 'Hypothesis' tree splits into H0 and H1, and she wants the explicit words 'Reject H0'. More data means more df and a smaller critical value.",
    "Walk me through the test: hypotheses, statistic, critical value, decision, meaning."),
  kb_entry("pvalue", "p-value",
    "p value pvalue probability evidence small p significance 0.05 reject",
    "The p-value is the probability of a statistic at least this extreme if H0 were true. Small p (below α = 0.05) is evidence against H0, so you reject. It is not the probability that H0 is true, and it says nothing about how big or important the effect is.",
    "The lectures use the critical-value rule by hand; software reports the p-value, which gives the same decision.",
    "What does p = 0.03 mean, and what does it not mean?"),
  kb_entry("ci", "Confidence interval for a coefficient",
    "confidence interval ci confint b plus minus t critical se contains zero 95 percent",
    "CI = b_k ± t_critical · S.E(b_k) with α = 0.05. If the interval excludes 0 the coefficient is significant; if it contains 0 you cannot reject H0: β_k = 0. In R: confint(model).",
    "Revision deck: b1 = 1.8 ± 3.182×0.1154 gives (1.43, 2.17), which excludes 0. b0 = −0.2 ± 3.182×0.383 gives (−1.4, 1.02), which contains 0.",
    "Build the 95% CI for the slope and say what it tells you about H0."),
  kb_entry("ftest", "Overall F-test",
    "f test ftest overall significance f statistic f critical ssr sse k n-k-1 model significant all slopes zero",
    "F = (SSR/k) / (SSE/(n − k − 1)) tests H0: all slopes are 0 against H1: at least one is not. If F > F_critical, reject H0 and call the model significant; otherwise keep H0. It judges the model as a whole, while each t-test judges one coefficient.",
    "Revision deck and Section 6. In Section 6 (n = 4) F = 70.28 is below F_critical = 199.5, so the model is not significant at 5%: with so few degrees of freedom the critical value is huge.",
    "Compute F from SSR, SSE, k and n, compare with F_critical, and conclude. Why can F be significant while a single t is not?"),
  kb_entry("anova_table", "The ANOVA table",
    "anova table analysis of variance source regression error total ss df ms f decomposition",
    "Rows: Regression, Error (residual), Total. Columns: SS (SSR, SSE, SST), df (k, n − k − 1, n − 1), MS = SS/df, and F = MS_regression / MS_error. It is the F-test laid out as a table, and the SS and df columns add up to the Total row.",
    "Section 6 builds the sums of squares by hand and then the overall F-test from them. In R, anova(model) prints the sequential version.",
    "Fill in the missing cells of an ANOVA table from SSR, SSE, n and k."),
  kb_entry("nested_anova", "anova(model1, model2): does a new variable help?",
    "anova model1 model2 nested model comparison extra variable improvement partial f test added variable",
    "For nested models (the smaller one is inside the bigger one), F = ((SSE1 − SSE2)/(df1 − df2)) / (SSE2/df2). A small p-value means the extra terms improve the fit by more than chance. It only compares nested models; for other pairs use AIC, BIC or cross-validation.",
    "Revision deck, task 6: model1 = lm(y ~ x1) against model2 = lm(y ~ x1 + x2), then anova(model1, model2). In the lab the Classical toolkit runs these nested F-tests, for example linear against polynomial.",
    "Which function tests whether adding x2 improves the model, and how do you read its p-value?"),
  kb_entry("model_compare", "Choosing between two models",
    "which model better compare two models lower se higher r2 prefer model 1 model 2 trade off",
    "Do not pick by R² alone. Look at S.E (lower is better), adjusted R², RMSE, and the nested F-test when one model contains the other. If R² is slightly higher but S.E is also higher, the bigger model is not clearly better.",
    "Revision deck: R² = 0.75 with S.E = 2.9 against R² = 0.80 with S.E = 3.5. Her answer: Model 1 is better because it has the lower S.E (predictions are close to the actual values).",
    "Two models, R² and S.E given: which is better and why?"),
  kb_entry("df", "Degrees of freedom",
    "degrees of freedom df n-2 n-k-1 parameters estimated critical value",
    "Degrees of freedom are the number of observations minus the parameters you estimated. Simple regression: n − 2. Multiple regression: n − k − 1. They set t_critical and F_critical: fewer df means a bigger critical value.",
    "Revision deck: n = 5 gives df = 3 and t_critical = 3.182. Section 5: n = 4 with two predictors gives df = 1 and t_critical = 12.706.",
    "How many degrees of freedom does the t-test have here, and where does it enter?"),
  kb_entry("residuals", "Residuals",
    "residual error e y minus y hat fitted values sum to zero residual analysis",
    "A residual is e = y − ŷ: what the model failed to explain for one observation. With an intercept they sum to zero, and SSE is the sum of their squares. All the diagnostics work on residuals: patterns in them show what the model got wrong.",
    "Section 5 computes e = Y − Xb by hand, then SSE and S.E from it. Section 4's exact-fit example has all residuals equal to 0.",
    "Compute the residuals for the fitted line and say what a pattern in them would mean."),
  kb_entry("assumptions", "The regression assumptions",
    "assumptions linearity independence constant variance normality line homoscedasticity errors independent",
    "Linearity of the mean, independent errors, constant variance (homoscedasticity), normal errors for exact t and F tests, and no severe multicollinearity in MLR. Check them with residual plots, the Q-Q plot, Durbin–Watson, a variance test and VIF.",
    "The lab's Diagnostics tab runs each check on the linear model and says what to look for. The brief expects you to state limits honestly.",
    "Name the assumptions and one diagnostic for each."),
  kb_entry("resid_plots", "Residuals vs fitted plot",
    "residual vs fitted plot curve funnel pattern nonlinearity missed shape random cloud around zero",
    "Plot e against ŷ. A flat random cloud around 0 is healthy. A curve means a missed non-linearity (try a polynomial or GAM). A funnel means non-constant variance (try a log scale, WLS or robust errors).",
    "Diagnostics tab: 'Curve: missed nonlinearity. Funnel: non-constant variance.'",
    "You see a curve in the residual plot. What does it mean and what do you try next?"),
  kb_entry("qq", "Q-Q plot and normality",
    "qq plot q-q normal quantile normality heavy tails residuals shapiro bending",
    "A Q-Q plot compares the residual quantiles with normal quantiles. Points near the line are consistent with normal errors; bending at the ends means heavy tails. Heavy tails make classical prediction intervals too narrow in the extremes.",
    "Diagnostics tab: 'Bending at the ends means heavy tails.' This is why the lab also offers bootstrap and conformal intervals.",
    "What does a Q-Q plot that curves away at both ends tell you?"),
  kb_entry("polynomial", "Polynomial regression",
    "polynomial regression quadratic cubic degree squared term nonlinear curve x squared higher order",
    "Add powers of x (x², x³, …) to a linear model to bend the line: y = b0 + b1·x + b2·x² + …. It is still linear in the coefficients, so OLS, t, F and R² all apply. Choose the degree by nested F-tests, adjusted R², or cross-validation, and never extrapolate a polynomial: it swings wildly outside the data.",
    "The Project 3 brief: multiple linear regression, followed by polynomial regression to investigate non-linear relationships. Compare linear and polynomial with anova(), adjusted R², RMSE and S.E.",
    "Why is a polynomial still a linear model, and how do you decide the degree?"),
  kb_entry("interaction", "Interaction terms",
    "interaction term product slope differs by group effect depends on attack type cross term",
    "An interaction (x1·x2) lets the effect of one predictor depend on another. With a category it gives each group its own slope. If the interaction coefficient is significant, never read the main effects alone.",
    "The brief suggests investigating an interaction. In the lab, the Classical toolkit tests whether the attack type changes the slopes.",
    "What does a significant attack-type interaction mean for the packet-rate slope?"),
  kb_entry("dummy", "Dummy (indicator) variables",
    "dummy variable indicator categorical attack type factor baseline level 0 1 coding",
    "A category with two levels becomes a 0/1 column. The coefficient is the average shift in y for the 1-group compared with the baseline 0-group, other predictors fixed. A category with m levels needs m − 1 dummies.",
    "Used for the attack type (HTTP GET flood against expensive-query flood) in the lab's classical tests.",
    "How do you put the attack type into the regression and read its coefficient?"),
  kb_entry("vif", "Variance inflation factor (VIF)",
    "vif variance inflation factor multicollinearity collinear correlated predictors car package inflated standard error",
    "VIF_j = 1 / (1 − R²_j), where R²_j comes from regressing predictor j on the other predictors. A VIF near 1 means no overlap. As a common rule of thumb, above 5 deserves a look and above 10 is severe (a rule of thumb, not from the slides). Large VIFs inflate S.E(b_j), so coefficients become unstable even when the fit is good. In R: car::vif(model).",
    "The brief names the car package for VIF. Packet rate, bandwidth and connections move together under an attack, so expect overlap; the Diagnostics tab shows the table.",
    "What does a high VIF do to the coefficients, and what can you do about it? Drop or combine predictors, or use ridge."),
  kb_entry("multicollinearity", "Multicollinearity",
    "multicollinearity collinearity correlated predictors unstable coefficients signs flip large standard errors",
    "Predictors that are strongly related carry the same information. The model can still predict well, but individual coefficients become unstable: large S.E, wide CIs, signs that flip. Detect it with VIF or a correlation matrix; handle it by dropping or combining predictors, or with ridge regression.",
    "The brief: 'Ridge Regression may be explored if multicollinearity is present'.",
    "Your model predicts well but no t-test is significant. What might be going on?"),
  kb_entry("hetero", "Heteroscedasticity (non-constant variance)",
    "heteroscedasticity heteroskedasticity non constant variance funnel breusch pagan ncv test spread grows with fitted",
    "The residual spread changes with the fitted value, typically a funnel that widens as y grows. Coefficients stay unbiased but the usual S.E, t-tests and intervals are wrong. Test it with Breusch–Pagan or a scale-location plot; fix with a log transform, WLS or robust (HC3) standard errors.",
    "Response times under load grow multiplicatively, so a funnel is expected on the millisecond scale. The Diagnostics tab shows the residual plot and the variance test.",
    "How do you detect non-constant variance, and what do you do about it?"),
  kb_entry("wls", "Weighted least squares (WLS)",
    "weighted least squares wls weights inverse variance fix heteroscedasticity",
    "WLS gives each observation a weight proportional to 1 / its error variance, so noisy points count less: b = (X'WX)^-1 X'WY with W the diagonal weight matrix. It restores efficient estimates and valid S.E when the variance is not constant and you know, or can model, how it grows.",
    "Basics tab shows WLS next to OLS. Ordinary least squares is the special case W = I.",
    "When is WLS better than OLS, and how are the weights chosen?"),
  kb_entry("hc3", "Robust (HC3) standard errors and Huber regression",
    "hc3 robust standard errors huber regression sandwich heteroscedasticity consistent outliers down weight",
    "HC3 standard errors keep the t-tests valid when the variance is not constant, without changing b. Huber regression down-weights large residuals so a few outliers do not drag the fit. Where HC3 errors are much larger than the usual ones, the OLS p-values overstate the evidence.",
    "Classical toolkit tab: 'HC3 errors allow non-constant variance; Huber down-weights large residuals.'",
    "Why would you report HC3 standard errors next to the OLS ones?"),
  kb_entry("dw", "Durbin–Watson test",
    "durbin watson dw autocorrelation serial correlation independent errors time order near 2",
    "DW tests whether neighbouring residuals are correlated. It runs from 0 to 4: near 2 means no autocorrelation, well below 2 means positive autocorrelation (each error resembles the previous one), well above 2 means negative. Autocorrelation makes S.E too small, so t-tests look better than they are.",
    "Basics tab: 'Durbin–Watson near 2 means no autocorrelation.' It matters most for ordered data such as a time trace.",
    "What range does DW take, and what value do you hope to see?"),
  kb_entry("cooks", "Cook's distance",
    "cook cooks distance influential points influence observation outlier leverage 4 over n pull the fit",
    "Cook's distance D_i measures how much all fitted values move if run i is removed. It combines leverage and residual size. A common flag is D_i > 4/n. Look at flagged runs; do not delete them just because they are flagged.",
    "Diagnostics tab marks Cook's distance above 4/n in amber: 'Runs with high leverage and large residuals pull the fit.'",
    "What does a large Cook's distance mean and what do you do with such a point?"),
  kb_entry("leverage", "Leverage and outliers",
    "leverage hat value outlier high leverage studentized residual influential extreme x",
    "An outlier has an unusual y given its x (large residual). A high-leverage point has an unusual x. Only a point that is both can be influential. The hat value h_ii measures leverage; the average is (k + 1)/n.",
    "Classical toolkit includes an outlier test; Cook's distance combines the two ideas.",
    "Difference between an outlier and a high-leverage point?"),
  kb_entry("logistic", "Logistic regression",
    "logistic regression binary outcome log odds probability sigmoid logit classification attack yes no",
    "For a 0/1 outcome (for example 'SLA breached or not'), model the log-odds: ln(p/(1 − p)) = b0 + b1·x1 + …, so p = 1 / (1 + e^−(Xb)). It is fitted by maximum likelihood, not least squares, and always gives a probability between 0 and 1.",
    "The Logistic regression tab turns the same four indicators into a probability of breach, then judges it with a confusion matrix and AUC.",
    "Why not use OLS for a yes/no outcome?"),
  kb_entry("odds_ratio", "Odds and odds ratios",
    "odds ratio exp b logistic coefficient multiplies the odds log odds interpretation",
    "Odds = p/(1 − p). In logistic regression e^b is the odds ratio: a one-unit increase in x multiplies the odds by e^b. An odds ratio of 1 means no effect; above 1 raises the odds, below 1 lowers them.",
    "Logistic tab: coefficients are on the log-odds scale, so exponentiate them to talk about odds.",
    "A logistic coefficient is 0.7. What is the odds ratio and what does it mean?"),
  kb_entry("auc", "ROC curve and AUC",
    "auc roc curve area under curve sensitivity specificity true positive false positive rate threshold ranking",
    "The ROC curve plots the true-positive rate against the false-positive rate for every threshold. AUC is the area under it: the probability that a random positive is scored higher than a random negative. 0.5 is a coin flip, 1 is perfect ranking. AUC does not depend on the threshold you finally choose.",
    "Logistic tab. Always say AUC was measured on data the model did not train on, or it flatters the model.",
    "What does an AUC of 0.5 mean, and why is AUC threshold-free?"),
  kb_entry("confusion", "Confusion matrix and the threshold",
    "confusion matrix threshold cutoff accuracy precision recall sensitivity specificity false alarm miss true positive",
    "Cutting the probability at a threshold gives four counts: true positives, false positives, true negatives, false negatives. Sensitivity (recall) = TP/(TP + FN), specificity = TN/(TN + FP), precision = TP/(TP + FP). Lowering the threshold catches more attacks but raises false alarms.",
    "Logistic tab. In security the cost of a miss and of a false alarm differ, so the threshold is a decision, not a default of 0.5.",
    "How does moving the threshold change sensitivity and false alarms?"),
  kb_entry("ridge", "Ridge regression",
    "ridge regression l2 penalty shrinkage lambda glmnet shrinks coefficients multicollinearity alpha 0",
    "Ridge minimises SSE + λ·Σb_j². The penalty shrinks coefficients toward 0 (never exactly to 0), which stabilises them when predictors are correlated. Standardise the predictors first and pick λ by cross-validation. It trades a little bias for a large drop in variance.",
    "The brief suggests ridge when multicollinearity is present. The Selection and shrinkage tab draws the coefficient paths as λ grows.",
    "Why does ridge help with correlated predictors, and how is λ chosen?"),
  kb_entry("lasso", "Lasso regression",
    "lasso l1 penalty variable selection sparse zero coefficients lambda shrinkage glmnet alpha 1",
    "Lasso minimises SSE + λ·Σ|b_j|. The L1 penalty can set coefficients exactly to 0, so it fits and selects variables at the same time. Larger λ keeps fewer predictors. Pick λ by cross-validation, and remember selected variables are not proven causes.",
    "Selection and shrinkage tab: ridge, lasso and elastic net paths. Ridge keeps everyone and shrinks; lasso drops some.",
    "Difference between ridge and lasso in one sentence?"),
  kb_entry("elastic", "Elastic net",
    "elastic net mix ridge lasso alpha between correlated groups glmnet",
    "Elastic net mixes the two penalties: λ[(1 − α)/2 · Σb² + α · Σ|b|]. It keeps lasso's selection while sharing weight between correlated predictors, which lasso alone handles erratically.",
    "Selection and shrinkage tab: third path alongside ridge and lasso.",
    "When would you choose elastic net over lasso?"),
  kb_entry("cv", "Cross-validation",
    "cross validation cv k fold out of sample test error holdout leave one out generalise overfitting",
    "Split the runs into k folds, fit on k − 1 and score on the one left out, and average. It estimates how the model does on data it has not seen, so it catches overfitting that R² and in-sample SSE hide. Use it to choose λ, the polynomial degree and between models.",
    "Model lab: cross-validation error beside a stress test on heavier load. Selection tab says the in-sample selection is optimistic and cross-validation is the out-of-sample check.",
    "Why is the training R² a poor guide to future accuracy?"),
  kb_entry("aic_bic", "AIC and BIC",
    "aic bic information criterion akaike bayesian penalised likelihood lower is better model selection tie",
    "AIC = −2 log L + 2p and BIC = −2 log L + p·ln n. Lower is better. Both reward fit and penalise parameters; BIC penalises harder, so it picks smaller models. Differences under about 2 are ties.",
    "Classical toolkit: 'Lower AIC, BIC and leave-one-out error are better; gaps under about 2 in AIC or BIC are ties.'",
    "AIC says model A, BIC says model B. Why might they disagree?"),
  kb_entry("cp", "Mallows' Cp",
    "mallows cp criterion subset full model p parameters rss s squared",
    "Cp = RSS / s² − n + 2p, with s² from the full model, so the full model has Cp = p by construction. A good smaller model has Cp close to or below p.",
    "Selection and shrinkage tab, all-subsets table, next to adjusted R², AIC and BIC.",
    "How do you read Cp for a subset model?"),
  kb_entry("subsets", "All-subsets and stepwise selection",
    "all subsets stepwise forward backward selection best subset step predictors choose variables",
    "With four predictors there are 15 non-empty subsets, so you can fit them all and compare adjusted R², AIC, BIC and Cp. Stepwise methods add or drop one variable at a time. Selection uses the same data it is judged on, so p-values after selection are optimistic.",
    "Selection and shrinkage tab: 'Ticks mark the best model under each criterion.'",
    "Why are p-values after stepwise selection too optimistic?"),
  kb_entry("rmse", "RMSE and MAE",
    "rmse mae root mean squared error mean absolute error bias prediction error units",
    "RMSE = √(mean of squared errors) and MAE = mean of absolute errors, both in the units of y (milliseconds here). RMSE punishes big misses more. Bias = predicted minus measured; a negative bias means the model is too optimistic about heavy load. Compare them on held-out data.",
    "Model lab: 'RMSE and MAE in ms. Bias = predicted minus measured.' The brief asks to compare models using RMSE and adjusted R².",
    "Which punishes large errors more, RMSE or MAE?"),
  kb_entry("mape", "MAPE and the log scale",
    "mape mean absolute percentage error log scale relative error percent",
    "MAPE is the average absolute error as a percentage of the true value, so a miss of 5 ms is judged against a 20 ms or a 2000 ms response. On a log scale errors are relative, which matches how response times behave.",
    "Model lab: 'MAPE on a log scale.'",
    "Why report a percentage error for response times?"),
  kb_entry("log_transform", "Log transform and Box–Cox",
    "log transform box cox right skewed skew multiplicative transformation response time variance",
    "If the response is strongly right-skewed, or errors grow with the level of y, model log(y). Coefficients then act multiplicatively (a % change), and the spread often becomes constant. Box–Cox searches the power λ that makes the residuals most normal; λ = 0 means log. Remember to back-transform predictions.",
    "The brief: consider a log transformation if the outcome is strongly right-skewed. The Classical toolkit shows the Box–Cox plot.",
    "When do you log-transform y, and how do you read a coefficient afterwards?"),
  kb_entry("knee", "The knee and broken-stick regression",
    "knee broken stick piecewise segmented hinge breakpoint saturation cpu threshold profile likelihood changepoint",
    "A broken stick has two straight pieces joined at a knee c: y = b0 + b1·x + b2·(x − c)+. The knee is estimated, so the usual F-distribution does not apply: the lab quotes a bootstrap p-value. The knee depends on the scale (ms or log) and the sample, so say where it comes from.",
    "Selection and shrinkage tab, 'Where the server saturates': the dashed line is the estimated knee and the shaded band is its 95% profile-likelihood interval.",
    "What is the knee, and why is the F-test for it not an ordinary F-test?"),
  kb_entry("gam", "Generalised additive model (GAM)",
    "gam generalised additive model smooth spline mgcv penalised flexible nonlinear effective degrees of freedom edf",
    "A GAM replaces each linear term with a smooth function: y = b0 + s1(x1) + s2(x2) + …. The wiggliness is penalised, so the data choose how curved each effect is (effective degrees of freedom, edf; edf near 1 means a straight line). It is flexible, yet each predictor's effect can still be plotted and read.",
    "Model lab: the GAM sits beside the linear model and the polynomial on the same ladder. It is the 'other way' to handle the non-linearity the brief asks about.",
    "How is a GAM different from a polynomial, and what does edf tell you?"),
  kb_entry("pi_vs_ci", "Prediction interval vs confidence interval",
    "prediction interval confidence interval mean response new observation wider uncertainty 95 percent",
    "A confidence interval is for the average response at given x; a prediction interval is for one new run, so it also contains the run-to-run noise σ and is always wider. Quote the prediction interval when you promise something about the next observation.",
    "The Attack console shows prediction intervals. The brief asks for predictions, so say which of the two intervals you mean.",
    "Why is a prediction interval wider than a confidence interval at the same x?"),
  kb_entry("conformal", "Conformal prediction intervals",
    "conformal prediction interval split conformal coverage guarantee calibration residual quantile distribution free finite sample",
    "Split conformal: fit the model on training runs, compute absolute residuals on a held-out calibration set, take their (1 − α) quantile q, and report ŷ ± q (multiplicative on the log scale). It guarantees about 95% coverage without assuming normal errors, but on average over runs, not at every x.",
    "Attack console: 'Each bar should contain the true response time 95% of the time; coverage is measured on unseen test runs.' The lab compares classical, bootstrap and conformal intervals.",
    "What does conformal prediction guarantee, and what does it not?"),
  kb_entry("bootstrap", "Bootstrap",
    "bootstrap resample case bootstrap percentile interval refit without formula",
    "Resample the runs with replacement, refit the model many times, and use the spread of the refitted predictions (plus a resampled residual) as an interval. It needs no formula and no normality assumption, but it still trusts the model's shape.",
    "Used for the bootstrap prediction interval and for the knee's p-value in the lab.",
    "How does a bootstrap interval differ from a formula-based one?"),
  kb_entry("littles", "Little's law",
    "little law littles law l equals lambda w queue length arrival rate time in system concurrency log log slopes",
    "L = λ·W: the average number of requests in the system equals the arrival rate times the average time each spends there. So W = L/λ, and on logs ln W = ln L − ln λ: a regression of ln W on ln L and ln λ should give slopes +1 and −1 if the law holds. That is the lab's check.",
    "Little's law tab: tests the two slopes with a linear hypothesis test and says whether the simulated server obeys the law.",
    "State Little's law and what slopes you expect in the log-log regression."),
  kb_entry("queueing", "Queueing and saturation",
    "queueing queue saturation utilisation utilization rho capacity mm1 blows up nonlinear heavy load",
    "In a simple queue with arrival rate λ and service rate μ, utilisation is ρ = λ/μ and the mean time in system is 1/(μ − λ). It grows slowly at low load and then explodes as ρ approaches 1. That is why a straight line fits well at normal load and fails near saturation.",
    "This is the mechanism behind the knee and behind the queueing-law curves in the Attack console. Regression describes the curve; queueing theory explains it.",
    "Why does response time rise slowly and then suddenly under a flood?"),
  kb_entry("ddos_indicators", "DDoS indicators and the four predictors",
    "ddos indicators packet rate bandwidth active connections cpu usage predictors denial of service traffic response time",
    "Packet_Rate (packets per second), Bandwidth (utilisation), Active_Connections and CPU_Usage are the four indicators; Response_Time (ms) is the outcome Y. A flood pushes packet rate and connections up, which loads the CPU, which slows the answers. The indicators move together, so expect correlation between them.",
    "Project 3 brief: Estimate how abnormal increases in network traffic may affect server performance and response time.",
    "Which indicators would you watch to see an attack coming, and why do they overlap?"),
  kb_entry("attack_types", "HTTP GET flood vs expensive-query flood",
    "http get flood expensive query flood attack types volumetric application layer cpu heavy requests",
    "A GET flood sends very many cheap requests, so packet rate and connections soar. An expensive-query flood sends fewer requests that each cost a lot of CPU, so the server saturates at a much lower packet rate. The same regression can behave differently for the two, which is why the attack type enters as a dummy or an interaction.",
    "Attack console and Live attack tabs replay both attack types on the simulated server.",
    "Why does one packet rate mean different things for the two attack types?"),
  kb_entry("early_warning", "Early warning with an EWMA control chart",
    "early warning ewma control chart alarm detector statistical process control control limit false alarm lead time",
    "An EWMA chart smooths an indicator, z_t = λ·x_t + (1 − λ)·z_(t−1), and raises an alarm when z leaves its control limits learned from normal traffic. It asks 'has traffic stopped looking normal?', which can fire while the server is still fast, whereas a regression of the present gives little warning.",
    "Live attack tab and the early-warning module: limits are learned on attack-free traffic and calibrated on a second stretch so false alarms stay rare.",
    "Why can a control chart warn earlier than a regression model?"),
  kb_entry("shapley", "Shapley values (drivers)",
    "shapley values drivers explanation contribution feature attribution xai baseline additive",
    "Shapley values split a prediction into one contribution per input, averaged over all orders of adding the inputs, so contributions plus the baseline add up exactly to the prediction. They describe how the model uses its inputs, not what causes what.",
    "Drivers tab: 'Red bars push this input slower, blue faster; together they add up exactly to the prediction.'",
    "Do Shapley values prove that packet rate causes the slowdown?"),
  kb_entry("extrapolation", "Extrapolation",
    "extrapolation outside data range beyond training range unreliable prediction heavier load",
    "Predictions outside the range of the data the model was fitted on are guesses: the shape may change (saturation) and intervals are too optimistic. Always check that your inputs lie inside the observed range.",
    "Tools in the lab flag extrapolation, and the Model lab's stress test uses heavier load than the model was trained on.",
    "Why is it dangerous to predict at a packet rate higher than any in the data?"),
  kb_entry("simulated", "Simulated data and its honesty",
    "simulated data discrete event simulation simmer not real traffic synthetic limitation known mechanism",
    "All runs come from a discrete-event simulation of a web server under attack, not from a real network. The upside is that the true mechanism is known, so models can be checked against it; the downside is that conclusions describe the simulator. Say this out loud in the discussion.",
    "Data and method tab. The brief wants limits explained honestly.",
    "Your data are simulated. What can and can't you conclude?"),
  kb_entry("corr_causation", "Correlation is not causation",
    "correlation causation causal association confounding regression coefficients not causes",
    "A significant coefficient says x and y move together in these data, holding the other predictors fixed. It does not prove x causes y: a hidden variable or reverse causation can produce the same pattern. A designed simulation lets you argue about mechanism, which real logs rarely do.",
    "She asks for interpretations 'in the context of the potential cyberattack', so word them as association unless the mechanism is known.",
    "A coefficient is significant. Does that prove causation?"),
  kb_entry("sla", "SLA and headroom",
    "sla service level agreement target response time headroom breach capacity threshold safe load",
    "The SLA is the maximum response time you promise (for example in ms). Headroom is how much more traffic the server can take before the predicted response time crosses it. The lab reports it with an interval, so the verdict says how sure it is.",
    "Attack console: server load, headroom and the SLA verdict for the current scenario.",
    "How would you tell an operator how close the server is to breaching its SLA?"),
  kb_entry("r_functions", "R commands the course uses",
    "r commands lm summary anova confint predict car vif functions code r squared sigma coefficients",
    "lm(y ~ x1 + x2) fits the model; summary(model) gives coefficients, S.E, t, p, R², the residual standard error and F; summary(model)$r.squared and $sigma extract pieces; anova(m1, m2) compares nested models; confint(model) gives CIs; predict(model, newdata) predicts; car::vif(model) gives VIFs.",
    "Sections 1 to 6 and the revision deck, written with both <- and = for assignment.",
    "Which R command gives the F-test for adding a variable, and which gives the VIFs?")
)

KB_STOP <- c("a", "an", "the", "of", "to", "in", "on", "at", "is", "are", "was", "were", "be", "it", "its", "this", "that",
             "these", "those", "and", "or", "for", "with", "as", "by", "from", "do", "does", "did", "how", "what", "why",
             "when", "which", "who", "can", "could", "should", "would", "will", "you", "your", "me", "my", "i", "we", "our",
             "she", "her", "he", "his", "they", "them", "about", "tell", "explain", "simply", "simple", "mean", "means",
             "meaning", "lecture", "lectures", "maha", "dr", "discussion", "ask", "connect", "connects", "please", "give",
             "show", "there", "here", "if", "so", "than", "then", "not", "no", "but", "any", "all", "also", "into", "out",
             "up", "one", "used", "use", "using", "get", "have", "has", "had", "tab", "card", "chart", "plot", "note", "notes", "time", "curve")

kb_tokens <- function(x) {
  x <- tolower(paste(x, collapse = " "))
  x <- gsub("²", "2", x, fixed = TRUE)
  x <- gsub("’|‘", "'", x)
  rules <- c(
    "\\(?x'x\\)?\\^?-?1?" = " xtx ", "x ?prime ?x" = " xtx ",
    "r[- ]?squared|r2\\b|r\\^2|coefficient of determination" = " rsquared ",
    "adjusted +rsquared|adj\\.? *rsquared" = " adjrsquared ",
    "t[- ]test" = " ttest ", "f[- ]test" = " ftest ",
    "durbin[- ]?watson" = " durbinwatson ", "\\bdw\\b" = " durbinwatson ",
    "cook'?s( distance)?" = " cooks ", "little'?s( law)?" = " littles ",
    "\\bs\\.e\\b\\.?|std\\.? error|standard error" = " standarderror ",
    "q[- ]q" = " qq ", "p[- ]value" = " pvalue ", "log[- ]odds" = " logodds ",
    "variance inflation( factor)?" = " vif ", "ddos|dos attack" = " ddos ",
    "heteroske?dasticity|heteroscedasticity|non[- ]?constant variance" = " hetero ",
    "multi[- ]?collinear(ity)?" = " multicollinearity ", "broken[- ]stick" = " knee ")
  for (i in seq_along(rules)) x <- gsub(names(rules)[i], rules[[i]], x, perl = TRUE)
  tok <- unlist(strsplit(x, "[^a-z0-9]+"))
  tok <- tok[nzchar(tok) & !(tok %in% KB_STOP)]
  tok <- ifelse(nchar(tok) > 3 & grepl("[^s]s$", tok) & !grepl("(ss|us|is)$", tok), sub("s$", "", tok), tok)
  tok <- tok[!(tok %in% KB_STOP)]
  tok[nchar(tok) >= 2 | grepl("^[0-9]$", tok)]
}

kb_term_counts <- function(tokens) {
  if (!length(tokens)) return(numeric())
  tb <- table(tokens)
  stats::setNames(as.numeric(tb), names(tb))
}

kb_build_index <- function(kb = COURSE_KB) {
  docs <- lapply(kb, function(e) {
    kb_tokens(c(rep(e$title, 3), rep(e$keys, 3), e$text, e$lecture))
  })
  vocab <- sort(unique(unlist(docs)))
  N <- length(docs)
  dfreq <- vapply(vocab, function(t) sum(vapply(docs, function(d) t %in% d, logical(1))), numeric(1))
  idf <- log((N + 1) / (dfreq + 1)) + 1
  mat <- vapply(docs, function(d) {
    v <- numeric(length(vocab)); names(v) <- vocab
    tc <- kb_term_counts(d)
    v[names(tc)] <- (1 + log(tc)) * idf[names(tc)]
    n <- sqrt(sum(v^2)); if (n > 0) v / n else v
  }, numeric(length(vocab)))
  list(vocab = vocab, idf = idf, mat = mat, ids = vapply(kb, function(e) e$id, ""))
}

.kb_cache <- new.env(parent = emptyenv())
kb_index <- function() {
  if (is.null(.kb_cache$index)) .kb_cache$index <- kb_build_index()
  .kb_cache$index
}

kb_retrieve <- function(question, context = "", n = 2, context_weight = 0.3, min_score = 0.08) {
  ix <- kb_index()
  q <- kb_term_counts(kb_tokens(question))
  cx <- kb_term_counts(kb_tokens(substr(paste(context, collapse = " "), 1, 3000)))
  v <- numeric(length(ix$vocab)); names(v) <- ix$vocab
  add <- function(tc, w) {
    tc <- tc[names(tc) %in% ix$vocab]
    if (length(tc)) v[names(tc)] <<- v[names(tc)] + w * (1 + log(tc)) * ix$idf[names(tc)]
  }
  add(q, 1); add(cx, context_weight)
  nv <- sqrt(sum(v^2))
  empty <- data.frame(id = character(), title = character(), score = numeric(), stringsAsFactors = FALSE)
  if (nv == 0) return(empty)
  score <- as.numeric(crossprod(ix$mat, v / nv))
  o <- order(score, decreasing = TRUE)
  o <- o[score[o] >= min_score]
  o <- utils::head(o, n)
  if (!length(o)) return(empty)
  data.frame(id = ix$ids[o], title = vapply(COURSE_KB[o], function(e) e$title, ""),
             score = round(score[o], 4), stringsAsFactors = FALSE)
}

kb_get <- function(id) {
  for (e in COURSE_KB) if (identical(e$id, id)) return(e)
  NULL
}

kb_intent <- function(question, intent = NULL) {
  if (!is.null(intent) && length(intent) && intent %in% c("explain", "lecture", "viva")) return(intent)
  q <- tolower(question)
  if (grepl("lecture|dr\\.? ?maha|course|slides|syllabus", q)) return("lecture")
  if (grepl("would she ask|discussion|viva|oral|examiner|exam question|ask me", q)) return("viva")
  "explain"
}

first_sentence <- function(x) {
  m <- regmatches(x, regexpr("^.*?[.!?](?=\\s|$)", x, perl = TRUE))
  if (length(m) && nzchar(m)) m else x
}

kb_answer <- function(question, context = "", intent = NULL, lang = "en", n = 2) {
  hits <- kb_retrieve(question, context, n = n)
  ar <- identical(substr(tolower(as.character(lang)[1]), 1, 2), "ar")
  head_line <- if (ar) "**الـ AI مش متصل دلوقتي.** الإجابة دي مش متولدة: هي من ملاحظات الكورس الموجودة جوه الـ lab."
               else "**Offline mode.** The AI is not connected, so this is not a generated answer. It comes from the course notes built into the lab."
  if (!nrow(hits)) {
    miss <- if (ar) "ملقيتش ملاحظة في الكورس تطابق السؤال. جرّب تكتب اسم المفهوم، مثلاً VIF أو t-test أو R² أو Cook's distance."
            else "I could not find a course note that matches. Try naming the concept, for example VIF, t-test, R², Cook's distance or conformal intervals."
    return(list(text = paste(head_line, "", miss, sep = "\n"), ids = character(), hits = hits))
  }
  e <- kb_get(hits$id[1])
  intent <- kb_intent(question, intent)
  body <- switch(intent,
    lecture = paste0(if (nzchar(e$lecture)) paste0("**How it connects to Dr. Maha's lectures.** ", e$lecture, "\n\n") else "",
                     e$text),
    viva = paste0(if (nzchar(e$viva)) paste0("**A question she could ask.** ", e$viva, "\n\n") else "",
                  "**The idea.** ", e$text),
    e$text)
  out <- paste0(head_line, "\n\n**From the course notes: ", e$title, "**\n\n", body)
  if (nrow(hits) > 1) {
    e2 <- kb_get(hits$id[2])
    out <- paste0(out, "\n\n**Also in the notes: ", e2$title, ".** ", first_sentence(e2$text))
  }
  list(text = out, ids = hits$id, hits = hits)
}
