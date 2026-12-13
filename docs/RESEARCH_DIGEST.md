# Research digest: what twelve agents found, and what we did with it

On 10 December 2026, twelve research agents (ten on Sonnet, two on Haiku) each wrote a report on how to improve the DDoS Saturation Lab. The topics were: (1) explainable AI, (2) AI features, (3) end-to-end testing, (4) gaps in classical regression, (5) machine-learning additions, (6) validating the simulated data, (7) website versus desktop delivery, (8) demo polish, (9) a Claude tool-calling agent, (10) a citation check, (11) a check against the course brief, and (12) a code and statistics audit. The reports were cross-checked against the code. This digest summarises each one and says, for every main recommendation, whether it was **Adopted**, **Adapted** (done differently) or **Not adopted**. Adoption was checked by reading the code in `R/`, `app.R`, `scripts/02_fit_models.R`, `tests/testthat/` and `www/styles.css`, not taken from the reports. Several reports mark claims as unverified or "from memory"; those hedges are kept here.

**Contents**
1. Explainable AI
2. AI features
3. End-to-end testing
4. Classical regression gaps
5. Machine-learning additions
6. Validating the simulated data
7. Website versus desktop
8. Demo polish
9. Claude tool-calling agent
10. Citation check
11. Brief compliance check
12. Code and statistics audit
13. Corrections the research caught
14. Tally

---

## 1. Explainable AI
**Question:** How can the Explain tab show why a prediction is what it is, and what to change?

**Key findings**
- With 4 predictors there are only 2^4 = 16 coalitions, so exact Shapley values need no package: 16 `predict()` calls per background row, about 1,600 per scenario with 100 background rows (timing is an estimate in the report).
- Interventional Shapley on correlated data (Packet_Rate and Bandwidth, r = 0.93) evaluates unusual combinations, so credit is shared, not causal. A Mahalanobis plausibility guard should flag these.
- Counterfactuals should only move variables an operator controls; CPU, Bandwidth and Packet_Rate are largely effects of the attack. Without a plausibility term the optimiser returns answers like "set CPU to 3%".
- ALEPlot is archived on CRAN (2025-06-17). The report's versions (kernelshap 0.9.1, shapviz 0.10.4, counterfactuals 1.0.0, DALEX 2.5.4) were read from CRAN on 2026-12-10. Method papers (Apley and Zhu 2020; Aas, Jullum and Løland 2021; Wachter et al. 2017) were cited from memory.

**What we did with it**
- **Adopted:** exact interventional Shapley in milliseconds, with a unit test that contributions add up to the prediction (R/xai.R, `shapley_exact`; R/scenario.R, `scenario_shapley`; tests/testthat/test-xai.R).
- **Adopted:** Mahalanobis extrapolation guard on inputs (R/scenario.R, `range_check`, uses `lab$mahal`).
- **Adapted:** the counterfactual "SLA fixer". Instead of a numerical optimiser, one lever is used: total traffic scaled by s, with CPU following the utilisation law, producing a headroom or required rate cut (R/xai.R, `sla_headroom`, `scale_at_sla`). The file explains why the forecast model is used (connections are a consequence of slowness).
- **Not adopted:** ALE and ICE panel (time and scope).
- **Not adopted:** DALEX/modelStudio appendix (the report itself said to skip it).
- **Not adopted:** `counterfactuals` MOC comparison (report called it optional and heavy).

## 2. AI features
**Question:** Which AI features would impress a regression professor without harming statistical integrity?

**Key findings**
- Ranked: (1) a tool-using "SOC analyst" with a code-enforced verifier (estimated 14-18 h), (2) a statistician reviewer built on a deterministic fact sheet (6-8 h), (3) an incident report for the live replay (4-6 h), (4) a viva tutor.
- Central rule: the LLM never computes; every number must come from a tool result and be checked by R code, not by a second LLM.
- Prompt injection routes: uploaded CSVs and column names. Mitigations: tools return aggregates, are read-only, and tool output is treated as data.
- Demo risk: no key or no network. Provide an offline mode and say which mode is active.
- Sources (URLs from memory, unverified until opened): Anthropic "Building effective agents", OWASP LLM Top 10, Simon Willison's "lethal trifecta", Toolformer, PAL, Chain-of-Verification.

**What we did with it**
- **Adopted:** tool-grounded analyst with 12 read-only tools (R/agent_tools.R, `analyst_tools`; R/agent.R, `run_agent`; R/app_analyst.R).
- **Adapted:** the verifier. Instead of structured claims, R extracts every number from the answer, compares it with tool results at displayed precision, flags unmatched numbers and allows one rewrite (R/agent.R, `verify_answer`, `extract_numbers`).
- **Adopted:** offline mode and a scripted stand-in for Claude (R/agent.R, `run_offline`, `fake_claude_transport`).
- **Adopted:** injection defences: the system prompt says tool results are data, the model never sees raw rows, tools are read-only (R/agent.R header and system prompt).
- **Adopted:** agent tests with a mock transport, including ungrounded numbers and loop limits (tests/testthat/test-agent.R).
- **Adapted:** incident report: a "Draft an incident report" question answered from the early-warning tool, downloadable as Markdown (R/agent.R, `offline_answer`; R/app_analyst.R). There is no standalone report button.
- **Not adopted:** statistician-reviewer fact sheet (time and scope; the `regression_diagnostics` and `classical_tests` tools cover part of it).
- **Not adopted:** viva tutor (time and scope).

## 3. End-to-end testing
**Question:** How should the Shiny app be tested end to end on Windows?

**Key findings**
- Plan: about 60 tests in 5-8 minutes; `testServer()` module tests first, then a shinytest2 smoke test over all tabs.
- shinytest2 0.6.0 (CRAN 2026-11-10) needs Chrome; Chrome was found on the machine. `find_chrome()` on Windows does not detect Edge; set `CHROMOTE_CHROME`.
- Use a long `load_timeout` (60 s suggested) because Windows start-up is slow, and run from the project root because `app.R` loads `artifacts/lab.rds`.
- Avoid screenshot comparisons for pass/fail. A fake LLM provider keeps tests off the API.
- Not verified by the report: `session$elapse` with `invalidateLater`, the axe-core injection, ellmer mocking, CI details.

**What we did with it**
- **Adopted:** `testServer` tests for every tab module (tests/testthat/test-modules.R).
- **Adopted:** pure-function tests for models, Shapley, scenarios, uploads, early warning, simulator (test-models.R, test-xai.R, test-scenario-upload.R, test-early-warning.R, test-simulator.R, test-agent-tools.R).
- **Adopted:** real-browser end-to-end tests that click through every tab and fail on server or JavaScript errors, with `load_timeout = 120000` (tests/testthat/test-e2e.R). They run only with `LAB_E2E=1`.
- **Adopted:** fake LLM through `LAB_FAKE_LLM=1`, so the e2e run needs no key.
- **Adopted:** screenshots are saved as evidence in `tests/e2e-screenshots/`, never compared.
- **Not adopted:** axe-core accessibility checks (time and scope).
- **Not adopted:** GitHub Actions CI (time and scope).
- **Not adopted:** shinyloadtest (the report rated it low value on Windows).

The suite now has 56 `test_that` blocks in 9 files (counted from the code).

## 4. Classical regression gaps
**Question:** What would a regression professor expect that the app did not show?

**Key findings** (all numbers from the report's own R run on the 361 steady-state rows; sources were not fetched)
- Nested F-test, MLR vs degree-4 polynomial: F = 143.7 on 6 df, p < 2e-16.
- Fit criteria: MLR adjusted R2 0.833, AIC 2699, PRESS-RMSE 10.40 ms; Poly4 adjusted R2 0.951, AIC 2263, PRESS-RMSE 5.99 ms. AIC from different response scales is not comparable.
- Box-Cox: lambda-hat -0.46 (95% CI -0.53 to -0.38) for MLR and -0.27 (-0.36 to -0.19) for Poly4. Both exclude 0, so "Box-Cox suggests log" is not strictly true.
- Attack type is the strongest gap: adding it gives F = 484; adding its four slope interactions gives F = 1174 (linear response); residual sum of squares falls from 36,108 to 2,292.
- Influence: 24 runs exceed the 4/n Cook's distance cut-off; refitting with Huber `rlm` moves the Bandwidth coefficient from 0.363 to 0.094.
- Centering does not change car::vif GVIF (CPU block 13.8, packet-rate block 102.3). The data have no replicated rows, so a pure-error lack-of-fit test is undefined.

**What we did with it**
- **Adopted:** nested F-tests, including block tests and the attack-type tests (R/classical.R, `nested_f`, `classical_toolkit`).
- **Adopted:** fit-criteria table with PRESS or leave-one-out RMSE, with the log model's AIC Jacobian-adjusted to be comparable (R/classical.R, `loo_rmse_lm`, `crit`).
- **Adopted:** Box-Cox profiles with the honest wording "log is a practical compromise; the data want a stronger transformation" (R/classical.R; R/app_classical.R).
- **Adopted:** attack type as a factor with interactions (R/classical.R, `m_attack`, `m_inter`).
- **Adopted:** influence diagnostics: Cook's distance, DFFITS, DFBETAS, `car::outlierTest` (R/classical.R).
- **Adopted:** robust regression (`MASS::rlm`) beside OLS and HC3 standard errors (R/classical.R, `robust`).
- **Adapted:** partial-residual plots drawn in ggplot2 from `ct$partial` instead of `car::crPlots` and `avPlots` (R/app_classical.R, `output$crplots`).
- **Not adopted:** WLS; centering (the report showed it does not fix GVIF); splines; stepwise or LASSO selection; lack-of-fit test (undefined without replicates); confidence band beside the prediction band; standardised coefficients. All are time and scope, except the two the report itself said not to claim.

A new "Classical Toolkit" tab holds these (app.R, R/app_classical.R).

## 5. Machine-learning additions
**Question:** Which ML methods add real insight beyond the regression ladder?

**Key findings** (from memory; no web fetching, versions unverified)
- A tree model cannot predict above the largest response time it was trained on, so an extrapolation bake-off (train CPU < 80%, test above) should show trees failing where queueing models hold.
- Early warning needs rates of change or residuals against a normal baseline, because a model of the present cannot lead. The report expected CUSUM/EWMA to fire first on a ramp and isolation forest to be noisy.
- An attack-type classifier (multinomial logistic) would score near-perfect AUC partly because the simulator generates the classes.
- Conformal coverage is expected to collapse under extrapolation because exchangeability fails.
- Caution: data are autocorrelated at 2-second resolution, which understates false alarms for CUSUM/EWMA.

**What we did with it**
- **Adapted:** the bake-off. Only a ranger random forest was added to the ladder and the stress test (R/ml.R, `make_rf`; R/models.R, `rf`, `rf_f`); no xgboost, Gaussian process or hybrid.
- **Adapted:** early warning. One method, an EWMA chart on CPU and Packet_Rate, calibrated to false alarms per hour on independent normal traffic, with lead time reported (R/early_warning.R, `ewma_chart`, `calibrate_L`, `early_warning_summary`). The report's four-detector comparison was not built.
- **Not adopted:** attack-type classifier (time and scope).
- **Not adopted:** quantile-regression-forest conformal intervals (time and scope).

## 6. Validating the simulated data
**Question:** Can the simulated data be checked against real data?

**Key findings**
- No public dataset found has Response_Time with packet rate, bandwidth, connections and CPU under DDoS. CIC-DDoS2019, CIC-IDS2017/2018 and UNSW-NB15 have flow features only. The report says this means "not found in a standard search", not proof.
- Closest candidates (marked verified by the report): an IEEE DataPort Raspberry Pi dataset (1,860 rows, UDP flood only) and a 2023 HTTP-GET log dataset in Applied Sciences. Items marked from memory include Alibaba and Google traces.
- Proposed validation: a localhost-only load test with an open-loop generator (k6), calibrate on low load, predict held-out rates, check Little's law and the saturation knee. About one working day.
- Published practice (Urgaonkar et al., verified): queueing predictions fall within 95% intervals of measurements. The 5-10% utilisation and 10-30% response-time error thresholds are from memory.

**What we did with it**
- **Adopted:** an honest provenance statement that no public dataset exists and the data are simulated (README.md, "no public dataset"; docs/VIVA_NOTES.md).
- **Not adopted:** the local load test (time and scope; it is listed as future work in docs/VIVA_NOTES.md).
- **Not adopted:** calibration and held-out comparison against real measurements, which depends on the load test.

## 7. Website versus desktop
**Question:** Should the app be shared as a website, a desktop installer, or both?

**Key findings**
- Recommended: a hosted link plus a zip with a double-click launcher as offline fallback. Not a true installer.
- shinyapps.io free tier: 5 apps, 25 active hours a month (checked 2026-12-10). Connect Cloud free-plan credits could not be retrieved. Hugging Face free-tier reports conflict (unverified).
- Shinylive cannot hide an API key; Electron tools (electricShine, RInno) are stale; do not use them.
- Key handling: server-side environment variable, never in the repo or zip, plus a spend limit.
- Unverified by the report: Shinylive size, ellmer under webR, the exact shinyapps.io environment-variable setting.

**What we did with it**
- **Adopted:** key read from `ANTHROPIC_API_KEY` or an Anthropic login, never logged (R/agent.R, `llm_credentials`).
- **Adopted:** the chat degrades to offline templates without a key, and the other tabs keep working (R/agent.R, `analyst_mode`).
- **Adopted:** skipped Shinylive and Electron.
- **Adapted:** README gives local run steps only (README.md). It still says R 4.4 or newer, while `renv.lock` pins R 4.6.2.
- **Not adopted:** hosted deployment (no deployment files in the project; time and scope).
- **Not adopted:** `run_app.bat` launcher (no such file in the project root).

## 8. Demo polish
**Question:** What polish gives the most impact in a 10-minute demo using packages already installed?

**Key findings**
- Installed (from `renv.lock`): shiny 1.15.0, bslib 0.12.0, plotly 4.12.1. The brief's "bslib 5" is really Bootstrap 5.
- Ranked: toasts (20 min), popovers and a model card (30 min), busy indicators (10 min), downloadable report (45-90 min), presentation mode (25 min), guided tour (skip).
- Accessibility: `critical #dc3c3d` on `#191919` is about 3.9:1 (the report's estimate, not run through a checker); add a visible focus ring.
- Borrowed ideas (from memory): annotated timeline, severity pill, SLO line.
- Unverified: busy-indicator docs fetch failed; Grafana, Datadog and Cloudflare pages not read.

**What we did with it**
- **Adopted:** busy indicators (app.R, `shiny::useBusyIndicators`).
- **Adopted:** focus ring (www/styles.css, `:focus-visible`).
- **Adopted:** annotated live timeline: SLA line, red saturated windows, early-warning marker (R/app_live.R).
- **Adapted:** toasts as `shiny::showNotification` for early warning and saturation, not bslib `toast()` (R/app_live.R).
- **Adapted:** downloadable report as the analyst's Markdown download, not a parameterised rmarkdown HTML file (R/app_analyst.R, `output$download`).
- **Not adopted:** popovers and model card; `input_task_button`; presentation mode; guided tour (report said skip); contrast change for the red (the colour is unchanged in R/app_theme.R). All time and scope.

## 9. Claude tool-calling agent
**Question:** How should a Claude-powered tool-calling agent be built in R Shiny?

**Key findings**
- CRAN versions (read 2026-11/12): ellmer 0.5.2, shinychat 0.5.0, querychat 0.4.2, vitals 0.4.1. All code in the report is untested.
- Prices per million tokens, input/output: Haiku 5.5 $0.10/$0.50, Sonnet 5.5 $2/$10, Opus 5.5 $4/$20. A demo session was estimated (not measured) at about $0.05-0.15 on Sonnet. No free API tier; $5 minimum.
- ellmer 0.5.2 has no mock helper; use a seam such as a `chat_factory` and fakes.
- Validate tool inputs, cap tokens and turns, never send the raw dataset, handle 401 and 429 errors.
- Unverified: shinychat module IDs, whether `vitals` runs registered tools.

**What we did with it**
- **Adapted:** the agent chat tab calls the Messages API directly through httr2, not ellmer and shinychat, with a model chosen by the `LAB_CLAUDE_MODEL` setting (default `claude-opus-5-5`) (R/agent.R, `llm_http_transport`, `llm_config`; R/app_analyst.R).
- **Adopted:** offline tests with a fake transport (tests/testthat/test-agent.R; test-agent-tools.R).
- **Adopted:** range and type validation inside tools (R/agent_tools.R, `arg_num`, `arg_enum`).
- **Adopted:** turn cap (`max_turns = 8`) and a test that the loop stops after too many tool calls.
- **Not adopted:** vitals evaluation; typed structured output; querychat (all time and scope).

## 10. Citation check
**Question:** Are the references in the README, brief and app correct?

**Key findings**
- 43 rows checked: 35 correct, 8 with a problem. Evidence came from search results and DOI pages; most full texts were not opened.
- One error: Liu et al. 2022 was cited in the brief but missing from the list.
- One could not be verified: the IJACSA 2026 queueing paper (no authors or DOI found).
- Minor: the Mirkovic et al. TDSC year (2008 vs 2009 in different records); truncated titles for Sharafaldin 2019 and Angelopoulos and Bates; Aas et al. title paraphrased; NetSecBed authors missing; one row (tidymodels conformal page) not fetched.
- No outright errors in the app's own references (R/app_data.R).

**What we did with it**
- **Adopted:** applied the main fixes: Liu et al. 2022 entry added, the IJACSA entry removed, Denning and Buzen DOI warning removed, Grömping spelling unified, Ramsey venue and Fox and Monette volume added (RESEARCH_BRIEF.md; R/app_data.R).
- **Not adopted:** title and author polish for Sharafaldin, Angelopoulos and Bates, and NetSecBed (time and scope). The Mirkovic year is unclear: the brief now says 2009, and the report said to confirm on IEEE Xplore.

## 11. Brief compliance check
**Question:** Does the app meet the course brief, and is the wording consistent?

**Key findings**
- All requirements Met except ggplot2 (Missing: plotly only) and Bandwidth (Partly: absolute Mbit/s, not a utilisation share).
- Checked against the CSV by the report: 139 saturated and 361 stable runs; correlation of Packet_Rate and Response_Time 0.092 on stable runs; VIF of Packet_Rate 10.83; Little's-law slopes 1.002 and -0.998. Other figures could not be checked because Rscript was not installed.
- 26 text issues, for example the saturation definition differing between the data (failures of at least 1%) and the console (CPU at least 99.5%), mixed units ("pkt/s", "packets/s", "req/s"), and README statements out of date.

**What we did with it**
- **Adopted:** ggplot2 is now used (R/app_classical.R) and 9 of the 26 text fixes are in the code (see section 13).
- **Not adopted:** the other 14 text fixes, plus 3 not verifiable (time and scope; see section 13).

## 12. Code and statistics audit
**Question:** Are there bugs or over-claims in the code and statistics?

**Key findings** (each reproduced by running code; no critical defects)
- M1: "5x repeated 10-fold CV" had only 2 distinct fold sets, so SEs and the 1-SE flag were wrong.
- M2: conformal high-load coverage over 40 re-splits (CPU > 80% band): GAM 0.945, Gamma GLM 0.795, poly 0.716; classical poly 0.627. One split had shown 11 of 11.
- M3: the packet-rate "breaking point" (24,038 and 12,253 pkt/s) is above every observed rate (max 20,283 and 9,647), and the packet model has the worst CV MAPE, 70.6%.
- M4: the CSV scorer crashed on non-numeric values, Inf and silently dropped rows beyond 5,000.
- Checked and correct: simulator identities, leakage controls, conformal index, Duan smearing, Gamma quantiles, and README/VIVA figures matching `lab.rds`.

**What we did with it**
- **Adopted:** most fixes (M1, M3 labelling, M4, m1, m2, m5, m6, m7). Details are in section 13.
- **Not adopted:** the selection-leakage note (scope; section 13). The M2 wording and the README limitation line were fixed later, when README and viva notes were rewritten.

---

## 13. Corrections the research caught

**Audit (report 12)**

| Finding | Status | Where |
|---|---|---|
| M1 CV repeats were identical | **Fixed** | R/validation.R `cv_ladder` draws all fold sets up front; R/models.R `with_seed` restores the RNG. |
| M2 "conformal fixes high load" came from one lucky split | **Fixed.** A 40-split coverage study and table exist (R/intervals.R `coverage_over_splits`; Model Lab), and README and viva notes now quote the 40-split averages and the bad-split 10th percentile. | README.md "Key findings" 5; docs/VIVA_NOTES.md "Prediction intervals". |
| M3 breaking point lies beyond observed data | **Fixed (labelling).** Chart says "fitted, beyond data"; the agent tool returns `beyond_observed_data`; README says "fitted limits". The packet model itself is unchanged. | R/app_console.R; R/agent_tools.R; README.md line 88. |
| M4 upload crash and silent truncation | **Fixed** | R/scenario.R `score_upload`: coerces and drops bad rows with a message, never gives "Within SLA" outside the data; tests in test-scenario-upload.R. |
| m1 poly negative predictions | **Fixed** | `PRED_FLOOR_MS` clipping and a warning (R/scenario.R, R/app_console.R). |
| m2 2 s timeout never fires | **Fixed (wording)** | R/app_data.R line 25 now says failures are queue-full drops. |
| m3 doc mismatches | **Fixed.** App header and upload wording match; README now says the console still shows a number at saturation but flags it. The interval study chooses the polynomial degree on each training set (stated in the viva notes). | README.md "Limitations"; docs/VIVA_NOTES.md. |
| m4 selection and leakage items | **Still open** (unclear whether intended) | scripts/02_fit_models.R. |
| m5 Little's law is near an identity | **Fixed (wording)** | R/app_lab.R line 461: "holds almost by construction". |
| m6 GAM bootstrap inflation and seed | **Fixed** | R/intervals.R uses effective parameters (`n_params`, R/models.R) and `with_seed`. |
| m7 console inconsistencies | **Fixed** | "at least 97% busy" when saturated (R/app_console.R); plot marker uses the debounced `nd()`. |

**Brief check (report 11)**

| Finding | Status | Where |
|---|---|---|
| ggplot2 missing | **Fixed** | R/app_classical.R |
| Bandwidth as utilisation share | **Still open** (stored as Mbit/s) | R/simulate.R |
| Fixed (9 of 26 text issues): saturation wording in console, "Model verdict" now used in both tabs, attack-name annotations, "Within 1 SE of best", `tolower` verdict labels, silent 5,000-row truncation, "No complete rows" message, "trust the intervals less", the "any of the models" phrase | **Fixed** | R/app_console.R, R/app_lab.R, R/app_data.R, R/scenario.R, R/app_live.R |
| Still open (14 of 26): "A queueing law..." (R/app_data.R:65); rung numbering 4b vs 5 (README.md:74); "real users" (R/app_data.R:22); preset names (scripts/02_fit_models.R:148); `pkt/s` (R/app_theme.R:45); "worker threads" (R/simulate.R:18); undefined "MLR" (R/app_data.R:60); "ramp up" (R/app_live.R:27); "first 5 as warm-up" (R/app_data.R:43); "Predictor (brief)" (R/app_data.R:12); "second by second" (README.md:47); "load gauge" (README.md:13); the README file tree (README.md:104); "R (4.4 or newer)" (README.md:21) | **Still open** | as listed |
| Unclear (3 of 26): "you are at 45% of it", "effects multiply", "notes under every chart" | **Unclear** | not re-checked line by line |

**Citation check (report 10)**

| Finding | Status | Where |
|---|---|---|
| Liu et al. 2022 missing from list | **Fixed** | RESEARCH_BRIEF.md line 180 |
| IJACSA 2026 entry unverifiable | **Fixed** (entry removed) | RESEARCH_BRIEF.md |
| Denning and Buzen DOI warning | **Fixed** | RESEARCH_BRIEF.md line 155 |
| Grömping spelling, Ramsey venue, Fox and Monette volume | **Fixed** | RESEARCH_BRIEF.md; R/app_data.R |
| Sharafaldin and Angelopoulos titles truncated | **Still open** | RESEARCH_BRIEF.md lines 152, 168 |
| NetSecBed authors | **Still open** | RESEARCH_BRIEF.md line 156 |
| Mirkovic et al. TDSC year | **Unclear** (brief says 2009; report said confirm on IEEE Xplore) | RESEARCH_BRIEF.md line 150 |

## 14. Tally
Counting the marked items above (sections 10-12 count as two each: fixes applied and fixes left): **Adopted 30, Adapted 10, Not adopted 32.** Most "Not adopted" items are optional extras the reports themselves ranked low, but five are not minor: the M2 wording, the README line 118 claim, the local load test, a hosted deployment, and the 14 open text fixes.
