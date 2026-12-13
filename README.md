# DDoS Saturation Lab

**Try it: [saturationlab.site](https://saturationlab.site)** · [Download for Windows](https://github.com/abdelrahman147/saturation-lab/releases/latest/download/SaturationLab-Setup.exe) (260 MB, works offline)

[![The landing page: Boyle the kettle and the Enter the lab button](docs/img/landing.png)](https://saturationlab.site)

How slow does a web server get while it is under a DDoS attack, and can you see it coming? This is my project for
the Modern Regression course (Project 3: DDoS Attack Impact). It predicts a server's response time from four network
indicators: packet rate, bandwidth, active connections and CPU usage.

I could not find a real dataset that fits the brief, and attacking a real server was never an option, so the data are
simulated: 500 attack experiments on a queueing model built with `simmer`. That has one big advantage. The mechanism
behind the data is known, so every model can be checked against it.

The lab climbs a ladder of ten models, from multiple linear regression and polynomial regression up to queueing-theory
fits, a GAM and a random forest. The honest result: the physics-based model did not win. The GAM did, and the app says so.

## What it looks like

| Attack console | Live attack |
|---|---|
| ![Attack console: set the traffic, read the SLA verdict, three prediction intervals and Shapley contributions](docs/img/console.png) | ![Live attack: a flood replay with the early warning firing before the SLA breaks](docs/img/live.png) |
| Move the sliders, get a predicted response time with three 95% intervals and an SLA verdict. | Replay a flood. The detector raises the alarm before response time breaks the target. |

| Model lab | AI analyst |
|---|---|
| ![Model lab: the ten models compared on unseen runs](docs/img/modellab.png) | ![AI analyst answering a question with numbers checked against the models](docs/img/analyst.png) |
| Ten models compared on runs they never saw. | Ask a question in plain words. Every number in the answer is checked against the models. |

Boyle, the kettle, is the status light: calm when the server is fine, boiling when it is not. The whole interface
also works in Arabic.

## Where the brief is covered

| Brief requirement | Where it is |
|---|---|
| Predictors: Packet_Rate, Bandwidth, Active_Connections, CPU_Usage | All models; sliders in the **Attack console** |
| Response: Response_Time (ms) | Every chart and prediction |
| Multiple linear regression, then polynomial regression | Rungs 1 and 2 of the ladder (**Model lab**, **Diagnostics**, **Classical toolkit**) |
| Predicted response time | **Attack console**: value box plus three 95% intervals |
| Expected server load | **Attack console**: server load, traffic headroom and a rate-limit chart; breaking point per attack type |
| Chart: packet rate vs response time | **Overview** and **Attack console**, with a fitted curve per attack type |
| Statistical analysis, VIF (`car`) | **Diagnostics** and **Classical toolkit**: assumption tests, residual plots, VIF, robust SEs, F-tests, Box-Cox, influence |
| CSV files | `data/*.csv`, download buttons, and upload-and-score in **Data and method** |
| User-friendly interface | An Overview landing page, 13 tabs, a Study quiz, presets, a one-line takeaway under every chart (details on demand), Boyle, a kettle mascot whose pressure-gauge face shows the server status, and an AI analyst you can ask |

## Run it

**In the browser:** open [saturationlab.site](https://saturationlab.site). Nothing to install.

**On any Windows PC, no R needed:** download
[SaturationLab-Setup.exe](https://github.com/abdelrahman147/saturation-lab/releases/latest/download/SaturationLab-Setup.exe)
and run it. It installs the lab with its own copy of R and every package (no internet, no admin rights) and adds a
Saturation Lab icon to the Desktop and Start menu. Windows may warn that the file is unsigned: click
More info > Run anyway. To build the installer yourself:
`powershell -ExecutionPolicy Bypass -File installer\build_installer.ps1`. Details in `docs/DELIVERY.md`.

**Windows, with R installed:** double-click `run_app.bat`. It finds R, installs the exact package versions on first start
(5 to 15 minutes, once), and opens the app in your browser.

**Any system:**

1. Install R 4.4 or newer (developed and tested on R 4.6.2). RStudio is optional.
2. Open `ddos-saturation-lab.Rproj` in RStudio, or start R in this folder.
3. Install the exact package versions once: `renv::restore()`.
4. Start the app: `shiny::runApp()`, or open `app.R` in RStudio and click **Run App**.

The data and fitted models are already in `data/` and `artifacts/`. To rebuild them from scratch:

```powershell
Rscript scripts/01_simulate_data.R
```

```powershell
Rscript scripts/02_fit_models.R
```

The first script takes about 75 s (500 simulated experiments, run in parallel); the second about 80 s. Both are seeded:
two rebuilds give identical results.

### The AI analyst setup

The **AI analyst** tab works in three modes:

- **Offline (default, no account needed).** Questions are routed to fixed answer templates that call the same tools.
- **Claude.** Claude (model `claude-opus-5-5`) answers in free form and calls the lab's 21 tools itself (see "The analyst as an agent" below). Sign in once with the Anthropic CLI, `ant auth login` (a Claude Console account; no key to copy), or set `ANTHROPIC_API_KEY`.
- **Model gateway.** Any OpenAI-compatible endpoint (an API gateway or a local server). The app translates its tool calls to Chat Completions and back, so the same verifier checks every number. Set `LAB_LLM_PROTOCOL=anthropic` if the gateway speaks the Messages API instead.

To use the gateway, create a file named `.Renviron` in the project folder (next to `app.R`) with these three lines, then restart R:

```
LAB_LLM_BASE_URL=https://modelflare.dev/v1
LAB_LLM_API_KEY=<your key>
LAB_LLM_MODEL=gpt-6.2-sol
```

For Claude with a key, put `ANTHROPIC_API_KEY=<your key>` in the same `.Renviron` instead.

#### The analyst as an agent (Claude and gateway modes)

Besides the 12 read-only analysis tools, the analyst can act. Every tool returns plain data or an error the model can recover from, and the tab shows each call live as a card (icon, tool, arguments, status, and every web address contacted).

| Tool | What it does |
|---|---|
| `web_search(query, kind)` | `papers`: OpenAlex (free, no key), then Crossref: title, year, venue, DOI, citations, abstract. `web`: the gateway's native search if it has one, else DuckDuckGo plus Wikipedia. At most 8 results. |
| `fetch_page(url)` | Reads one http/https page as text (first 6,000 characters, 15 s, 2 MB). Local, private, link-local and cloud-metadata addresses are refused, and every redirect is checked again. |
| `list_workspace`, `read_workspace_file`, `write_file`, `export_csv` | Work in the **workspace folder** only. `export_csv` writes the scenario predictions, the coefficient tables or the 500 runs. |
| `build_report(title, sections)` | A self-contained, styled HTML report with the model's key numbers and optional charts (PNG inlined). |
| `make_video(kind, attack)` | A 1280x720, 30 fps MP4 with ffmpeg: the attack replay, or the broken-stick fit sweeping in to the knee. |
| `fit_model(formula)` | OLS on the steady-state runs with a whitelisted formula (columns, numbers, `+ - * : ^`, `I()`, `log()`, `sqrt()`, `poly()`), compared with the MLR. |

Choose the workspace in the analyst tab (**Choose folder**, or type a path; **Open folder** shows it in Explorer). It is remembered in `tools::R_user_dir("saturationlab", "config")` and defaults to `outputs/` in the project. Starter prompts: "Find 3 recent papers on DDoS detection with regression and summarise them", "Build a report of the MLR model for Dr. Maha", "Make a video of the HTTP flood replay", "Fit Response_Time ~ CPU_Usage + I(CPU_Usage^2) and compare with the MLR".

Safety rules, enforced in code: there is no shell, no code execution and no delete tool. Files are confined to the workspace (no `..`, no absolute paths, no links that leave it), are never overwritten (`name-2.ext`), are limited to `.md .txt .csv .html .R .json .png .mp4 .gif` and 5 MB. Only search keywords leave the machine, never lab data or keys. Web text is treated as untrusted data. The number verifier counts numbers from every tool, including `fit_model`. ffmpeg is found on the PATH or at `C:/ffmpeg/*/bin/ffmpeg.exe`.

- **Never commit, zip or share `.Renviron`.** It holds your key.
- Set `LAB_OFFLINE=1` to force offline mode, for example for a demo without network.
- The app never stores or logs a key; errors name the host and the HTTP status only.
- `LAB_CLAUDE_MODEL` and `LAB_CLAUDE_EFFORT` change the Claude model and effort.
- If the model cannot be reached, the app answers offline and says so.

### Tests

```powershell
Rscript tests/run_tests.R
```

```powershell
Rscript tests/run_tests.R e2e
```

The first runs the unit and server tests, about 1,000 expectations. The second also drives the real app in headless Chrome
(`shinytest2`) and saves screenshots to `tests/e2e-screenshots/`. With it 1,059 expectations pass and none fail.
The one skipped test calls the live Claude API; enable it with `LAB_TEST_NETWORK=1`.

## The tabs

Boyle is the mascot: a kettle whose pressure-gauge face shows the server status. The saturation knee is its boiling point.

| Tab | What it shows |
|---|---|
| **Overview** | The landing page: the console scenario's SLA state (with Boyle), four headline results read live from the fitted models, the packet-rate chart, how the lab works, and a button that plays the attack replay. |
| **Course map** | Each lecture (Sections 1 to 6, the revision deck, the assignments) and each Project 3 requirement, with the tab where it lives and its key number computed from the fitted models. |
| **Study** | A gamified quiz. See "Study mode" below. |
| **Attack console** | Enter the four indicators or load a scenario. You get the predicted response time with classical, bootstrap and split-conformal 95% intervals and their measured coverage, the server load, an SLA verdict, exact Shapley values ("why this prediction"), a rate-limit chart (response time if all traffic is scaled up or down), the packet-rate chart with a breaking point per attack type, and warnings for saturation and out-of-range inputs. |
| **Live attack** | A 3-minute simulated attack replayed second by second, with measured and predicted response time, an EWMA early-warning detector, and alerts at the warning and at saturation. |
| **AI analyst** | Ask questions in plain English ("How much rate limiting do I need?", "Draft an incident report"). Every number in an answer is checked against the tool results, and the evidence is shown under each answer. |
| **Regression basics** (Analysis menu) | The lecture calculation on the 361 steady-state runs: b = (X'X)^-1 X'Y, the coefficient table with t against t_critical and 95% confidence intervals, the ANOVA table (SSR, SSE, SST) with F against F_critical, confidence vs prediction bands, a simple regression, and extra checks (Durbin-Watson, White, condition number, weighted least squares). |
| **Model lab** (Analysis menu) | The model ladder in two tracks (monitoring and forecasting): repeated 10-fold cross-validation, an extrapolation stress test, and interval coverage over 40 random splits. |
| **Classical toolkit** (Analysis menu) | Nested F-tests, AIC/BIC/leave-one-out comparison, Box-Cox, component-plus-residual plots, influence (Cook's distance, DFBETAS, Bonferroni outlier test), robust (HC3, Huber) checks, and attack type as a factor. |
| **Diagnostics** (Analysis menu) | Breusch-Pagan, Shapiro-Wilk and RESET tests in plain language; four residual plots; VIF; OLS vs HC3 robust standard errors. |
| **Drivers** (Analysis menu) | LMG relative importance with bootstrap intervals, a correlation heatmap, and PCA. |
| **Little's law** (Analysis menu) | The regression that rediscovers L = λW, for all requests and for legitimate users only. |
| **Selection and shrinkage** (Analysis menu) | The saturation knee from a broken-stick fit (with a profile confidence interval and bootstrap test), best subsets, stepwise selection, and ridge, lasso and elastic-net paths. |
| **Logistic regression** (Analysis menu) | "Which attack is it?" and "Will the run saturate?": odds ratios, ridge odds ratios when the plain fit separates the classes, ROC curve, cross-validated AUC and a confusion table. |
| **Data and method** | How the data were made, a variable dictionary, the raw data, CSV upload and scoring, key findings, and references. |

### Study mode

The **Study** tab turns the course into a quiz so you can rehearse before the oral.

- **Quests.** One quest per lecture section (1 to 6) and one for the revision deck. Answer the questions to finish a quest.
- **XP and levels.** Correct answers earn XP, and XP moves you up levels.
- **Mini-games.** "Find the knee", "Reject or keep?" (compare |t| with t_critical or F with F_critical and decide on H0) and "Which model wins?" (use R² and S.E together).
- **AI tutor.** Explains the answers in plain English. It is set up like the AI analyst (see the three modes above).

## How the data were made

There is no public dataset that records these four indicators together with response time under controlled attacks.
So the data come from a **discrete-event simulation** of a web server written with `simmer` (Ucar et al. 2019, *JSS*).
No real network was attacked.

- **Server:** 4 workers, a queue of 150 requests and a 2 s client timeout. Service times are log-normal, and service slows slightly as the queue fills.
- **Traffic classes:**
  - legitimate users: 10 ms of work per request
  - HTTP GET flood: 3 ms, bursty
  - expensive-query flood: 25 ms
- **Runs:** 500 runs of 25 s each (5 s warm-up). Each run draws an attack type, legitimate traffic of 40–180 req/s and a target load of 15–115% of capacity.
- **Saturated runs:** 139 runs are **saturated**: at least 1% of legitimate requests failed. They are shown in the charts but left out of model fitting, because no steady-state model describes a server that is dropping requests. That leaves 361 runs.
- **Checking against the truth:** because the true mechanism is known, the tests can check the models against it. Little's law holds, utilisation matches the offered load, and nonlinear least squares recovers known parameters.

## The model ladder

| Rung | Model | Why it is on the ladder |
|---|---|---|
| 1 | Multiple linear regression | Baseline required by the brief |
| 2 | Polynomial regression (degree 4, chosen by inner CV) | Required by the brief; captures the curve |
| 3 | Gamma GLM, log link | Response times are positive and right-skewed, and their variance grows with the mean |
| 4 | Queueing law, CPU only: R = b0 + S/(1 − CPU/U) | Physics: the M/M/1 "hockey stick" |
| 4b, 4c | Operational-law queueing (utilisation law plus waiting time), capacity estimated (4b) or fixed at 100% (4c) | Forecast track only; shows why a capacity cannot be estimated from light load |
| 5 | Queueing law in packet rate, one curve per attack type | Drives the brief's packet-rate chart and the breaking points |
| 6 | GAM (mgcv, Gamma, REML) | Flexible benchmark: the data choose each curve. The champion |
| 7 | Ridge regression (log scale, Duan smearing) | Copes with multicollinearity (VIF up to 10.8) |
| 8 | Little's-law log-log model | Monitoring model built from queueing theory |
| 9 | Quantile regression (median, log-log) | Models the slow tail that SLAs are written for |
| 10 | Random forest (`ranger`) | The machine-learning comparison |

**Two tracks.** *Monitoring* models use all four indicators. *Forecasting* models leave out Active_Connections,
because by Little's law it is a consequence of slow responses, not a cause. Only forecasting models can answer
"what if traffic grows?".

## Key findings

All figures come from `scripts/02_fit_models.R` and are shown in the app.

1. **Packet rate is a poor measure of attack severity.** Its correlation with response time is 0.09. The fitted queueing curves reach the 100 ms SLA at about 12,000 packets/s for an expensive-query flood and about 24,000 for a GET flood. Both points lie past the highest packet rate observed for that attack (about 9,600 and 19,600), so they are extrapolations of the fitted curves.
2. **Active connections is a symptom, not a cause.** For all requests, the log-log regression gives slopes of 1.002 and −0.998 against Little's law's 1 and −1 (R² = 0.9999). For legitimate users alone the slopes are 0.87 and −0.67, because the law applies to the whole system. Monitoring models that use connections are very accurate (GAM CV MAPE 2.1%). Without connections, the best forecasting models reach 7.2 ms RMSE (polynomial) and 8.6% MAPE (GAM).
3. **A straight line is not enough.** MLR fails all three assumption tests (p < 0.0001), and the F-test for curvature gives F = 143.7 on (6, 350) df. Cross-validated MAPE is 28.6% for MLR, 11.8% for the polynomial and 2.1% for the GAM. Box-Cox asks for a power of about −0.46, between the log and the inverse.
4. **You cannot learn a breaking point you have never approached.** Models were trained on runs below 80% CPU and tested on the 55 runs above it.
   - The CPU-only queueing law with an estimated capacity has an error of 223%, and the operational-law form 380%.
   - Fixing the capacity from system knowledge (100% busy) cuts the error to 32.5%.
   - The GAM extrapolated best: 5.7% with all four indicators and 25.7% without connections, against 18.8% for the polynomial and 24.4% for MLR.
5. **Honest uncertainty, measured over 40 random splits.**
   - GAM split-conformal intervals cover 95.6% of test runs on average, and 94.5% of high-load runs. With only about 11 high-load test runs per split, one bad split can drop to about 82%.
   - The polynomial's classical intervals cover only 62.7% of high-load runs, because they assume constant variance.
6. **Early warning works in both replays.** An EWMA detector watches CPU and packet rate.
   - It was calibrated on 60 minutes of simulated normal traffic for at most 1 false alarm per hour. On another 59 minutes it raised none, though a stretch that short still allows up to about 3 per hour (95% upper bound).
   - It alarmed 50 s before the SLA broke in the GET flood and 44 s before in the query flood.

The champion model for the console is the **GAM**: the interval-capable model with the best extrapolation accuracy.

## Project structure

```
app.R                        Shiny app (navbar: Overview, Course map, Study, Attack console, Live attack, AI analyst, an Analysis menu, Data and method)
run_app.bat                  double-click launcher for Windows
R/simulate.R                 discrete-event simulator (simmer)
R/models.R                   the model ladder: every model is a "spec" with fit/predict/explain
R/ml.R                       random forest rung
R/intervals.R                classical, bootstrap and split-conformal prediction intervals
R/validation.R               cross-validation, stress test, diagnostics, LMG, Little's law
R/classical.R                F-tests, AIC/BIC/LOO, Box-Cox, influence, robust checks
R/course_inference.R         lecture basics: coefficient t-tests, ANOVA and F, bands, Durbin-Watson, White, WLS
R/course_selection.R         saturation knee (broken stick), best subsets, stepwise, ridge/lasso/elastic net
R/course_logistic.R          logistic models, ridge odds ratios, ROC, cross-validated AUC
R/early_warning.R            EWMA control charts, calibration, false-alarm bounds
R/xai.R                      exact Shapley values and traffic-scaling (rate-limit) analysis
R/scenario.R                 one place for console predictions, verdicts, headroom and CSV scoring
R/agent_tools.R              the 12 analysis tools the AI analyst can call (and the registry of all 21)
R/agent_tools_web.R          web_search and fetch_page, with the SSRF guard
R/agent_tools_files.R        the workspace folder, CSV export, reports, videos and fit_model
R/agent.R                    Claude API loop, gateway adapter, number verifier, safe HTML, offline analyst
R/app_*.R                    one file per tab, plus the shared theme (app_theme.R)
R/app_basics.R               Regression basics tab
R/app_selection.R            Selection and shrinkage tab
R/app_logistic.R             Logistic regression tab
R/app_course.R               Course map tab
R/app_study.R                Study tab: quests, XP, levels, mini-games
R/study_bank.R               the question bank for Study mode
R/study_tutor.R              the AI tutor for Study mode
scripts/01_simulate_data.R   writes data/ddos_runs.csv and data/live_traces.csv
scripts/02_fit_models.R      fits and validates everything, writes artifacts/lab.rds
tests/                       testthat suite: simulator, statistics, tools, agent, every tab, end-to-end
docs/VIVA_NOTES.md           questions to expect in the oral exam, with answers
docs/RESEARCH_DIGEST.md      what the research agents found and what was adopted
RESEARCH_BRIEF.md            the research that shaped the project
www/styles.css               the visual identity (tokens, type, motion)
www/fonts/                   IBM Plex Sans and JetBrains Mono (SIL OFL 1.1, licence in OFL.txt)
docs/DESIGN.md               the design system: palette roles, type, the mark, Boyle the kettle mascot
```

## Sharing it

- **For marking:** zip the folder without `renv/library` and without any `.Renviron`. Then double-click `run_app.bat` on the marking machine.
- **As a website:** publish to Posit Connect Cloud or shinyapps.io with `rsconnect`.
  - Without a key, the AI analyst runs offline.
  - To enable Claude there, store the key as the host's secret environment variable, never in a bundled file.
- **As a backup:** record a short screen capture of the main flows.

## Limitations

- The data are simulated. The conclusions describe this simulated server; real servers have more effects (caching, connection reuse, autoscaling).
- The steady-state models do not describe saturated windows. At CPU of 99.5% or more the console still shows a number but flags saturation. Its headroom then becomes a minimum cut, because CPU readings stop at 100%.
- Interval coverage by load band rests on small test samples (about 11 high-load runs per split), so single-split figures vary.
- The rate-limit chart uses the forecasting GAM. Past the "beyond data" line it extrapolates without a coverage guarantee.
- The early-warning lead times come from one replay per attack type, and the false-alarm rate from 59 minutes of normal traffic.
- The AI analyst's number check confirms that each number appears in a tool result, not that the reasoning is right. Claude mode was tested with a scripted stand-in; the live API is covered only by the opt-in test.
