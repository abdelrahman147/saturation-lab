# Modern Regression Project: Research Brief

Prepared 10 December 2026 from 14 research agents (10 deep-research, 4 fact-check), plus spot checks of key citations.
Course brief: *Modern Regression: Cybersecurity Applied Group Projects* (Level 3, AI – Cybersecurity).

---

## 1. Bottom line

**Pick Project 3 (DDoS Attack Impact) and build a "DDoS Saturation Lab".** It's a regression study grounded in queueing theory, tested on data we generate and measure ourselves, and delivered as a Shiny app with a live attack simulator.

Why Project 3 beats the other five:

| Criterion | Why Project 3 wins |
|---|---|
| Data | It has the best data option of all six: we can **generate and measure real response-time data legally on our own machine**. Projects 1, 4 and 6 have no real continuous target anywhere. |
| Fit with the brief | The brief itself asks for linear regression and then polynomial regression for nonlinearity, so nonlinearity is the whole story. |
| Theory | Queueing theory predicts *exactly* how response time should explode as a server saturates, so we can test theory against data. |
| Demo | A live "attack ramps up, server collapses" simulation is far more striking than a static form. |
| Statistical depth | It covers nonlinearity, heteroscedasticity, severe multicollinearity, tail risk and extrapolation, and every one of them is a real problem in this data, not an add-on. |

If the group is assigned a different project, see section 9. Each project has its own research-grade angle.

---

## 2. What makes it research-grade (7 ideas)

1. **A model derived from theory.** Response time is modelled with the queueing law $R = \dfrac{S}{1-\rho}$ (M/M/1), where $\rho$ is server utilisation. We also fit its M/G/1 (Pollaczek–Khinchine) variant $R = E[S] + \dfrac{\lambda E[S^2]}{2(1-\rho)}$ using nonlinear least squares (`nls`), and compare it with plain regression. The estimated service capacity $\mu$ becomes an interpretable parameter, "the server's breaking point".
2. **Rediscovering Little's Law.** Little's Law says concurrent connections = throughput × time in system ($L = \lambda W$). So in a log-log regression of response time on active connections and request rate, the coefficients should come out close to **+1 and −1**. Showing that our regression rediscovers a fundamental law is a strong viva moment. It also reveals that `Active_Connections` is partly a *consequence* of slow responses (endogenous), which is an important modelling insight.
3. **An extrapolation stress test.** We train on low and medium load and test on unseen high load. Hypothesis: polynomial and GAM models break down past the training range, while the 2–3-parameter queueing model extrapolates. We test this and report the result whatever it turns out to be.
   > **Result (after building):** the hypothesis was wrong as stated. A queueing law whose capacity is *estimated* from light-load data extrapolates worst of all (stress-test MAPE 223% with CPU only, 380% for the operational-law form), because a breaking point cannot be learned from data that never approaches it. Fixing the capacity from system knowledge (100% busy) cuts the error to 33%. The GAM extrapolated best (5.7% with all four indicators; 26% without active connections). See README, "Key findings".
4. **Honest uncertainty.** Every prediction gets **three intervals side by side**: classical, bootstrap, and split-conformal (or conformalized quantile regression). A held-out coverage check then shows which one actually achieves its promised 95%.
5. **Multicollinearity as a finding, not a nuisance.** Packet rate, bandwidth, connections and CPU are all driven by one underlying "load". Their VIFs will be huge and coefficient signs may flip. We handle it with ridge regression and a PCA "latent load" variable, and explain why the individual coefficients can't be read as causal effects.
6. **Modelling the tail, not just the mean.** Quantile regression for p95 response time, because service-level agreements (SLAs) are written for the slow tail. Following Mirkovic et al., the app declares a "denial of service" when p95 exceeds a quality-of-service (QoS) threshold.
7. **A parameter-recovery simulation study** (the ADEMP framework of Morris et al., 2019). Because our simulator has known true parameters, we can show which methods recover them and which diagnostics catch the problems we deliberately planted.

---

## 3. Data plan (three tiers)

**Tier A: discrete-event simulation in R (main dataset).**
- `simmer` (JSS 2019) simulates a web server: legitimate traffic plus attack traffic, *c* worker threads, a finite queue, and timeouts.
- To avoid circularity (the queueing formula simply recovering the formula we simulated), the simulator is **deliberately non-ideal**:
  - bursty, heavy-tailed attack arrivals (not Poisson)
  - log-normal service times
  - a finite buffer that drops requests
  - CPU overhead per connection
- The simple M/M/1 formula is then only an *approximation* that has to earn its place.
- Every parameter is documented in a data-generating-process table with a fixed seed.

**Tier B: real measured data (validation).**
- Run our own server (nginx or a small web app) in Docker on **our own machine (localhost only)**.
- Sweep the request rate over about 20–30 levels with repeats, using a constant-rate load generator (`wrk2` or `k6`). This avoids "coordinated omission", which hides slow responses.
- Log response time (mean and p95), CPU %, active connections, packet rate and bandwidth.
- This real data tests whether models fitted on the simulation still hold.

**Tier C: CIC-DDoS2019 (optional calibration).**
- Real DDoS flow data from the Canadian Institute for Cybersecurity, free to use with citation.
- It has **no response-time or CPU column**, so it cannot supply our outcome. We only use it to make the simulator's attack-rate distributions realistic.

**Disclosure:** the report states clearly which results come from simulated data and which from measured data. Examiners accept synthetic data when it is documented, validated and not passed off as real.

**Ethics:** load tests run only against our own local server. No external targets, no shared or university networks, no public attack scripts.

---

## 4. Model ladder

| Rung | Model | Purpose | R tools |
|---|---|---|---|
| 0 | EDA | Show the hockey-stick curve, the skew, and the variance fanning out | `ggplot2` |
| 1 | Multiple linear regression (MLR, required by the brief) | Baseline. Diagnostics reveal curvature, uneven variance and huge VIFs | `lm`, `car::vif`, `lmtest::bptest` |
| 2 | Polynomial regression (required by the brief) | Degree chosen by cross-validation. Good fit in range; tested on extrapolation | `poly`, `rsample` |
| 3 | Log / Box-Cox / Gamma GLM | Fixes variance that grows with the mean | `MASS::boxcox`, `glm(Gamma("log"))` |
| 4 | **Queueing NLS** (M/M/1, M/G/1) | Physics-informed model with interpretable capacity μ | `nls`, `minpack.lm`, `boot` |
| 5 | GAM | Flexible benchmark | `mgcv::gam(method="REML")` |
| 6 | Ridge / PCA latent load | Multicollinearity | `glmnet`, `prcomp` |
| 7 | Quantile regression (p95) | Tail and SLA risk | `quantreg::rq` |
| 8 | Little's Law log-log model | Theory check | `lm` |

Robust standard errors (HC3, via `sandwich`) are reported wherever residual variance is uneven.

## 5. Validation protocol
- Every model is scored on the same repeated 10-fold splits (same seed, same rows). Error is reported as RMSE and MAE on the **original millisecond scale**.
- **Extrapolation test:** train on the lower load levels and test on the top levels.
- Any preprocessing that is tuned on data (transforms, ridge λ) happens *inside* the training folds, so the test folds never influence it.
- Repeated runs at the same load level stay together in one fold, so no near-duplicate rows leak between training and test.
- The final choice is the simplest model within one standard error of the best.

---

## 6. App design (Shiny + bslib, dark SOC style)

| Tab | Contents |
|---|---|
| **Attack Console** | Inputs → predicted response time with classical, bootstrap and conformal intervals; "distance to saturation" gauge; QoS verdict; **breaking point** (the packet rate where p95 crosses the SLA, found by inverse prediction) |
| **Live Attack** | Real-time simulation: the attack ramps up, response time streams in, the model's prediction band is overlaid, and an alarm sounds at the SLA |
| **Model Lab** | Toggle models; cross-validation comparison table; extrapolation-test chart |
| **Diagnostics** | Residuals, Q-Q, scale-location, Cook's distance, VIF, Breusch-Pagan, each with a "what this means" note |
| **Why this prediction?** | Per-prediction contribution waterfall plus LMG relative importance (share of R²) |
| **Little's Law** | The rediscovery result, interactive |
| **Data & Method** | Data-generating-process table, simulated vs measured disclosure, references; downloadable report |

App structure: modules in `R/`; statistics as plain R functions with unit tests (`testthat`); models precomputed and saved with `saveRDS` so the app stays fast; `renv` to pin package versions.

---

## 7. Tech stack (all current on CRAN as of Dec 2026)

`shiny`, `bslib`, `plotly`, `ggplot2`, `car`, `lmtest`, `sandwich`, `mgcv`, `quantreg`, `glmnet`, `MASS`, `minpack.lm`, `boot`, `simmer`, `rsample`, `relaimpo`, `probably` (conformal intervals), `shinytest2`, `renv`.

Notes from the CRAN check:
- `fastshap` was **removed from CRAN** in May 2026. Use `kernelshap` and `shapviz` instead.
- `lmtest` hasn't had a release since 2022, but it is mature and still the standard choice.

---

## 8. Risks and how we handle them

| Risk | Mitigation |
|---|---|
| Circularity: the simulation just confirms its own formula | Non-ideal simulator, plus real measured data as the honest test (Tier B) |
| Response time diverges as ρ → 1 | Keep measurements below saturation; treat timeouts separately |
| Near-collinear predictors | Report VIFs; use ridge or PCA; make no causal reading of individual coefficients |
| Repeated runs aren't independent | Average per load level, or cluster-robust standard errors |
| Heavy-tailed latency | Log or Gamma models; quantile regression |
| Windows-specific noise in the load test | Docker or WSL2; pin CPU cores; document the hardware |
| Viva questions on any method | Plain-language method notes written for every technique in the app |

---

## 9. If you're assigned a different project

| Project | Signature idea | Key method | Best data |
|---|---|---|---|
| **1. Attack Risk** | Real, error-corrected CIC-IDS2017/2018 data; the target is the *proportion of malicious flows per time window* (a real measured quantity, not a made-up score) | Beta regression plus a GAM `ti(Failed_Logins, Traffic)` interaction surface; time-blocked cross-validation | Corrected CIC-IDS (Engelen et al. 2021; Liu et al. 2022) |
| **2. Password** | "Why entropy fails, shown by regression": reproduce the published finding that naive entropy overstates strength for patterned passwords | zxcvbn guess number as the target; spline or GAM vs polynomial; quantile regression for a conservative estimate; **shinylive, so the password never leaves the browser** (all needed packages are available in webR) | Synthetic password generator (no leaked password dumps) |
| **4. Phishing** | A calibrated, uncertainty-aware risk score with a collinearity story (ridge trace); features extracted from a pasted email | Beta regression vs OLS vs elastic net | MeAJOR / PhiUSIIL plus documented synthetic data |
| **5. Server** | "Where is the knee, and does memory pressure move it?" | Segmented regression, `ti(CPU, RAM)` interaction, p99 quantile regression | Our own local load test |
| **6. Incident Response** | A SOC staffing what-if tool cross-checked against queueing theory | Log-normal / Gamma GLM with Duan smearing; accelerated-failure-time survival model with censoring; Erlang C queueing check | Simulation calibrated to M-Trends and IBM figures; VCDB for validation |

---

## 10. Key references

✔ = confirmed in search results during this research, then re-checked against publisher or DOI pages on 10 December 2026. ⚠ = some details unverified; check before citing.

**Project 3 core**
- ✔ Harchol-Balter, M. (2013). *Performance Modeling and Design of Computer Systems: Queueing Theory in Action.* Cambridge University Press. ISBN 9781107027503.
- ✔ Mirkovic, J., Hussain, A., Fahmy, S., Reiher, P., Thomas, R. K. (2009). Accurately measuring denial of service in simulation and testbed experiments. *IEEE Transactions on Dependable and Secure Computing* 6(2):81–95. doi:10.1109/TDSC.2008.73
- ✔ Mirkovic, J. et al. (2006). Measuring denial of service. *ACM QoP Workshop*. https://www.cs.purdue.edu/homes/fahmy/papers/qop.pdf
- ✔ Sharafaldin, I., Lashkari, A. H., Hakak, S., Ghorbani, A. A. (2019). Developing realistic DDoS attack dataset and taxonomy. *IEEE ICCST*. doi:10.1109/CCST.2019.8888419. Data: https://www.unb.ca/cic/datasets/ddos-2019.html
- ✔ Ucar, I., Smeets, B., Azcorra, A. (2019). simmer: Discrete-event simulation for R. *JSS* 90(2). doi:10.18637/jss.v090.i02
- ✔ Dean, J., Barroso, L. A. (2013). The tail at scale. *CACM* 56(2):74–80.
- ✔ Denning, P. J., Buzen, J. P. (1978). The operational analysis of queueing network models. *ACM Computing Surveys* 10(3):225–261. doi:10.1145/356733.356735
- ⚠ NetSecBed: a container-native testbed for reproducible cybersecurity experimentation. arXiv:2604.04121 (authors unverified).
- ✔ Tene, G. wrk2 (constant-rate load generator). https://github.com/giltene/wrk2

**Methods**
- ✔ Box, G. E. P., Cox, D. R. (1964). An analysis of transformations. *Journal of the Royal Statistical Society, Series B* 26(2):211–252 (pages include the discussion). doi:10.1111/j.2517-6161.1964.tb00553.x
- ✔ Zeileis, A. (2004). Econometric computing with HC and HAC covariance matrix estimators. *JSS* 11(10).
- ✔ Friedman, J., Hastie, T., Tibshirani, R. (2010). Regularization paths for GLMs via coordinate descent. *JSS* 33(1).
- ✔ Wood, S. N. (2011). Fast stable restricted maximum likelihood and marginal likelihood estimation of semiparametric generalized linear models. *Journal of the Royal Statistical Society, Series B* 73(1):3–36. doi:10.1111/j.1467-9868.2010.00749.x. And Wood (2017), *Generalized Additive Models: An Introduction with R*, 2nd ed., Chapman & Hall/CRC.
- ✔ Koenker, R. (2005). *Quantile Regression.* Cambridge University Press.
- ✔ Grömping, U. (2006). Relative importance for linear regression in R: the package relaimpo. *JSS* 17(1).
- ✔ Lei, J., G'Sell, M., Rinaldo, A., Tibshirani, R., Wasserman, L. (2018). Distribution-free predictive inference for regression. *JASA* 113(523):1094–1111.
- ✔ Romano, Y., Patterson, E., Candès, E. (2019). Conformalized quantile regression. *NeurIPS* 32.
- ✔ Angelopoulos, A., Bates, S. A gentle introduction to conformal prediction. arXiv:2107.07511.
- ✔ tidymodels: Conformal inference for regression models. https://www.tidymodels.org/learn/models/conformal-regression/
- ✔ Morris, T. P., White, I. R., Crowther, M. J. (2019). Using simulation studies to evaluate statistical methods. *Statistics in Medicine* 38:2074–2102.
- ✔ Varma, S., Simon, R. (2006). Bias in error estimation when using cross-validation for model selection. *BMC Bioinformatics* 7:91.
- ✔ Lundberg, S., Lee, S.-I. (2017). A unified approach to interpreting model predictions. *NeurIPS* 30:4765–4774. And Aas, K., Jullum, M., Løland, A. (2021). Explaining individual predictions when features are dependent: more accurate approximations to Shapley values. *Artificial Intelligence* 298:103502.

**Other projects (selected)**
- ✔ Wheeler, D. L. (2016). zxcvbn: Low-budget password strength estimation. *USENIX Security*.
- ✔ Ur, B. et al. (2015). Measuring real-world accuracies and biases in modeling password guessability. *USENIX Security*.
- ✔ Weir, M., Aggarwal, S., Collins, M., Stern, H. (2010). Testing metrics for password creation policies by attacking large sets of revealed passwords. *Proceedings of ACM CCS 2010*, 162–175. doi:10.1145/1866307.1866327
- ✔ Ferrari, S., Cribari-Neto, F. (2004). Beta regression for modelling rates and proportions. *J. Applied Statistics* 31(7):799–815.
- ✔ Engelen, G., Rimmer, V., Joosen, W. (2021). Troubleshooting an intrusion detection dataset: the CICIDS2017 case study. *IEEE Security and Privacy Workshops (SPW)*, 7–12. doi:10.1109/SPW53761.2021.00009
- ✔ Liu, L., Engelen, G., Lynar, T., Essam, D., Joosen, W. (2022). Error prevalence in NIDS datasets: a case study on CIC-IDS-2017 and CSE-CIC-IDS-2018. *IEEE Conference on Communications and Network Security (CNS)*, 254–262. doi:10.1109/CNS56114.2022.9947235
- ✔ Duan, N. (1983). Smearing estimate: a nonparametric retransformation method. *JASA* 78(383):605–610.
- ✔ Jackson, C. (2016). flexsurv: a platform for parametric survival modeling in R. *JSS* 70(8).

---

## 11. What happened next
Project 3 was chosen and built as the DDoS Saturation Lab (see `README.md`). A second round of research on 10 December 2026
(explainable AI, a Claude-powered analyst, classical regression gaps, testing, deployment) is summarised in
`docs/RESEARCH_DIGEST.md`, with what was adopted. Still open from this brief: a local load test of the student's own machine
(Tier B) to compare with the simulator.
