# Hand calculation sheet: 5 real runs, done the way Sections 4, 5 and 6 do it

Every number below was computed by `Rscript scripts/04_hand_calculation.R`, which also checks each one against `lm()` and stops with an error if any differ. If Dr. Hamed asks "can you do this by hand?", copy this page.

**Data.** Five steady-state runs from `data/ddos_runs.csv` (Run_ID 9, 34, 37, 94, 305). CPU, connections and response time are rounded to whole numbers so the arithmetic fits on a page. Five runs only demonstrate the method; the real fit uses 361 runs (app tab **Regression basics**).

| Run | X1 = CPU_Usage (%) | X2 = Active_Connections | Y = Response_Time (ms) |
|---|---|---|---|
| 9 | 64 | 4 | 17 |
| 34 | 44 | 5 | 13 |
| 37 | 51 | 3 | 11 |
| 94 | 74 | 8 | 37 |
| 305 | 71 | 9 | 44 |

Model: Y = b0 + b1 X1 + b2 X2 + e. n = 5, k = 2 inputs, p = k + 1 = 3 parameters, df = n − k − 1 = 2.

## 1. Matrices (Section 4 and 5)

X (a column of ones, then X1, then X2) and Y:

```
    | 1 64 4 |        | 17 |
    | 1 44 5 |        | 13 |
X = | 1 51 3 |    Y = | 11 |
    | 1 74 8 |        | 37 |
    | 1 71 9 |        | 44 |
```

```
        |   5   304   29 |          |  122 |
X'X =   | 304 19150 1860 |   X'Y =  | 8083 |
        |  29  1860  195 |          |  858 |
```

(X'X) entries: n = 5; ΣX1 = 304; ΣX2 = 29; ΣX1² = 19150; ΣX1X2 = 1860; ΣX2² = 195. X'Y entries: ΣY = 122; ΣX1Y = 8083; ΣX2Y = 858.

## 2. Inverse of X'X

Each cofactor is a 2×2 determinant. For example, the first is 19150·195 − 1860² = 3 734 250 − 3 459 600 = 274 650. Expanding along the first row: det(X'X) = 5(274 650) + 304(−5 340) + 29(10 090) = 1 373 250 − 1 623 360 + 292 610 = **42 500**.

Cofactor matrix (adjugate, symmetric here):

```
                 | 274650  −5340  10090 |
adj(X'X)  =      |  −5340    134   −484 |        (X'X)^-1 = adj(X'X) / 42 500
                 |  10090   −484   3334 |
```

Diagonal of (X'X)^-1: **6.46235**, **0.003153**, **0.078447**.

## 3. Coefficients: b = (X'X)^-1 X'Y

- b0 = (274650·122 − 5340·8083 + 10090·858) / 42500 = −998 700 / 42 500 = **−23.4988**
- b1 = (−5340·122 + 134·8083 − 484·858) / 42500 = 16 370 / 42 500 = **0.38518**
- b2 = (10090·122 − 484·8083 + 3334·858) / 42500 = 179 380 / 42 500 = **4.22071**

Fitted model: **ŷ = −23.50 + 0.385 (CPU_Usage) + 4.221 (Active_Connections)**.
Meaning: holding CPU fixed, every extra open connection raises the predicted response time by 4.22 ms; holding connections fixed, every extra CPU point raises it by 0.385 ms. The intercept is not meaningful (no run has 0% CPU).

## 4. Fitted values, residuals, SSE, S.E (Section 5)

| Run | y | ŷ | e = y − ŷ | e² |
|---|---|---|---|---|
| 9 | 17 | 18.0353 | −1.0353 | 1.0718 |
| 34 | 13 | 14.5525 | −1.5525 | 2.4102 |
| 37 | 11 | 8.8073 | 2.1927 | 4.8080 |
| 94 | 37 | 38.7699 | −1.7699 | 3.1325 |
| 305 | 44 | 41.8351 | 2.1649 | 4.6870 |
| | | | Σe = 0 (check) | **SSE = 16.1094** |

- σ̂² = MSE = SSE / (n − k − 1) = 16.1094 / 2 = **8.0547**
- **S.E = √8.0547 = 2.838** ms (predictions are off by about 2.8 ms on average; lower is better).

## 5. S.E of each coefficient and the t-tests (Section 5)

S.E(bj) = √( σ̂² · [(X'X)^-1]jj ), t = bj / S.E(bj). t_critical = t(0.975, df = 2) = **4.303**.

| Coefficient | bj | [(X'X)^-1]jj | S.E(bj) | t | \|t\| > 4.303? | Decision |
|---|---|---|---|---|---|---|
| b0 | −23.4988 | 6.46235 | √(8.0547·6.46235) = 7.2147 | −3.257 | No | Fail to reject H0 |
| b1 (CPU) | 0.38518 | 0.003153 | √(8.0547·0.003153) = 0.1594 | 2.417 | No | Fail to reject H0 (not significant) |
| b2 (Conn) | 4.22071 | 0.078447 | √(8.0547·0.078447) = 0.7949 | 5.310 | **Yes** | **Reject H0**: slope is significant |

H0: βj = 0 against H1: βj ≠ 0. With only 2 degrees of freedom t_critical is large (Section 6: a bigger n gives a smaller t_critical and smaller S.E, so significance is easier to reach).

95% confidence intervals, bj ± 4.303 · S.E(bj): b0 (−54.54, 7.54); b1 (−0.300, 1.071); b2 (0.801, 7.641). Only b2's interval excludes 0, which agrees with its test.

## 6. Sums of squares, R², and the F-test (Section 6)

ȳ = 122 / 5 = 24.4.

| y | y − ȳ | (y − ȳ)² | | ŷ | ŷ − ȳ | (ŷ − ȳ)² |
|---|---|---|---|---|---|---|
| 17 | −7.4 | 54.76 | | 18.0353 | −6.3647 | 40.5088 |
| 13 | −11.4 | 129.96 | | 14.5525 | −9.8475 | 96.9719 |
| 11 | −13.4 | 179.56 | | 8.8073 | −15.5927 | 243.1232 |
| 37 | 12.6 | 158.76 | | 38.7699 | 14.3699 | 206.4980 |
| 44 | 19.6 | 384.16 | | 41.8351 | 17.4351 | 303.9887 |
| | SST = | **907.20** | | | SSR = | **891.0906** |

Check: SSR + SSE = 891.0906 + 16.1094 = 907.2000 = SST.

- **R² = SSR / SST = 891.0906 / 907.2 = 0.9822** (98.2%, near-perfect fit). Adjusted R² = 1 − (16.1094/2) / (907.2/4) = **0.9645**.
- MSR = SSR / k = 891.0906 / 2 = 445.5453; MSE = 8.0547.
- **F = MSR / MSE = 445.5453 / 8.0547 = 55.31** on (2, 2) df.
- F_critical (α = 0.05; 2, 2) = **19.00**. H0: β1 = β2 = 0 against H1: at least one βj ≠ 0.
- **F = 55.31 > 19.00, so reject H0: the model is significant overall** (p = 0.0178).

ANOVA table:

| Source | SS | df | MS | F |
|---|---|---|---|---|
| Regression (SSR) | 891.0906 | 2 | 445.5453 | 55.31 |
| Error (SSE, "RSS") | 16.1094 | 2 | 8.0547 | |
| Total (SST) | 907.2000 | 4 | | |

**The classic talking point:** the overall F rejects H0 and R² is 98%, yet the CPU slope alone is not significant (|t| = 2.42 < 4.30). The F-test says at least one slope matters; the t-tests say which. Here the connections slope carries it, and CPU and connections are correlated, which inflates S.E(b1).

## 7. Warm-up: simple regression on the same runs (Sections 1 to 3)

Y on X = CPU_Usage alone. x̄ = 304/5 = 60.8, ȳ = 24.4.

| x | y | x − x̄ | y − ȳ | (x − x̄)(y − ȳ) | (x − x̄)² |
|---|---|---|---|---|---|
| 64 | 17 | 3.2 | −7.4 | −23.68 | 10.24 |
| 44 | 13 | −16.8 | −11.4 | 191.52 | 282.24 |
| 51 | 11 | −9.8 | −13.4 | 131.32 | 96.04 |
| 74 | 37 | 13.2 | 12.6 | 166.32 | 174.24 |
| 71 | 44 | 10.2 | 19.6 | 199.92 | 104.04 |
| | | | | **665.40** | **666.80** |

- β̂1 = 665.4 / 666.8 = **0.9979**; β̂0 = 24.4 − 0.9979·60.8 = **−36.272**; ŷ = −36.27 + 0.998x.
- SSR = 664.0029, SSE = 243.1971, SST = 907.2; R² = 664.0029 / 907.2 = **0.7319**.
- S.E = √(243.1971 / (n − 2)) = √81.0657 = **9.004** (df = 3).
- S.E(β̂1) = 9.004 / √666.8 = **0.3487**; S.E(β̂0) = 9.004·√(1/5 + 60.8²/666.8) = **21.578**.
- t = 0.9979 / 0.3487 = **2.862**; t_critical (df = 3) = **3.182**. |t| < t_critical, so fail to reject H0: with five runs the CPU slope alone is not significant.
- Compare with the two-input model: adding connections cuts S.E from 9.00 to 2.84 and raises R² from 0.732 to 0.982. By her rule (R² up, S.E down) the two-input model is better.

## 8. Check in R (the same numbers)

```r
dat <- data.frame(CPU = c(64, 44, 51, 74, 71), Conn = c(4, 5, 3, 8, 9), RT = c(17, 13, 11, 37, 44))
model <- lm(RT ~ CPU + Conn, data = dat)
summary(model)     # b, S.E(b), t, p, S.E (Residual standard error 2.838), R-squared 0.9822, F 55.31
anova(model)
confint(model)
qt(0.975, 2)       # t_critical 4.303
qf(0.95, 2, 2)     # F_critical 19.00
```
