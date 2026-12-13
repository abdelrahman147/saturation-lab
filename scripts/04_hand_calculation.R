runs <- read.csv("data/ddos_runs.csv")

ids <- c(9, 34, 37, 94, 305)
five <- runs[match(ids, runs$Run_ID), ]
stopifnot(!any(five$Saturated))
dat <- data.frame(Run_ID = five$Run_ID,
                  CPU = round(five$CPU_Usage),
                  Conn = round(five$Active_Connections),
                  RT = round(five$Response_Time))
cat("\n--- The 5 runs (rounded) ---\n"); print(dat, row.names = FALSE)

n <- nrow(dat)
k <- 2
Y <- matrix(dat$RT, ncol = 1)
X <- cbind(1, dat$CPU, dat$Conn)
colnames(X) <- c("1", "X1(CPU)", "X2(Conn)")

cat("\n--- Step 1: X and Y ---\n"); print(X); print(t(Y))

XtX <- t(X) %*% X
XtY <- t(X) %*% Y
cat("\n--- Step 2: X'X and X'Y ---\n"); print(XtX); print(XtY)

detXtX <- det(XtX)
inv <- solve(XtX)
cat("\n--- Step 3: det(X'X) and (X'X)^-1 ---\n")
cat("det(X'X) =", detXtX, "\n")
print(round(inv, 6))
cat("(X'X)^-1 * det =\n"); print(round(inv * detXtX, 3))

b <- inv %*% XtY
cat("\n--- Step 4: b = (X'X)^-1 X'Y ---\n"); print(round(b, 5))

fit <- drop(X %*% b)
res <- dat$RT - fit
cat("\n--- Step 5: fitted values, residuals, squared residuals ---\n")
print(data.frame(Y = dat$RT, fitted = round(fit, 4), residual = round(res, 4),
                 residual_sq = round(res^2, 4)), row.names = FALSE)
cat("sum of residuals =", round(sum(res), 8), "(must be 0)\n")

SSE <- sum(res^2)
dfe <- n - k - 1
MSE <- SSE / dfe
SE  <- sqrt(MSE)
cat("\n--- Step 6: SSE, df, MSE (sigma^2), S.E ---\n")
cat("SSE =", SSE, "\ndf = n - k - 1 =", dfe, "\nsigma^2 = MSE = SSE/df =", MSE, "\nS.E = sqrt(MSE) =", SE, "\n")

seb <- sqrt(MSE * diag(inv))
tval <- drop(b) / seb
tcrit <- qt(0.975, dfe)
cat("\n--- Step 7: S.E(b_j) = sqrt(sigma^2 * [(X'X)^-1]_jj), t = b_j / S.E(b_j) ---\n")
print(data.frame(term = c("b0", "b1 (CPU)", "b2 (Conn)"), b = round(drop(b), 4),
                 inv_jj = round(diag(inv), 5), SE = round(seb, 4), t = round(tval, 3),
                 abs_t_gt_tcrit = abs(tval) > tcrit), row.names = FALSE)
cat("t_critical (alpha = 0.05, two-sided, df =", dfe, ") =", tcrit, "\n")

lo <- drop(b) - tcrit * seb
hi <- drop(b) + tcrit * seb
cat("\n--- Step 8: 95% confidence intervals b_j +/- t_crit * S.E(b_j) ---\n")
print(data.frame(term = c("b0", "b1 (CPU)", "b2 (Conn)"), lower = round(lo, 3), upper = round(hi, 3)), row.names = FALSE)

ybar <- mean(dat$RT)
SST <- sum((dat$RT - ybar)^2)
SSR <- sum((fit - ybar)^2)
cat("\n--- Step 9: sums of squares ---\n")
cat("ybar =", ybar, "\nSST = sum(y - ybar)^2 =", SST, "\nSSR = sum(yhat - ybar)^2 =", SSR,
    "\nSSE =", SSE, "\nSSR + SSE =", SSR + SSE, "(equals SST)\n")

R2 <- SSR / SST
adjR2 <- 1 - (SSE / dfe) / (SST / (n - 1))
MSR <- SSR / k
Fval <- MSR / MSE
Fcrit <- qf(0.95, k, dfe)
cat("\n--- Step 10: R^2 and the overall F-test ---\n")
cat("R^2 = SSR/SST =", R2, "\nadjusted R^2 =", adjR2, "\nMSR = SSR/k =", MSR, "\nMSE =", MSE,
    "\nF = MSR/MSE =", Fval, "\nF_critical (0.05;", k, ",", dfe, ") =", Fcrit,
    "\np-value =", pf(Fval, k, dfe, lower.tail = FALSE), "\n")
cat("Decision:", if (Fval > Fcrit) "F > F_critical, reject H0" else "F < F_critical, fail to reject H0", "\n")

cat("\n--- ANOVA table ---\n")
print(data.frame(Source = c("Regression", "Error", "Total"), SS = round(c(SSR, SSE, SST), 4),
                 df = c(k, dfe, n - 1), MS = round(c(MSR, MSE, NA), 4)), row.names = FALSE)

m <- lm(RT ~ CPU + Conn, data = dat)
sm <- summary(m)
cat("\n--- Check against lm() ---\n"); print(sm)
cat("anova(m):\n"); print(anova(m))
stopifnot(isTRUE(all.equal(unname(coef(m)), unname(drop(b)))),
          isTRUE(all.equal(unname(sm$coefficients[, 2]), unname(seb))),
          isTRUE(all.equal(sm$sigma, SE)),
          isTRUE(all.equal(sm$r.squared, R2)),
          isTRUE(all.equal(unname(sm$fstatistic[1]), Fval)))
cat("\nAll hand-calculated numbers match lm().\n")

cat("\n=== Warm-up: simple regression RT on CPU alone (same 5 runs) ===\n")
x <- dat$CPU; y <- dat$RT
xbar <- mean(x); ybar <- mean(y)
tab <- data.frame(x, y, dx = x - xbar, dy = y - ybar, dxdy = (x - xbar) * (y - ybar), dx2 = (x - xbar)^2)
print(tab, row.names = FALSE)
Sxy <- sum(tab$dxdy); Sxx <- sum(tab$dx2)
b1 <- Sxy / Sxx; b0 <- ybar - b1 * xbar
yh <- b0 + b1 * x
SSE1 <- sum((y - yh)^2); SSR1 <- sum((yh - ybar)^2); SST1 <- sum((y - ybar)^2)
SE1 <- sqrt(SSE1 / (n - 2))
cat("xbar =", xbar, " ybar =", ybar, " Sxy =", Sxy, " Sxx =", Sxx, "\n")
cat("b1 = Sxy/Sxx =", b1, "\nb0 = ybar - b1*xbar =", b0, "\n")
cat("SSR =", SSR1, " SSE =", SSE1, " SST =", SST1, " R^2 =", SSR1 / SST1, "\n")
cat("S.E = sqrt(SSE/(n-2)) =", SE1, "\nS.E(b1) = S.E/sqrt(Sxx) =", SE1 / sqrt(Sxx),
    "\nS.E(b0) =", SE1 * sqrt(1 / n + xbar^2 / Sxx), "\nt(b1) =", b1 / (SE1 / sqrt(Sxx)),
    " t_critical (df 3) =", qt(0.975, 3), "\n")
