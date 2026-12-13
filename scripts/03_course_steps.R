runs <- read.csv("data/ddos_runs.csv")
dim(runs)

d <- runs[runs$Saturated == FALSE, ]
nrow(d)
summary(d[, c("Packet_Rate", "Bandwidth", "Active_Connections", "CPU_Usage", "Response_Time")])

plot(d$Packet_Rate, d$Response_Time,
     xlab = "Packet_Rate (packets per second)", ylab = "Response_Time (ms)",
     main = "Packet rate against response time (361 steady-state runs)", pch = 19, col = "#00000055")

simple <- lm(Response_Time ~ Packet_Rate, data = d)
summary(simple)
confint(simple)
abline(simple, col = "red", lwd = 2)

model1 <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage, data = d)
summary(model1)
confint(model1)

n  <- nrow(d); k <- 4
df <- n - k - 1
t_critical <- qt(1 - 0.05 / 2, df)
tvals <- summary(model1)$coefficients[, "t value"]
data.frame(term = names(tvals), t = round(tvals, 2), t_critical = round(t_critical, 3),
           decision = ifelse(abs(tvals) > t_critical, "|t| > t_critical: reject H0 (slope is significant)",
                                                       "|t| < t_critical: fail to reject H0"))
Fv <- summary(model1)$fstatistic[1]
F_critical <- qf(0.95, k, df)
c(F = unname(Fv), F_critical = F_critical)
if (Fv > F_critical) "F > F_critical: reject H0 (the model is significant overall)"

anova(model1)
SSE <- sum(residuals(model1)^2)
SST <- sum((d$Response_Time - mean(d$Response_Time))^2)
SSR <- SST - SSE
c(SSR = SSR, SSE = SSE, SST = SST, R2 = SSR / SST)

library(car)
vif(model1)
cor(d[, c("Packet_Rate", "Bandwidth", "Active_Connections", "CPU_Usage")])

model2 <- lm(Response_Time ~ Packet_Rate + Bandwidth + Active_Connections + CPU_Usage + I(CPU_Usage^2),
             data = d)
anova(model1, model2)

model3 <- lm(Response_Time ~ poly(I(CPU_Usage / 100), 4, raw = TRUE) +
               poly(I(Packet_Rate / 1e4), 4, raw = TRUE) + Bandwidth + Active_Connections, data = d)
anova(model1, model3)

rmse <- function(m) sqrt(mean(residuals(m)^2))
cmp <- function(m, name) {
  s <- summary(m)
  data.frame(model = name, R2 = s$r.squared, adj_R2 = s$adj.r.squared,
             S.E = s$sigma, RMSE = rmse(m), AIC = AIC(m), df_resid = df.residual(m))
}
comparison <- rbind(cmp(model1, "1: linear (4 inputs)"),
                    cmp(model2, "2: linear + CPU^2"),
                    cmp(model3, "3: polynomial, degree 4"))
print(comparison, digits = 4, row.names = FALSE)

par(mfrow = c(1, 2))
plot(fitted(model1), residuals(model1), main = "Model 1 residuals", xlab = "Fitted", ylab = "Residual", pch = 19)
abline(h = 0, lty = 2)
plot(fitted(model3), residuals(model3), main = "Model 3 residuals", xlab = "Fitted", ylab = "Residual", pch = 19)
abline(h = 0, lty = 2)
par(mfrow = c(1, 1))

new <- data.frame(Packet_Rate = 12000, Bandwidth = 60, Active_Connections = 15, CPU_Usage = 70)
predict(model1, new)
predict(model1, new, interval = "confidence")
predict(model1, new, interval = "prediction")

load_model <- lm(CPU_Usage ~ Packet_Rate + Bandwidth, data = d)
predict(load_model, new[, c("Packet_Rate", "Bandwidth")], interval = "prediction")

library(ggplot2)
grid <- data.frame(Packet_Rate = seq(min(d$Packet_Rate), max(d$Packet_Rate), length.out = 100),
                   Bandwidth = mean(d$Bandwidth), Active_Connections = mean(d$Active_Connections),
                   CPU_Usage = mean(d$CPU_Usage))
grid$linear <- predict(model1, grid)
ggplot(d, aes(Packet_Rate, Response_Time, colour = Attack_Type)) +
  geom_point(alpha = 0.6) +
  geom_line(aes(y = linear), data = grid, colour = "black", linewidth = 1) +
  labs(x = "Packet_Rate (packets per second)", y = "Response_Time (ms)",
       title = "Packet rate against response time",
       subtitle = "Black line: model 1, the other three inputs held at their means") +
  theme_minimal()

clean <- d[, c("Run_ID", "Attack_Type", "Packet_Rate", "Bandwidth", "Active_Connections",
               "CPU_Usage", "Response_Time")]
write.csv(clean, "data/ddos_course_dataset.csv", row.names = FALSE)
