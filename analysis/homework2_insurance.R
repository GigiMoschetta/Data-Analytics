#' ---
#' title: "Homework 2 — Insurance Charges Linear Regression"
#' ---

options(warn = -1)

insurance <- read.csv(file.path("data", "insurance.csv"), header = TRUE, sep = ",")
insurance <- insurance[-1]

library(ggplot2)
library(GGally)
library(corrplot)

# Pairwise correlation between `charges` and all other variables
numvariables <- insurance[, sapply(insurance, is.numeric)]
cormatrix    <- cor(numvariables)
corrplot(cormatrix, method = "number")
ggpairs(insurance, aes(alpha = 0.5))

# `age` has slightly higher correlation with `charges` than `bmi`
abs(cor(insurance$age, insurance$charges)) > abs(cor(insurance$bmi, insurance$charges))


### b. Simple linear regression: charges ~ age

par(mfrow = c(2, 2))
fit <- lm(charges ~ age, data = insurance)
summary(fit)
plot(fit)
par(mfrow = c(1, 1))

res <- resid(fit)
plot(fitted(fit), res)
abline(0, 0, col = "red")
plot(density(res))

library(gvlma)
gvlma(x = fit)

# Log transformation on charges improves the fit
par(mfrow = c(2, 2))
log_fit <- lm(log(charges) ~ age, data = insurance)
summary(log_fit)
plot(log_fit)
par(mfrow = c(1, 1))

log_res <- resid(log_fit)
plot(density(log_res))


### c. Scatterplot with regression line and 1-year increment band

plot(log(charges) ~ age, data = insurance)
abline(log_fit, col = "red")

pred2 <- predict(log_fit, newdata = data.frame(age = 40))
pred3 <- predict(log_fit, newdata = data.frame(age = 41))

segments(16.25, pred2, 16.25, pred3, col = "blue", lwd = 3)
segments(40, 6.875, 41, 6.875, col = "blue", lwd = 3)
segments(40, 6.7, x1 = 40, pred2, col = "blue", lwd = 1, lty = 2)
segments(41, 6.7, x1 = 41, pred3, col = "blue", lwd = 1, lty = 2)
segments(5.2, pred2, x1 = 40, pred2, col = "blue", lwd = 1, lty = 2)
segments(5.2, pred3, x1 = 41, pred3, col = "blue", lwd = 1, lty = 2)

# Expected increment in charges for a 1-year increase in age:
exp(pred3) - exp(pred2)


### d. Add `smoker` variable and interaction term; compare via AIC

fit2 <- lm(log(charges) ~ age + smoker, data = insurance)
summary(fit2)
par(mfrow = c(2, 2)); plot(fit2); par(mfrow = c(1, 1))

fit3 <- lm(log(charges) ~ age * smoker, data = insurance)
summary(fit3)
par(mfrow = c(2, 2)); plot(fit3); par(mfrow = c(1, 1))

ggplot() +
  geom_point(data = subset(insurance, select = c("charges", "age", "smoker")),
             aes(x = log(charges), y = age, color = smoker), size = 0.5) +
  coord_flip()

aic_values <- c(AIC(fit), AIC(fit2), AIC(fit3))
cat("AIC values:", aic_values, "\nBest model:", which.min(aic_values), "\n")

anova(fit,  fit2)
anova(fit2, fit3)
anova(fit,  fit3)


### e. Evaluate best model (fit3: log(charges) ~ age * smoker)

fit3 <- lm(log(charges) ~ age * smoker, data = insurance)
par(mfrow = c(2, 2)); plot(fit3); par(mfrow = c(1, 1))

fit3res <- resid(fit3)
plot(density(fit3res))

b0 <- coef(fit3)[1]; b1 <- coef(fit3)[2]
b2 <- coef(fit3)[3]; b3 <- coef(fit3)[4]

y1_fit3 <- b0 + b1 * 40
y2_fit3 <- b0 + b1 * 41
y3_fit3 <- b0 + b1 * 40 + b2 + b3 * 40
y4_fit3 <- b0 + b1 * 41 + b2 + b3 * 41

ggplot(aes(x = age, y = log(charges), col = smoker), data = insurance) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  geom_segment(aes(x = 40, y = 6.9, xend = 40, yend = y3_fit3, color = "darkorange")) +
  geom_segment(aes(x = 41, y = 6.9, xend = 41, yend = y4_fit3, color = "darkorange")) +
  geom_segment(aes(x = 15, y = y1_fit3, xend = 40, yend = y1_fit3, color = "darkorange")) +
  geom_segment(aes(x = 15, y = y2_fit3, xend = 41, yend = y2_fit3, color = "darkorange")) +
  geom_segment(aes(x = 15, y = y3_fit3, xend = 40, yend = y3_fit3, color = "darkorange")) +
  geom_segment(aes(x = 15, y = y4_fit3, xend = 41, yend = y4_fit3, color = "darkorange")) +
  theme(legend.position = "none")


### f. Predicted medical expenses for a 40-year-old smoker vs. non-smoker

prediction      <- data.frame(age = 40, smoker = c("yes", "no"))
charges_smoker  <- exp(predict(fit3, newdata = prediction))
charges_smoker
