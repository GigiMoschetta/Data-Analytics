#' ---
#' title: "Obesity Level Estimation — Data Analytics Project"
#' ---

### Import libraries and data

library(ggplot2)
library(GGally)
library(cowplot)
library(corrplot)
library(patchwork)
library(RColorBrewer)
library(lattice)
library(grid)
library(gridExtra)
library(cluster)

Obese <- read.csv(file.path("data", "obesity_dataset.csv"), stringsAsFactors = TRUE)
Obese <- Obese[, -1]


#>> The dataset contains no null values, but some synthetic data (77% of total)
#>  have decimal values where integers are expected. We round them accordingly.

Obese$Height <- round(Obese$Height, 2)
Obese$Age    <- round(Obese$Age, 0)
Obese$Weight <- round(Obese$Weight, 1)
Obese$FCVC   <- round(Obese$FCVC, 0)
Obese$NCP    <- round(Obese$NCP, 0)
Obese$CH2O   <- round(Obese$CH2O, 0)
Obese$FAF    <- round(Obese$FAF, 0)
Obese$TUE    <- round(Obese$TUE, 0)

# Convert integer-coded ordinal variables to factors
for (i in 5:17) {
  Obese[, i] <- factor(Obese[, i])
}

levels(Obese$FCVC) <- c("Never", "Sometimes", "Always")
levels(Obese$NCP)  <- c("1 time", "2 times", "3 times", "more than 3")
levels(Obese$CH2O) <- c("Less than a liter", "Between 1 and 2L", "More than 2L")
levels(Obese$FAF)  <- c("I do not have", "1-2 days", "2-4 days", "4-5 days")
levels(Obese$TUE)  <- c("0-2 hours", "3-5 hours", "More than 5 hours")


## INTRODUCTION
#
# Dataset: estimation of obesity levels in individuals from Mexico, Peru and Colombia
# based on eating habits and physical condition.
# 17 attributes, 2111 records. 77% synthetic (SMOTE), 23% survey-collected.
# Target: NObeyesdad — obesity level (7 ordered categories)


# Overview of structure and summary statistics
str(Obese)
summary(Obese)


### Add BMI variable

Obese$bmi <- Obese$Weight / (Obese$Height)^2


#-------------------------------------------------------------------------------------------
# CORRELATION ANALYSIS

calculate_correlations <- function(data) {
  num_cols <- ncol(data)
  corr_matrix <- matrix(NA, nrow = num_cols, ncol = num_cols)

  for (i in 1:num_cols) {
    for (j in 1:num_cols) {
      var1 <- data[, i]
      var2 <- data[, j]

      if (is.factor(var1) && is.factor(var2)) {
        chisq_result <- chisq.test(var1, var2)
        correlation  <- chisq_result$p.value
      } else if (is.factor(var1) && is.numeric(var2)) {
        anova_result <- summary(aov(var2 ~ var1, data = data))
        correlation  <- anova_result[[1]]$"Pr(>F)"[1]
      } else if (is.numeric(var1) && is.numeric(var2)) {
        correlation <- cor(var1, var2)
      } else {
        anova_result <- summary(aov(var1 ~ var2, data = data))
        correlation  <- anova_result[[1]]$"Pr(>F)"[1]
      }
      corr_matrix[i, j] <- correlation
      colnames(corr_matrix) <- colnames(data)
      rownames(corr_matrix) <- colnames(data)
    }
  }
  return(corr_matrix)
}

correlation_matrix <- calculate_correlations(Obese)
corrplot(correlation_matrix, method = "ellipse")


# GENETIC INFLUENCE ON WEIGHT — family_history_with_overweight is the most correlated variable with BMI

histogram(~Weight | family_history_with_overweight, data = Obese, type = "density",
          main = "Weight by Family History of Overweight",
          xlab = "Weight", ylab = "Frequency", layout = c(1, 2),
          panel = function(x, ...) {
            panel.histogram(x, ...)
            panel.densityplot(x, col = "red", lwd = 2, ...)
          })

ggplot(Obese, aes(x = Weight)) +
  geom_histogram(aes(y = ..density..), col = "black", bins = 30, alpha = .1) +
  geom_density(color = "red", fill = "lightblue", alpha = 0.5) +
  facet_wrap(~family_history_with_overweight, nrow = 2)

# Distribution of Weight, Age, Height and BMI
ggplot(Obese, aes(x = Weight)) +
  geom_histogram(aes(y = ..density..), col = "black", bins = 30, alpha = .1) +
  geom_density(color = "red", fill = "lightblue", alpha = 0.5)

ggplot(Obese, aes(x = Age)) +
  geom_histogram(aes(y = ..density..), col = "black", bins = 30, alpha = .1) +
  geom_density(color = "red", fill = "lightblue", alpha = 0.5)

ggplot(Obese, aes(x = Height)) +
  geom_histogram(aes(y = ..density..), col = "black", bins = 30, alpha = .1) +
  geom_density(color = "red", fill = "lightblue", alpha = 0.5)

ggplot(Obese, aes(x = bmi)) +
  geom_histogram(aes(y = ..density..), col = "black", bins = 30, alpha = .1) +
  geom_density(color = "red", fill = "lightblue", alpha = 0.5)


colors <- c("#FFC300", "#FF5733", "#C70039", "#900C3F", "#0074D9", "#3D9970", "#FF851B")

p <- ggplot(Obese, aes(x = NObeyesdad, fill = NObeyesdad)) +
  geom_bar() +
  scale_fill_manual(values = colors) +
  labs(x = "Categories", y = "Count", title = "Balanced Data") +
  theme(legend.position = "right", legend.box = "horizontal",
        legend.margin = margin(l = 1, unit = "cm"),
        plot.margin = margin(r = 2, unit = "cm"))

pnb <- ggplot(Obese[1:500, ], aes(x = NObeyesdad, fill = NObeyesdad)) +
  geom_bar() +
  scale_fill_manual(values = colors) +
  labs(x = "Categories", y = "Count", title = "Unbalanced Data (survey only)") +
  theme(legend.position = "none", plot.margin = margin(r = 2, unit = "cm"))

combined_plot <- p / pnb + plot_layout(guides = "collect")
combined_plot


# Bar/boxplots for all 17 variables
par(mfrow = c(3, 3))
for (i in 1:17) {
  if (i == 2) {
    boxplot(Obese[, i], main = names(Obese)[i],
            ylim = c(min(Obese[, i]) - 5, max(Obese[, i]) + 5))
  } else if (i == 3) {
    boxplot(Obese[, i], main = names(Obese)[i], ylim = c(1.4, 2.05))
  } else if (i == 4) {
    boxplot(Obese[, i], main = names(Obese)[i],
            ylim = c(min(Obese[, i]) - 15, max(Obese[, i]) + 15))
  } else {
    j <- length(levels(Obese[, i]))
    plot(Obese[, i], col = colors[1:j], main = names(Obese)[i])
  }
}
par(mfrow = c(1, 1))


ggplot(Obese, aes(x = Weight, y = Height)) +
  geom_hex(bins = 30, aes(fill = ..count..), alpha = 1) +
  scale_fill_gradient(low = "khaki", high = "darkgreen") +
  geom_density_2d(col = "black", lwd = 0.6, alpha = 0.2) +
  labs(x = "Weight", y = "Height", title = "Hexplot and Density of Heights vs. Weights") +
  theme_bw()


#--------------------------------------------------------------------------------------------------------
# BMI ANALYSIS

Obese$bmi <- round(Obese$Weight / (Obese$Height)^2, 3)
plot(Obese$bmi)

# Scatterplot of BMI conditioned on all categorical variables
categorical_variables <- c("Gender", "family_history_with_overweight", "FAVC", "FCVC", "NCP",
                            "CAEC", "SMOKE", "CH2O", "SCC", "FAF", "TUE", "CALC", "MTRANS", "NObeyesdad")

for (variable in categorical_variables) {
  p <- ggplot(data = Obese, aes(x = seq_along(bmi), y = bmi, color = .data[[variable]])) +
    geom_point() +
    labs(x = "Index", y = "BMI", title = paste("BMI scatterplot by", variable))
  print(p)
}

# Mean BMI per category
for (variable in categorical_variables) {
  categorie <- levels(Obese[, variable])
  for (categoria in categorie) {
    media <- round(mean(Obese$bmi[Obese[[variable]] == categoria]), 2)
    cat("Mean BMI for", categoria, "of", variable, ":", media, "\n")
  }
}

# Boxplot of BMI for all categorical variables
for (variable in categorical_variables) {
  boxplot(Obese$bmi ~ Obese[[variable]], data = Obese,
          main = paste("BMI by", variable), xlab = variable, ylab = "BMI")
}

# Descriptive statistics for BMI
library(DescTools)
curtosi   <- round(Kurt(Obese$bmi), 3)
skewness  <- round(Skew(Obese$bmi), 3)
quartile_bmi <- quantile(Obese$bmi, probs = c(0, 0.25, 0.5, 0.75, 1))
varianza  <- round(var(Obese$bmi), 3)
media     <- round(mean(Obese$bmi), 3)
bmi_df    <- data.frame(quartile_bmi[1], quartile_bmi[2], quartile_bmi[3],
                        quartile_bmi[4], quartile_bmi[5], varianza, media, curtosi, skewness)
colnames(bmi_df) <- c("min", "25%", "median", "75%", "max", "variance", "mean", "kurtosis", "skewness")
row.names(bmi_df) <- "bmi"

plot_table <- tableGrob(bmi_df, rows = NULL, cols = colnames(bmi_df))
title      <- textGrob("BMI Data", gp = gpar(fontsize = 16, fontface = "bold"))
grid.arrange(title, plot_table, ncol = 1, heights = c(0.1, 0.9))
boxplot(Obese$bmi, ylim = c(10, 60), main = "BMI Boxplot")


# ANOVA: BMI conditioned on all other variables
anova_pvalues <- numeric(length = ncol(Obese) - 1)

for (i in 1:(ncol(Obese) - 1)) {
  factor_variable  <- as.factor(Obese[, i])
  anova_result     <- aov(bmi ~ factor_variable, data = Obese)
  anova_pvalues[i] <- summary(anova_result)[[1]]$"Pr(>F)"[1]
}

k <- 12
anova_pvalues    <- sapply(anova_pvalues, function(p) sprintf("%.2e", signif(as.numeric(p), k)))
anova_pvalues_df <- data.frame(anova_pvalues)
names_var        <- names(Obese)[-18]
row.names(anova_pvalues_df) <- names_var
anova_pvalues_df <- t(anova_pvalues_df)

table1 <- anova_pvalues_df[, 1:8]
table2 <- anova_pvalues_df[, 9:17]

tab1_plot_table <- tableGrob(t(as.matrix(table1)), cols = names(table1), rows = NULL)
tab2_plot_table <- tableGrob(t(as.matrix(table2)), cols = names(table2), rows = NULL)
title <- textGrob("ANOVA test of BMI with all other variables",
                  gp = gpar(fontsize = 16, fontface = "bold"))
grid.arrange(title, tab1_plot_table, tab2_plot_table, ncol = 1, heights = c(0.5, 0.25, 0.25))


#--------------------------------------------------------------------------------------
# CLUSTERING

# Elbow method to find optimal k
k_values  <- 1:10
wss_values <- sapply(k_values, function(k) {
  clustering <- kmeans(Obese$bmi, centers = k)
  clustering$tot.withinss
})

ggplot(data = data.frame(k = k_values, wss = wss_values), aes(x = k, y = wss)) +
  geom_line() + geom_point() +
  labs(x = "Number of Clusters (k)", y = "Total WSS", title = "Elbow Method") +
  theme_minimal()

# PAM clustering with k = 4
pam.out <- pam(Obese$bmi, 4, metric = "euclidean", stand = TRUE)
plot(seq_along(Obese$bmi), Obese$bmi, col = pam.out$cluster + 1, pch = 19, cex = .7,
     xlab = "Data Points", ylab = "BMI", main = "PAM Clustering for BMI")
points(pam.out$id.med, pam.out$medoids, pch = 19, col = "black", cex = 1.5)
medoids_box <- paste("Medoids:\n", round(pam.out$medoids, 2))
legend("bottomright", legend = medoids_box, fill = 2:5, cex = 0.8)

# Cross-table: clusters vs obesity category
diss_matrix   <- dist(Obese$bmi)
pam_result    <- pam(diss_matrix, 4)
cluster_labels <- pam_result$clustering
counts        <- table(cluster_labels, Obese$NObeyesdad)

plot(1, type = "n", xlim = c(0.75, ncol(counts) + 0.25), ylim = c(0.75, nrow(counts) + 0.25),
     xlab = "", ylab = "", xaxt = "n", yaxt = "n")
for (i in 1:nrow(counts)) for (j in 1:ncol(counts)) text(j, i, counts[i, j], cex = 0.8)
axis(1, at = 1:ncol(counts), labels = colnames(counts), tick = FALSE)
axis(2, at = 1:nrow(counts), labels = rownames(counts), tick = FALSE, las = 1)
abline(v = c(1.5, 2.5, 3.5, 4.5, 5.5, 6.5))
abline(1.5, 0); abline(2.5, 0); abline(3.5, 0)

# Medoid neighbourhood profiles
first_clust_df  <- Obese[Obese$bmi > (pam.out$medoids[1] - .1) & Obese$bmi < (pam.out$medoids[1] + .1), ]
second_clust_df <- Obese[Obese$bmi > (pam.out$medoids[2] - .1) & Obese$bmi < (pam.out$medoids[2] + .1), ]
third_clust_df  <- Obese[Obese$bmi > (pam.out$medoids[3] - .3) & Obese$bmi < (pam.out$medoids[3] + .3), ]
fourth_clust_df <- Obese[Obese$bmi > (pam.out$medoids[4] - .3) & Obese$bmi < (pam.out$medoids[4] + .3), ]
summary(first_clust_df)
summary(second_clust_df)
summary(third_clust_df)
summary(fourth_clust_df)

# Hierarchical clustering
dendrogram    <- hclust(diss_matrix)
cluster_labels <- cutree(dendrogram, k = 4)
for (i in 1:4) {
  cluster_data <- Obese$bmi[cluster_labels == i]
  cat("Cluster", i, "— n:", length(cluster_data),
      " mean:", round(mean(cluster_data), 2),
      " sd:", round(sd(cluster_data), 2), "\n")
}


#------------------------------------------------------------------------
# LINEAR REGRESSION

# Univariate models: BMI ~ each predictor
nomi   <- paste0("fit", 1:16)
models <- list()
for (j in 1:16) {
  formula    <- paste("bmi ~", names(Obese)[j])
  models[[nomi[j]]] <- summary(lm(formula, data = Obese))
}

# AIC for each univariate model
aic <- sapply(1:16, function(j) AIC(lm(paste("bmi ~", names(Obese)[j]), data = Obese)))
for (j in 1:16) cat("AIC fit", j, ":", aic[j], "\n")

# Best single predictor (excluding Weight which is trivially correlated with BMI):
# family_history_with_overweight (fit5)
fit5 <- lm(bmi ~ family_history_with_overweight, data = Obese)
residuals <- resid(fit5)
qqnorm(residuals); qqline(residuals)
plot(fit5$fitted.values, fit5$residuals,
     xlab = "Fitted values", ylab = "Residuals", main = "Residual plot — fit5")

library(lmtest)
bptest(fit5)

ggplot(Obese, aes(factor(family_history_with_overweight), bmi)) +
  geom_point() + geom_smooth(method = "lm") +
  labs(x = "Family history with overweight", y = "BMI", title = "Linear Regression — fit5")

par(mfrow = c(2, 2)); plot(fit5); par(mfrow = c(1, 1))


# Multivariate models
ab_alimentari <- lm(bmi ~ FAVC + FCVC + NCP + CAEC + CH2O + CALC, data = Obese)
ab_fisiche    <- lm(bmi ~ SCC + FAF + TUE + MTRANS, data = Obese)
summary(ab_alimentari)
summary(ab_fisiche)

alim_funziona <- lm(bmi ~ (FAVC + FCVC + NCP + CAEC + CH2O) *
                      (Gender + Age + Height + family_history_with_overweight), data = Obese)
summary(alim_funziona)

fisiche_general_condizionato <- lm(bmi ~ (SCC + FAF + TUE + MTRANS) *
                                     (Gender + Age + Height + family_history_with_overweight), data = Obese)
summary(fisiche_general_condizionato)

general_condizionato <- lm(bmi ~ (SCC + FAF + TUE + FAVC + FCVC + NCP + CAEC + CH2O + CALC) *
                             (Gender + Age + Height + family_history_with_overweight), data = Obese[-27, ])
summary(general_condizionato)

# Transformed response variables
Obese$bmi_sq  <- Obese$bmi^2
Obese$bmi_log <- log(Obese$bmi)
Obese$bmi_frac <- 1 / Obese$bmi

squared_funziona <- lm(bmi_sq  ~ (FAVC + FCVC + NCP + CAEC + CH2O) *
                         (Gender + Age + Height + family_history_with_overweight), data = Obese)
log_funziona     <- lm(bmi_log ~ (FAVC + FCVC + NCP + CAEC + CH2O) *
                         (Gender + Age + Height + family_history_with_overweight), data = Obese)
frac_funziona    <- lm(bmi_frac ~ (FAVC + FCVC + NCP + CAEC + CH2O) *
                         (Gender + Age + Height + family_history_with_overweight), data = Obese)

AIC(squared_funziona, log_funziona, frac_funziona, alim_funziona)
BIC(squared_funziona, log_funziona, frac_funziona, alim_funziona)

# QQ plots for the best models
par(mfrow = c(1, 4))
qqnorm(resid(general_condizionato),  main = "QQ: bmi ~ general*desc");      qqline(resid(general_condizionato))
qqnorm(resid(alim_funziona),         main = "QQ: bmi ~ alim*desc");          qqline(resid(alim_funziona))
qqnorm(resid(log_funziona),          main = "QQ: log(bmi) ~ alim*desc");     qqline(resid(log_funziona))
qqnorm(resid(fisiche_general_condizionato), main = "QQ: bmi ~ fisiche*desc"); qqline(resid(fisiche_general_condizionato))
par(mfrow = c(1, 1))

# Breusch-Pagan heteroscedasticity test
bptest(alim_funziona)
bptest(log_funziona)
bptest(general_condizionato)
bptest(fisiche_general_condizionato)
