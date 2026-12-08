
library(readxl)
library(dplyr)

df <- read_excel(file.choose(), sheet = 1)

 # Simple linear regression (1-Bedroom Units ~ Unit Count)

reg_df <- df %>%
  select(`Unit Count`, `Unit Distribution - 1 Bedroom`) %>%
  mutate(
    unit_count = as.numeric(`Unit Count`),
    one_br = as.numeric(`Unit Distribution - 1 Bedroom`)
  ) %>%
  filter(!is.na(unit_count), !is.na(one_br))

model_1br <- lm(one_br ~ unit_count, data = reg_df)
summary_model <- summary(model_1br)

print(summary_model)
cat("R-squared:", round(summary_model$r.squared, 4), "\n")
cat("Residual Standard Error:", round(summary_model$sigma, 4), "\n")

# Scatterplot w/ fitted regression line
plot(
  reg_df$unit_count, reg_df$one_br,
  main = "1-Bedroom Units vs. Total Lottery Unit Count",
  xlab = "Total Unit Count per Building",
  ylab = "1-Bedroom Units per Building",
  pch = 16, col = rgb(0.17, 0.42, 0.69, 0.4)
)
abline(model_1br, col = "red", lwd = 2)

# Residuals vs. Fitted plot
plot(
  fitted(model_1br), resid(model_1br),
  main = "Residuals vs. Fitted Values",
  xlab = "Fitted 1-Bedroom Units",
  ylab = "Residuals (Observed - Fitted)",
  pch = 16, col = rgb(0.30, 0.32, 0.75, 0.4)
)
abline(h = 0, col = "red", lty = 2, lwd = 2)


# BONUS ANALYSIS: Boxplot by Borough & Bronx (BX) Subset Summary
borough_df <- df %>%
  mutate(unit_count = as.numeric(`Unit Count`)) %>%
  filter(!is.na(Borough), !is.na(unit_count))

boxplot(
  unit_count ~ Borough,
  data = borough_df,
  main = "Lottery Unit Count by Borough",
  xlab = "Borough",
  ylab = "Total Lottery Unit Count per Building",
  col = "lightblue"
)

bx_units <- borough_df %>% filter(Borough == "BX") %>% pull(unit_count)
bx_n <- length(bx_units)
bx_mean <- mean(bx_units)
bx_sd <- sd(bx_units)
bx_t_crit <- qt(0.975, df = bx_n - 1)
bx_ci_low <- bx_mean - bx_t_crit * (bx_sd / sqrt(bx_n))
bx_ci_high <- bx_mean + bx_t_crit * (bx_sd / sqrt(bx_n))

cat("\nBronx (BX) Unit Count Summary:\n")
cat("n:", bx_n, "| Mean:", round(bx_mean, 4), "| Median:", round(median(bx_units), 2), "\n")
cat("95% CI: (", round(bx_ci_low, 4), ",", round(bx_ci_high, 4), ")\n") 


# BONUS ANALYSIS 2: Filter to Bronx (BX) buildings and extract numeric Unit Count
bx_units <- df %>%
  filter(Borough == "BX") %>%
  pull(`Unit Count`) %>%
  as.numeric() %>%
  na.omit()

# Summary statistics for Bronx (BX) subset
bx_n <- length(bx_units)
bx_mean <- mean(bx_units)
bx_median <- median(bx_units)
bx_sd <- sd(bx_units)
bx_se <- bx_sd / sqrt(bx_n)
bx_q25 <- quantile(bx_units, 0.25)
bx_q75 <- quantile(bx_units, 0.75)
bx_iqr <- IQR(bx_units)
bx_min <- min(bx_units)
bx_max <- max(bx_units)

# 95% confidence interval for the Bronx mean
bx_t_crit <- qt(0.975, df = bx_n - 1)
bx_ci_low <- bx_mean - bx_t_crit * bx_se
bx_ci_high <- bx_mean + bx_t_crit * bx_se

cat("Bronx (BX) Unit Count Summary:\n")
cat("n:", bx_n, "| Mean:", round(bx_mean, 4), "| Median:", round(bx_median, 2), "\n")
cat("SD:", round(bx_sd, 4), "| SE:", round(bx_se, 4), "\n")
cat("Q1:", round(bx_q25, 2), "| Q3:", round(bx_q75, 2), "| IQR:", round(bx_iqr, 2), "\n")
cat("Min:", bx_min, "| Max:", bx_max, "\n")
cat("95% CI: (", round(bx_ci_low, 4), ",", round(bx_ci_high, 4), ")\n")

# Side-by-side histogram and boxplot for Bronx (BX) Unit Count
par(mfrow = c(1, 2))

hist(
  bx_units,
  breaks = 25,
  main = "Bronx Unit Count Distribution",
  xlab = "Total Lottery Unit Count per Building",
  ylab = "Number of Bronx Buildings",
  col = "steelblue",
  border = "white"
)
abline(v = bx_mean, col = "red", lty = 2, lwd = 2)
abline(v = bx_median, col = "darkgreen", lty = 1, lwd = 2)

boxplot(
  bx_units,
  main = "Bronx Unit Count Spread & Outliers",
  ylab = "Total Lottery Unit Count per Building",
  names = "Bronx (BX)",
  col = "lightblue"
)

par(mfrow = c(1, 1))