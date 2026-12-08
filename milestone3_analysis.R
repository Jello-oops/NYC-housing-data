library(readxl)
library(dplyr)

df <- read_excel(file.choose(), sheet = 1)

alpha <- 0.05

# 1. Unit Count 
x_uc <- na.omit(as.numeric(df$`Unit Count`))
n_uc <- length(x_uc)
mean_uc <- mean(x_uc)
sd_uc <- sd(x_uc)
se_uc <- sd_uc / sqrt(n_uc)
t_uc <- qt(1 - alpha / 2, df = n_uc - 1)
ci_low_uc <- mean_uc - t_uc * se_uc
ci_high_uc <- mean_uc + t_uc * se_uc

# 2. Unit Distribution - 1 Bedroom
x_1br <- na.omit(as.numeric(df$`Unit Distribution - 1 Bedroom`))
n_1br <- length(x_1br)
mean_1br <- mean(x_1br)
sd_1br <- sd(x_1br)
se_1br <- sd_1br / sqrt(n_1br)
t_1br <- qt(1 - alpha / 2, df = n_1br - 1)
ci_low_1br <- mean_1br - t_1br * se_1br
ci_high_1br <- mean_1br + t_1br * se_1br

# 3. Applied Income AMI Category - Low Income
x_li <- na.omit(as.numeric(df$`Applied Income AMI Category - Low Income `))
n_li <- length(x_li)
mean_li <- mean(x_li)
sd_li <- sd(x_li)
se_li <- sd_li / sqrt(n_li)
t_li <- qt(1 - alpha / 2, df = n_li - 1)
ci_low_li <- mean_li - t_li * se_li
ci_high_li <- mean_li + t_li * se_li

# Combine summary table
ci_summary <- data.frame(
  Variable = c(
    "Unit Count",
    "Unit Distribution - 1 Bedroom",
    "Applied Income AMI Category - Low Income"
  ),
  n = c(n_uc, n_1br, n_li),
  mean = round(c(mean_uc, mean_1br, mean_li), 4),
  sd = round(c(sd_uc, sd_1br, sd_li), 4),
  ci_lower = round(c(ci_low_uc, ci_low_1br, ci_low_li), 4),
  ci_upper = round(c(ci_high_uc, ci_high_1br, ci_high_li), 4),
  ci_width = round(c(ci_high_uc - ci_low_uc, ci_high_1br - ci_low_1br, ci_high_li - ci_low_li), 4)
)
print(ci_summary, row.names = FALSE)

# Hypothesis Test 1: One-Sample t-test (Unit Count vs. 25)
test1 <- t.test(x_uc, mu = 25, alternative = "two.sided", conf.level = 1 - alpha)
print(test1)

#  Hypothesis Test 2: Welch Two-Sample t-test (BK vs. BX Unit Count) 
bk_units <- df %>% filter(Borough == "BK") %>% pull(`Unit Count`) %>% as.numeric() %>% na.omit()
bx_units <- df %>% filter(Borough == "BX") %>% pull(`Unit Count`) %>% as.numeric() %>% na.omit()

test2 <- t.test(bk_units, bx_units, alternative = "two.sided", var.equal = FALSE, conf.level = 1 - alpha)
print(test2)
