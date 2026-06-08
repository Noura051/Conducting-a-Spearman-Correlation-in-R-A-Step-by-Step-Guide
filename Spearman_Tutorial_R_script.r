###############################################################
## STEP 0 — GENERATE A DATASET FOR THE TUTORIAL
###############################################################

set.seed(123)   # Ensures reproducible results

n <- 80         # Sample size

# Participant ID (preserves pairing of observations)
id <- 1:n

# Ordinal variable (Likert scale 1–5)
stress <- sample(1:5, size = n, replace = TRUE,
                 prob = c(0.10, 0.20, 0.30, 0.25, 0.15))

# Continuous variable with monotonic negative relationship to stress
sleep <- 8.5 - 0.7 * stress + rnorm(n, mean = 0, sd = 0.8)

# Cap extreme values to keep results realistic
sleep[sleep < 3]  <- 3
sleep[sleep > 10] <- 10

# Combine into a data frame
df <- data.frame(id = id,
                 stress = stress,
                 sleep = sleep)

# Assign variables for easier analysis
x <- df$stress
y <- df$sleep

###############################################################
## STEP 2A — VISUAL INSPECTION OF NORMALITY
###############################################################

# Histograms
hist(x,
     main = "Histogram of Stress",
     xlab = "Stress (1–5)")

hist(y,
     main = "Histogram of Sleep",
     xlab = "Sleep (Hours)")

# Q-Q Plots
qqnorm(x, main = "Q-Q Plot of Stress")
qqline(x)

qqnorm(y, main = "Q-Q Plot of Sleep")
qqline(y)

###############################################################
## STEP 2B — SKEWNESS, KURTOSIS, AND 95% CIs
###############################################################

# Install once if needed:
# install.packages("DescTools")

library(DescTools)

# Skewness and kurtosis estimates
skew_x <- Skew(x)
kurt_x <- Kurt(x)

skew_y <- Skew(y)
kurt_y <- Kurt(y)

# Standard errors
SE_skew <- sqrt(6/n)
SE_kurt <- sqrt(24/n)

# 95% confidence intervals
CI_skew_x <- c(skew_x - 1.96 * SE_skew,
               skew_x + 1.96 * SE_skew)

CI_kurt_x <- c(kurt_x - 1.96 * SE_kurt,
               kurt_x + 1.96 * SE_kurt)

CI_skew_y <- c(skew_y - 1.96 * SE_skew,
               skew_y + 1.96 * SE_skew)

CI_kurt_y <- c(kurt_y - 1.96 * SE_kurt,
               kurt_y + 1.96 * SE_kurt)

# Summary table
distribution_table <- data.frame(
  Variable = c("Stress", "Sleep"),
  Skewness = round(c(skew_x, skew_y), 3),
  Skew_CI_Lower = round(c(CI_skew_x[1], CI_skew_y[1]), 3),
  Skew_CI_Upper = round(c(CI_skew_x[2], CI_skew_y[2]), 3),
  Kurtosis = round(c(kurt_x, kurt_y), 3),
  Kurt_CI_Lower = round(c(CI_kurt_x[1], CI_kurt_y[1]), 3),
  Kurt_CI_Upper = round(c(CI_kurt_x[2], CI_kurt_y[2]), 3)
)

distribution_table

###############################################################
## STEP 2C — SHAPIRO–WILK NORMALITY TESTS
###############################################################

shapiro.test(x)
shapiro.test(y)

###############################################################
## STEP 3 — VARIABLE TYPE CHECK
###############################################################

# View internal structure of dataset
str(df)

# Confirm numeric format
is.numeric(df$stress)
is.numeric(df$sleep)

###############################################################
## STEP 4 — MONOTONIC RELATIONSHIP CHECK
###############################################################

plot(x, y,
     xlab = "Stress (1–5)",
     ylab = "Sleep (Hours)",
     main = "Monotonic Relationship Check")

lines(lowess(x, y), lwd = 2)

###############################################################
## STEP 5 — EXTREME TIES CHECK
###############################################################

table(x)
table(round(y, 1))

length(unique(x)); length(x)
length(unique(y)); length(y)

###############################################################
## STEP 6 — SPEARMAN CORRELATION TEST
###############################################################

spearman_result <- cor.test(
  x,
  y,
  method = "spearman",
  use = "complete.obs"
)

spearman_result
spearman_result$estimate
spearman_result$p.value

# 95% Confidence Interval for Spearman's rho
install.packages("RVAideMemoire")
library(RVAideMemoire)

spearman.ci(x, y, conf.level = 0.95)
###############################################################
## STEP 7 — VISUALIZATION OF SPEARMAN RELATIONSHIP
###############################################################

plot(x, y,
     xlab = "Stress (1–5)",
     ylab = "Sleep (Hours)",
     main = "Spearman Relationship: Stress vs Sleep")

lines(lowess(x, y), lwd = 2)

boxplot(y ~ x,
        xlab = "Stress Level (1–5)",
        ylab = "Sleep (Hours)",
        main = "Sleep Distribution Across Stress Levels")

write.csv(
  df,
  "Spearman_Tutorial_Dataset.csv",
  row.names = FALSE
)
getwd()

