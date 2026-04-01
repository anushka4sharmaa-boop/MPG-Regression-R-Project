# ============================================================
#   2ND SEM R PROJECT: Predicting Car Fuel Efficiency (MPG)
#   Dataset: mtcars (built-in)
#   Method: Simple & Multiple Linear Regression
# ============================================================


# ── PART 1: LOAD & EXPLORE THE DATA ─────────────────────────

# Load dataset
data(mtcars)

# View first 6 rows
head(mtcars)

# View full dataset (opens in RStudio viewer)
View(mtcars)

# Summary statistics
summary(mtcars)

# Dimensions: rows x columns
dim(mtcars)

# Column names
colnames(mtcars)

# Check for missing values (should be 0)
sum(is.na(mtcars))

# Correlation of all variables with mpg
cor(mtcars)[, "mpg"]


# ── PART 2: VISUALIZE THE DATA ───────────────────────────────

# Install ggplot2 if not already installed (run once)
# install.packages("ggplot2")

library(ggplot2)

# Plot 1: MPG vs Weight
ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point(color = "steelblue", size = 3) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(
    title = "MPG vs Car Weight",
    subtitle = "Heavier cars tend to have lower fuel efficiency",
    x = "Weight (1000 lbs)",
    y = "Miles Per Gallon (MPG)"
  ) +
  theme_minimal()

# Plot 2: MPG vs Horsepower
ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(color = "darkgreen", size = 3) +
  geom_smooth(method = "lm", color = "orange", se = TRUE) +
  labs(
    title = "MPG vs Horsepower",
    subtitle = "Higher horsepower generally means lower MPG",
    x = "Horsepower (hp)",
    y = "Miles Per Gallon (MPG)"
  ) +
  theme_minimal()

# Plot 3: MPG by Number of Cylinders (Boxplot)
ggplot(mtcars, aes(x = factor(cyl), y = mpg, fill = factor(cyl))) +
  geom_boxplot() +
  labs(
    title = "MPG by Number of Cylinders",
    x = "Cylinders",
    y = "Miles Per Gallon (MPG)",
    fill = "Cylinders"
  ) +
  theme_minimal()

# Plot 4: Histogram of MPG distribution
ggplot(mtcars, aes(x = mpg)) +
  geom_histogram(binwidth = 2, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of MPG",
    x = "Miles Per Gallon",
    y = "Count"
  ) +
  theme_minimal()


# ── PART 3: BUILD REGRESSION MODELS ─────────────────────────

# --- Simple Linear Regression (only weight as predictor) ---
simple_model <- lm(mpg ~ wt, data = mtcars)
summary(simple_model)

# --- Multiple Linear Regression (weight + horsepower + cylinders) ---
multi_model <- lm(mpg ~ wt + hp + cyl, data = mtcars)
summary(multi_model)

# Compare R-squared of both models
cat("Simple Model R-squared: ", summary(simple_model)$r.squared, "\n")
cat("Multiple Model R-squared:", summary(multi_model)$r.squared, "\n")


# ── PART 4: CHECK MODEL ASSUMPTIONS ─────────────────────────

# Diagnostic plots for the multiple regression model
# (4 plots: Residuals, Q-Q, Scale-Location, Leverage)
par(mfrow = c(2, 2))   # arrange plots in 2x2 grid
plot(multi_model)
par(mfrow = c(1, 1))   # reset to normal


# ── PART 5: MAKE PREDICTIONS ─────────────────────────────────

# Predict MPG for a new car
# wt = 3.5 (3500 lbs), hp = 110, cyl = 6
new_car <- data.frame(wt = 3.5, hp = 110, cyl = 6)
predicted_mpg <- predict(multi_model, newdata = new_car)
cat("Predicted MPG for new car:", round(predicted_mpg, 2), "\n")

# Predict with confidence interval
predict(multi_model, newdata = new_car, interval = "confidence")


# ── PART 6: MODEL COEFFICIENTS SUMMARY ──────────────────────

# See coefficients clearly
coef(multi_model)

# Confidence intervals for each coefficient
confint(multi_model)

# ============================================================
#   END OF PROJECT
# ============================================================
