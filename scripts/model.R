# =========================================================
# Student Performance Analysis
# Statistical Modeling & Prediction
# Member 3
# =========================================================

# -------------------------------
# 1. Set Working Directory
# -------------------------------
setwd("C:/Users/vijay/Downloads/VIT Downloads/R/Proj")

# -------------------------------
# 2. Install & Load Libraries
# -------------------------------
if (!require(dplyr)) install.packages("dplyr")

library(dplyr)

# -------------------------------
# 3. Load Clean Dataset
# -------------------------------
data <- read.csv("output/clean_student_data.csv")

cat("\n--- Data Loaded ---\n")
str(data)

# -------------------------------
# 4. Select Important Variables
# -------------------------------
# Avoid using G1 and G2 for realistic prediction (optional)
model_data <- data %>%
  select(G3, studytime, failures, absences, total_alcohol)

# -------------------------------
# 5. Build Linear Regression Model
# -------------------------------
model <- lm(G3 ~ studytime + failures + absences + total_alcohol, data = model_data)

cat("\n--- Model Summary ---\n")
summary(model)

# -------------------------------
# 6. Model Evaluation
# -------------------------------
cat("\n--- Model Evaluation ---\n")

# R-squared
r2 <- summary(model)$r.squared
cat("R-squared:", r2, "\n")

# Predictions
predicted <- predict(model, model_data)

# RMSE Calculation
rmse <- sqrt(mean((model_data$G3 - predicted)^2))
cat("RMSE:", rmse, "\n")

# -------------------------------
# 7. Actual vs Predicted Plot
# -------------------------------
plot(model_data$G3, predicted,
     main = "Actual vs Predicted Grades",
     xlab = "Actual G3",
     ylab = "Predicted G3")

abline(0, 1)  # perfect prediction line

# -------------------------------
# 8. Predict New Student Example
# -------------------------------
new_student <- data.frame(
  studytime = 3,
  failures = 0,
  absences = 5,
  total_alcohol = 2
)

predicted_grade <- predict(model, new_student)

cat("\n--- Prediction for New Student ---\n")
cat("Predicted Final Grade:", predicted_grade, "\n")

# -------------------------------
# 9. Save Predictions
# -------------------------------
model_data$Predicted_G3 <- predicted

write.csv(model_data, "output/model_predictions.csv", row.names = FALSE)

cat("\n✅ Predictions saved in output folder\n")

# =========================================================
# END OF SCRIPT
# =========================================================