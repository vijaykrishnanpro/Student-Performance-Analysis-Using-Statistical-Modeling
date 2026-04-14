# =========================================================
# Student Performance Analysis
# Data Collection & Cleaning Script
# Member 1
# =========================================================

# -------------------------------
# 1. Set Working Directory
# -------------------------------
setwd("C:/Users/vijay/Downloads/VIT Downloads/R/Proj")

# -------------------------------
# 2. Install & Load Required Libraries
# -------------------------------
if (!require(dplyr)) install.packages("dplyr")
if (!require(tidyr)) install.packages("tidyr")

library(dplyr)
library(tidyr)

# -------------------------------
# 3. Load Dataset (IMPORTANT FIX)
# -------------------------------
# Use sep=";" because dataset uses semicolon
data <- read.csv("Data/student-mat.csv", sep = ";", stringsAsFactors = FALSE)

# View structure
cat("\n--- Initial Data Overview ---\n")
str(data)
head(data)

# -------------------------------
# 4. Check Missing Values
# -------------------------------
cat("\n--- Missing Values Check ---\n")
print(sum(is.na(data)))
print(colSums(is.na(data)))

# Remove missing values if any
data <- na.omit(data)

# -------------------------------
# 5. Convert Categorical Variables to Factors
# -------------------------------
cat("\n--- Converting Character Columns to Factors ---\n")

data[] <- lapply(data, function(x) {
  if (is.character(x)) {
    as.factor(x)
  } else {
    x
  }
})

# Verify
str(data)

# -------------------------------
# 6. Outlier Detection & Removal (G3)
# -------------------------------
cat("\n--- Outlier Detection for G3 ---\n")

Q1 <- quantile(data$G3, 0.25)
Q3 <- quantile(data$G3, 0.75)
IQR_value <- Q3 - Q1

lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

data <- data %>%
  filter(G3 >= lower_bound & G3 <= upper_bound)

cat("Outliers removed based on G3\n")

# -------------------------------
# 7. Feature Engineering
# -------------------------------
cat("\n--- Feature Engineering ---\n")

# Average Score
data$avg_score <- (data$G1 + data$G2 + data$G3) / 3

# Pass/Fail Category
data$pass <- ifelse(data$G3 >= 10, "Pass", "Fail")
data$pass <- as.factor(data$pass)

# Total Alcohol Consumption
data$total_alcohol <- data$Dalc + data$Walc

# -------------------------------
# 8. Final Data Check
# -------------------------------
cat("\n--- Final Data Summary ---\n")
summary(data)
str(data)

# -------------------------------
# 9. Save Clean Dataset
# -------------------------------
write.csv(data, "output/clean_student_data.csv", row.names = FALSE)

cat("\n✅ Clean dataset saved in output folder\n")

# -------------------------------
# 10. Generate Data Dictionary
# -------------------------------
cat("\n--- Data Dictionary ---\n")

data_dict <- data.frame(
  Variable = colnames(data),
  Type = sapply(data, class)
)

print(data_dict)

write.csv(data_dict, "output/data_dictionary.csv", row.names = FALSE)

cat("\n✅ Data dictionary saved in output folder\n")

# =========================================================
# END OF SCRIPT
# =========================================================