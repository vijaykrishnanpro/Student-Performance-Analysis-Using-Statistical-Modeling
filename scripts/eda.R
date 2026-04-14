# =========================================================
# Student Performance Analysis
# Exploratory Data Analysis (EDA)
# Member 2
# =========================================================

# -------------------------------
# 1. Set Working Directory
# -------------------------------
setwd("C:/Users/vijay/Downloads/VIT Downloads/R/Proj")

# -------------------------------
# 2. Install & Load Libraries
# -------------------------------
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(dplyr)) install.packages("dplyr")
if (!require(reshape2)) install.packages("reshape2")

library(ggplot2)
library(dplyr)
library(reshape2)

# -------------------------------
# 3. Load Clean Dataset
# -------------------------------
data <- read.csv("output/clean_student_data.csv")

cat("\n--- Data Loaded Successfully ---\n")
str(data)

# -------------------------------
# 4. Summary Statistics
# -------------------------------
cat("\n--- Summary Statistics ---\n")
summary(data)

# -------------------------------
# 5. Distribution of Final Grades
# -------------------------------
ggplot(data, aes(x = G3)) +
  geom_histogram(binwidth = 2) +
  ggtitle("Distribution of Final Grades")

# -------------------------------
# 6. Study Time vs Final Grade
# -------------------------------
ggplot(data, aes(x = studytime, y = G3)) +
  geom_boxplot() +
  ggtitle("Study Time vs Final Grade")

# -------------------------------
# 7. Failures vs Final Grade
# -------------------------------
ggplot(data, aes(x = failures, y = G3)) +
  geom_boxplot() +
  ggtitle("Failures vs Final Grade")

# -------------------------------
# 8. Alcohol Consumption vs Grade
# -------------------------------
ggplot(data, aes(x = total_alcohol, y = G3)) +
  geom_point() +
  ggtitle("Alcohol Consumption vs Final Grade")

# -------------------------------
# 9. Gender vs Performance
# -------------------------------
ggplot(data, aes(x = sex, y = G3)) +
  geom_boxplot() +
  ggtitle("Gender vs Final Grade")

# -------------------------------
# 10. Correlation Analysis
# -------------------------------
cat("\n--- Correlation Matrix ---\n")

numeric_data <- data %>%
  select(where(is.numeric))

cor_matrix <- cor(numeric_data)
print(cor_matrix)

# -------------------------------
# 11. Correlation Heatmap (NEW)
# -------------------------------
cat("\n--- Correlation Heatmap ---\n")

melted_cor <- melt(cor_matrix)

ggplot(melted_cor, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  ggtitle("Correlation Heatmap") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# -------------------------------
# 12. Key Insights
# -------------------------------
cat("\n--- Key Insights ---\n")

cat("1. Higher study time generally leads to better grades.\n")
cat("2. Students with more failures tend to have lower performance.\n")
cat("3. Alcohol consumption shows a negative impact on grades.\n")
cat("4. Strong correlation observed between G1, G2, and G3.\n")

# =========================================================
# END OF SCRIPT
# =========================================================