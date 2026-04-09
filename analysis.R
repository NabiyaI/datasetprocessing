# Load necessary libraries
# install.packages(c("ggplot2", "dplyr", "tidyr")) # Uncomment to install if needed
library(ggplot2)
library(dplyr)
library(tidyr)

# 1. Read Dataset
# Note: R standardizes spaces to dots in column names when read.csv is used.
data <- read.csv("Student_Performance.csv")

# 2. Data Cleaning
cat("\n--- DATA CLEANING ---\n")
cat("Checking for missing values:\n")
print(colSums(is.na(data)))

# Drop NAs if any exist
data <- na.omit(data)

# Convert Extracurricular Activities to a binary numeric format for correlation (Yes = 1, No = 0)
data$Extracurricular.Activities.Num <- ifelse(data$Extracurricular.Activities == "Yes", 1, 0)

cat("\nSummary of Cleaned Dataset:\n")
print(summary(data))

# 3. Calculate Mean and Standard Deviation
cat("\n--- DESCRIPTIVE STATISTICS ---\n")
numeric_cols <- c("Hours.Studied", "Previous.Scores", "Sleep.Hours", 
                  "Sample.Question.Papers.Practiced", "Performance.Index", 
                  "Extracurricular.Activities.Num")

cat("\nMean of Numeric Variables:\n")
mean_vals <- sapply(data[numeric_cols], mean)
print(mean_vals)

cat("\nStandard Deviation of Numeric Variables:\n")
sd_vals <- sapply(data[numeric_cols], sd)
print(sd_vals)

# 4. Correlation
cat("\n--- CORRELATION ---\n")
cor_matrix <- cor(data[numeric_cols])
print(cor_matrix)

# 5. Regression Analysis
cat("\n--- REGRESSION ANALYSIS ---\n")
# Predict Performance Index based on other variables
model <- lm(Performance.Index ~ Hours.Studied + Previous.Scores + Sleep.Hours + 
              Sample.Question.Papers.Practiced + Extracurricular.Activities, data=data)
print(summary(model))

# 6. Data Visualization
cat("\n--- GENERATING GRAPHS ---\n")
dir.create("plots", showWarnings = FALSE)

# a. Histogram of Performance Index
p1 <- ggplot(data, aes(x=Performance.Index)) + 
  geom_histogram(fill="skyblue", color="black", bins=30) +
  theme_minimal() + 
  labs(title="Histogram of Performance Index", x="Performance Index", y="Frequency")
ggsave("plots/Histogram_Performance_Index.png", p1, width=8, height=6)

# b. Box plot of Performance Index by Extracurricular Activities
p2 <- ggplot(data, aes(x=Extracurricular.Activities, y=Performance.Index, fill=Extracurricular.Activities)) + 
  geom_boxplot() + 
  theme_minimal() +
  labs(title="Box Plot of Performance by Extracurricular Activities")
ggsave("plots/BoxPlot_Performance_Extracurricular.png", p2, width=8, height=6)

# c. Regression Scatter Plot (Previous Scores vs Performance Index)
p3 <- ggplot(data, aes(x=Previous.Scores, y=Performance.Index)) + 
  geom_point(alpha=0.5, color="darkgreen") + 
  geom_smooth(method="lm", color="red", se=TRUE) +
  theme_minimal() +
  labs(title="Regression: Previous Scores vs Performance Index", x="Previous Scores", y="Performance Index")
ggsave("plots/Regression_PreviousScores_Performance.png", p3, width=8, height=6)

cat("Graphs successfully saved in the 'plots' directory.\n")
