# Analysis for the third Nepal earthquake severity dataset

# 1. Set working directory and load data
root_dir <- "c:/Users/prana/OneDrive/Desktop/KU/R programming/R project"
dataset_dir <- file.path(root_dir, "dataset")
plot_dir <- file.path(root_dir, "earthquake_plots", "severity_dataset")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

setwd(dataset_dir)

severity_data <- read.csv("nepal-earthquake-severity-index-latest.csv", stringsAsFactors = FALSE)

# 2. Inspect the dataset
cat("Dataset structure:\n")
str(severity_data)
cat("\nSummary:\n")
summary(severity_data)
cat("\nFirst rows:\n")
head(severity_data)

# 3. Clean numeric columns
numeric_cols <- c("Hazard..Intensity.", "Exposure", "Housing", "Poverty", "Vulnerability", "Severity", "Severity.Normalized")
for (col in numeric_cols) {
  severity_data[[col]] <- as.numeric(severity_data[[col]])
}

severity_clean <- subset(severity_data, !is.na(Severity) & !is.na(Severity.Normalized))

# 4. Basic statistics
cat("\nValid rows:", nrow(severity_clean), "\n")
cat("Mean severity:", round(mean(severity_clean$Severity, na.rm = TRUE), 3), "\n")
cat("Highest severity value:", round(max(severity_clean$Severity, na.rm = TRUE), 3), "\n")

# 5. Create plots
# Severity distribution
png(file.path(plot_dir, "severity_distribution.png"), width = 1000, height = 700, res = 150)
hist(severity_clean$Severity,
     breaks = 20,
     col = "seagreen",
     border = "white",
     main = "Distribution of Earthquake Severity",
     xlab = "Severity")
dev.off()

# Severity vs normalized severity
png(file.path(plot_dir, "severity_vs_normalized.png"), width = 1000, height = 700, res = 150)
plot(severity_clean$Severity.Normalized,
     severity_clean$Severity,
     pch = 16,
     col = rgb(0.1, 0.6, 0.3, 0.7),
     xlab = "Severity Normalized",
     ylab = "Severity",
     main = "Severity vs Normalized Severity")
abline(lm(Severity ~ Severity.Normalized, data = severity_clean), col = "red", lwd = 2)
dev.off()

# Hazard vs severity
png(file.path(plot_dir, "hazard_vs_severity.png"), width = 1000, height = 700, res = 150)
plot(severity_clean$Hazard..Intensity.,
     severity_clean$Severity,
     pch = 16,
     col = rgb(0.8, 0.3, 0.1, 0.7),
     xlab = "Hazard (Intensity)",
     ylab = "Severity",
     main = "Hazard Intensity vs Severity")
abline(lm(Severity ~ Hazard..Intensity., data = severity_clean), col = "blue", lwd = 2)
dev.off()

cat("\nPlots saved to:", plot_dir, "\n")
