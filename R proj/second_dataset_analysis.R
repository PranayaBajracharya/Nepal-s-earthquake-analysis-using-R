# Analysis for the second Nepal earthquake dataset

# 1. Set working directory and load data
root_dir <- "c:/Users/prana/OneDrive/Desktop/KU/R programming/R project"
dataset_dir <- file.path(root_dir, "dataset")
plot_dir <- file.path(root_dir, "earthquake_plots", "nepal_earthquakes_dataset")
dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

setwd(dataset_dir)

nepal_earthquakes <- read.csv("nepal_earthquakes.csv", stringsAsFactors = FALSE)

# 2. Inspect the dataset
cat("Dataset structure:\n")
str(nepal_earthquakes)
cat("\nSummary:\n")
summary(nepal_earthquakes)
cat("\nFirst rows:\n")
head(nepal_earthquakes)

# 3. Clean numeric fields and add year
nepal_earthquakes$Magnitude <- as.numeric(nepal_earthquakes$Magnitude)
nepal_earthquakes$Latitude <- as.numeric(nepal_earthquakes$Latitude)
nepal_earthquakes$Longitude <- as.numeric(nepal_earthquakes$Longitude)
nepal_earthquakes$Date_AD <- as.Date(nepal_earthquakes$Date_AD)
nepal_earthquakes$Year <- as.integer(format(nepal_earthquakes$Date_AD, "%Y"))

nepal_clean <- subset(nepal_earthquakes, !is.na(Magnitude) & !is.na(Latitude) & !is.na(Longitude) & !is.na(Year))

# 4. Basic statistics
cat("\nValid rows:", nrow(nepal_clean), "\n")
cat("Mean magnitude:", round(mean(nepal_clean$Magnitude, na.rm = TRUE), 3), "\n")
cat("Maximum magnitude:", max(nepal_clean$Magnitude, na.rm = TRUE), "\n")

# 5. Create plots
# Histogram of magnitudes
png(file.path(plot_dir, "magnitude_histogram.png"), width = 1000, height = 700, res = 150)
hist(nepal_clean$Magnitude,
     breaks = 20,
     col = "steelblue",
     border = "white",
     main = "Distribution of Earthquake Magnitudes",
     xlab = "Magnitude")
dev.off()

# Magnitude over time
png(file.path(plot_dir, "magnitude_vs_year.png"), width = 1000, height = 700, res = 150)
plot(nepal_clean$Year,
     nepal_clean$Magnitude,
     pch = 16,
     col = rgb(0.2, 0.4, 0.8, 0.6),
     xlab = "Year",
     ylab = "Magnitude",
     main = "Magnitude by Year")
lines(stats::lowess(nepal_clean$Year, nepal_clean$Magnitude), col = "red", lwd = 2)
dev.off()

# Location map-style scatter plot
png(file.path(plot_dir, "location_map.png"), width = 1000, height = 700, res = 150)
plot(nepal_clean$Longitude,
     nepal_clean$Latitude,
     pch = 16,
     col = ifelse(nepal_clean$Magnitude >= 6, "red", "darkorange"),
     xlab = "Longitude",
     ylab = "Latitude",
     main = "Earthquake Locations and Magnitude")
legend("topright", legend = c("< 6.0", ">= 6.0"), col = c("darkorange", "red"), pch = 16)
dev.off()

cat("\nPlots saved to:", plot_dir, "\n")
