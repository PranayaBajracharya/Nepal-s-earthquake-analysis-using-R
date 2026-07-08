# Complete analysis for the Nepal earthquake dataset

# 1. Set working directory and load the data
setwd("c:/Users/prana/OneDrive/Desktop/KU/R programming/R project/dataset")

nepal_earthquakes <- read.csv("nepal_earthquakes_2015_2025.csv", stringsAsFactors = FALSE)

# 2. Inspect the dataset
cat("Dataset structure:\n")
str(nepal_earthquakes)

cat("\nSummary:\n")
summary(nepal_earthquakes)

cat("\nFirst rows:\n")
head(nepal_earthquakes)

# 3. Clean numeric columns
nepal_earthquakes$Magnitude <- as.numeric(nepal_earthquakes$Magnitude)
nepal_earthquakes$Depth_km <- as.numeric(nepal_earthquakes$Depth_km)
nepal_earthquakes$Longitude <- as.numeric(nepal_earthquakes$Longitude)
nepal_earthquakes$Latitude <- as.numeric(nepal_earthquakes$Latitude)

# Remove rows with missing values in the main variables
nepal_clean <- subset(nepal_earthquakes, !is.na(Magnitude) & !is.na(Depth_km))

# 4. Basic descriptive statistics
cat("\nNumber of valid rows:", nrow(nepal_clean), "\n")
cat("Mean magnitude:", round(mean(nepal_clean$Magnitude), 3), "\n")
cat("Mean depth:", round(mean(nepal_clean$Depth_km), 3), "\n")
cat("Correlation between magnitude and depth:", round(cor(nepal_clean$Magnitude, nepal_clean$Depth_km), 4), "\n")

# 5. Create visualizations
plots_dir <- file.path("..", "earthquake_plots")
dir.create(plots_dir, showWarnings = FALSE, recursive = TRUE)

save_plot <- function(file_name, plot_func) {
  png(file.path(plots_dir, file_name), width = 1000, height = 700, res = 150)
  plot_func()
  dev.off()
}

# Histogram of earthquake magnitudes
save_plot("nepal_magnitude_histogram.png", function() {
  hist(nepal_clean$Magnitude, breaks = 20, col = "steelblue", border = "white",
       main = "Distribution of Earthquake Magnitudes", xlab = "Magnitude", ylab = "Frequency")
})

# Scatter plot of magnitude vs depth
save_plot("nepal_magnitude_vs_depth.png", function() {
  plot(nepal_clean$Depth_km, nepal_clean$Magnitude,
       xlab = "Depth (km)", ylab = "Magnitude",
       main = "Nepal Earthquakes: Magnitude vs Depth",
       pch = 16, col = rgb(0.2, 0.4, 0.8, 0.5))
  abline(lm(Magnitude ~ Depth_km, data = nepal_clean), col = "red", lwd = 2)
})

# Boxplot comparing magnitude by depth group
nepal_clean$Depth_Group <- ifelse(nepal_clean$Depth_km <= 20, "Shallow", "Deep")
save_plot("nepal_magnitude_by_depth_group.png", function() {
  boxplot(Magnitude ~ Depth_Group, data = nepal_clean,
          col = c("lightgreen", "salmon"),
          main = "Magnitude by Depth Category",
          xlab = "Depth Category", ylab = "Magnitude")
})

# Scatter plot of earthquake locations colored by magnitude
save_plot("nepal_earthquake_locations.png", function() {
  plot(nepal_clean$Longitude, nepal_clean$Latitude,
       pch = 16, col = ifelse(nepal_clean$Magnitude >= 6, "red", "blue"),
       cex = ifelse(nepal_clean$Magnitude >= 6, 1.2, 0.7),
       main = "Earthquake Locations in Nepal",
       xlab = "Longitude", ylab = "Latitude")
  legend("topright", legend = c("Magnitude >= 6", "Magnitude < 6"),
         col = c("red", "blue"), pch = 16, bty = "n")
})

# 6. Additional interpretation
shallow_quakes <- subset(nepal_clean, Depth_km <= 20)
deep_quakes <- subset(nepal_clean, Depth_km > 20)

cat("\nShallow earthquakes (<=20 km):", nrow(shallow_quakes), "\n")
cat("Deep earthquakes (>20 km):", nrow(deep_quakes), "\n")
cat("Mean magnitude for shallow quakes:", round(mean(shallow_quakes$Magnitude), 3), "\n")
cat("Mean magnitude for deep quakes:", round(mean(deep_quakes$Magnitude), 3), "\n")

# 7. Final conclusion
cat("\nConclusion:\n")
cat("The dataset shows almost no strong linear relationship between earthquake magnitude and depth.\n")
cat("Most earthquakes in the dataset are shallow, and the strongest earthquake is also shallow.\n")
cat("This suggests that in Nepal, earthquake magnitude is not strongly explained by depth alone.\n")
