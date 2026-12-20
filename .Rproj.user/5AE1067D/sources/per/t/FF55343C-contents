
# ============================================================
# DATA SCIENCE LAB - QUESTION 2
# Exploratory Data Analysis (EDA) and Visualization
# Dataset: Iris
# ============================================================

# 1. Install and load required packages

packages <- c("ggplot2", "GGally")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(ggplot2)
library(GGally)

# 2. Load dataset

data <- iris

cat("\n========== DATASET INFORMATION ==========\n")

print(head(data))
print(str(data))
print(summary(data))
print(dim(data))

# Create output folder automatically

dir.create("outputs", showWarnings = FALSE)

# Helper function to save plots

save_plot <- function(plot, filename, width = 8, height = 6) {
  ggsave(
    filename = file.path("outputs", filename),
    plot = plot,
    width = width,
    height = height,
    dpi = 300
  )
}

# 3. Histogram

histogram <- ggplot(data, aes(x = Sepal.Length)) +
  geom_histogram(bins = 20, fill = "skyblue",
                 color = "black") +
  labs(
    title = "Histogram of Sepal Length",
    x = "Sepal Length",
    y = "Frequency"
  ) +
  theme_minimal()

print(histogram)
save_plot(histogram, "histogram.png")

# 4. Boxplot

boxplot <- ggplot(data, aes(x = Species,
                            y = Sepal.Length,
                            fill = Species)) +
  geom_boxplot() +
  labs(
    title = "Sepal Length Distribution by Species",
    x = "Species",
    y = "Sepal Length"
  ) +
  theme_minimal()

print(boxplot)
save_plot(boxplot, "boxplot.png")

# 5. Density plot

density_plot <- ggplot(data, aes(x = Petal.Length,
                                  color = Species,
                                  fill = Species)) +
  geom_density(alpha = 0.3) +
  labs(
    title = "Density Plot of Petal Length",
    x = "Petal Length",
    y = "Density"
  ) +
  theme_minimal()

print(density_plot)
save_plot(density_plot, "density_plot.png")

# 6. Scatter plot

scatter <- ggplot(data,
                  aes(x = Sepal.Length,
                      y = Petal.Length,
                      color = Species)) +
  geom_point(size = 2) +
  labs(
    title = "Sepal Length vs Petal Length",
    x = "Sepal Length",
    y = "Petal Length"
  ) +
  theme_minimal()

print(scatter)
save_plot(scatter, "scatter_plot.png")

# 7. Scatterplot matrix

scatter_matrix <- GGally::ggpairs(
  data,
  columns = 1:4,
  aes(color = Species, alpha = 0.7)
)

print(scatter_matrix)

ggsave(
  "outputs/scatterplot_matrix.png",
  plot = scatter_matrix,
  width = 10,
  height = 10,
  dpi = 300
)

# 8. Bubble chart

bubble_chart <- ggplot(
  data,
  aes(x = Sepal.Length,
      y = Petal.Length,
      size = Petal.Width,
      color = Species)
) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Bubble Chart of Iris Dataset",
    x = "Sepal Length",
    y = "Petal Length",
    size = "Petal Width"
  ) +
  theme_minimal()

print(bubble_chart)
save_plot(bubble_chart, "bubble_chart.png")

# 9. Parallel coordinates plot

parallel_plot <- GGally::ggparcoord(
  data,
  columns = 1:4,
  groupColumn = 5,
  scale = "uniminmax"
) +
  labs(title = "Parallel Coordinates Plot of Iris Dataset") +
  theme_minimal()

print(parallel_plot)
save_plot(parallel_plot, "parallel_coordinates.png")

# 10. Andrews curves

# Standardize numerical variables

scaled_data <- scale(data[, 1:4])

# Generate Andrews curves using Fourier representation

t <- seq(-pi, pi, length.out = 100)

andrews_data <- data.frame()

for (i in 1:nrow(scaled_data)) {

  y <- scaled_data[i, 1] / sqrt(2) +
       scaled_data[i, 2] * sin(t) +
       scaled_data[i, 3] * cos(t) +
       scaled_data[i, 4] * sin(2 * t)

  temp <- data.frame(
    Observation = i,
    Angle = t,
    Value = y,
    Species = data$Species[i]
  )

  andrews_data <- rbind(andrews_data, temp)
}

andrews_plot <- ggplot(
  andrews_data,
  aes(x = Angle,
      y = Value,
      group = Observation,
      color = Species)
) +
  geom_line(alpha = 0.35) +
  labs(
    title = "Andrews Curves of Iris Dataset",
    x = "Angle",
    y = "Function Value"
  ) +
  theme_minimal()

print(andrews_plot)
save_plot(andrews_plot, "andrews_curves.png")

# 11. Correlation matrix

numeric_data <- data[, 1:4]

correlation_matrix <- cor(numeric_data)

cat("\n========== CORRELATION MATRIX ==========\n")
print(correlation_matrix)

write.csv(
  correlation_matrix,
  "outputs/correlation_matrix.csv"
)

# 12. Correlation interpretation

cat("\n========== CORRELATION INTERPRETATION ==========\n")

cat("\nCorrelation between Sepal Length and Petal Length:",
    cor(data$Sepal.Length, data$Petal.Length), "\n")

cat("\nCorrelation between Sepal Width and Petal Width:",
    cor(data$Sepal.Width, data$Petal.Width), "\n")

# 13. Correlation heatmap

correlation_df <- as.data.frame(
  as.table(correlation_matrix)
)

heatmap <- ggplot(
  correlation_df,
  aes(x = Var1, y = Var2, fill = Freq)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Freq, 2)), size = 4) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0
  ) +
  labs(
    title = "Correlation Heatmap",
    x = "",
    y = "",
    fill = "Correlation"
  ) +
  theme_minimal()

print(heatmap)
save_plot(heatmap, "correlation_heatmap.png")

# 14. Final result

cat("\n========================================\n")
cat("QUESTION 2 EXECUTED SUCCESSFULLY!\n")
cat("All plots and correlation results saved in outputs/.\n")
cat("========================================\n")
