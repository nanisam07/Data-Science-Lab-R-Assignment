# Q1: Data Import, Preprocessing and Descriptive Statistics
# Dataset: Titanic passenger data (public GitHub CSV)

required <- c("dplyr", "moments")
for (p in required) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(dplyr)
library(moments)

dir.create("outputs", showWarnings = FALSE)

DATA_URL <- "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"
titanic <- read.csv(DATA_URL, stringsAsFactors = FALSE)

cat("\n--- Dataset structure ---\n")
str(titanic)
cat("\n--- Dimensions (rows, columns) ---\n")
print(dim(titanic))
cat("\n--- Summary ---\n")
print(summary(titanic))

cat("\n--- Missing values by column ---\n")
missing_counts <- colSums(is.na(titanic))
print(missing_counts)

# Handle missing numeric values using the median; categorical values using the mode.
mode_value <- function(x) {
  observed <- x[!is.na(x)]
  if (length(observed) == 0) return(NA)
  names(which.max(table(observed)))
}

clean_data <- titanic
for (column in names(clean_data)) {
  if (anyNA(clean_data[[column]])) {
    if (is.numeric(clean_data[[column]])) {
      med <- median(clean_data[[column]], na.rm = TRUE)
      clean_data[[column]][is.na(clean_data[[column]])] <- med
    } else {
      mv <- mode_value(clean_data[[column]])
      clean_data[[column]][is.na(clean_data[[column]])] <- mv
    }
  }
}

duplicate_count <- sum(duplicated(clean_data))
cat("\nDuplicate records found:", duplicate_count, "\n")
clean_data <- clean_data[!duplicated(clean_data), ]

# Calculate descriptive statistics for numeric variables.
numeric_data <- clean_data[, vapply(clean_data, is.numeric, logical(1)), drop = FALSE]

get_mode_numeric <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_real_)
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

statistics <- data.frame(
  Variable = names(numeric_data),
  Mean = vapply(numeric_data, mean, numeric(1), na.rm = TRUE),
  Median = vapply(numeric_data, median, numeric(1), na.rm = TRUE),
  Mode = vapply(numeric_data, get_mode_numeric, numeric(1)),
  Variance = vapply(numeric_data, var, numeric(1), na.rm = TRUE),
  Standard_Deviation = vapply(numeric_data, sd, numeric(1), na.rm = TRUE),
  Skewness = vapply(numeric_data, moments::skewness, numeric(1), na.rm = TRUE),
  Kurtosis = vapply(numeric_data, moments::kurtosis, numeric(1), na.rm = TRUE)
)
cat("\n--- Descriptive statistics ---\n")
print(statistics)

# Detect outliers with the IQR rule and cap them at the lower/upper fences.
outlier_summary <- data.frame(
  Variable = character(), Lower_Fence = numeric(),
  Upper_Fence = numeric(), Outlier_Count = integer()
)

for (column in names(numeric_data)) {
  x <- clean_data[[column]]
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr_value <- IQR(x, na.rm = TRUE)
  lower <- q1 - 1.5 * iqr_value
  upper <- q3 + 1.5 * iqr_value
  outlier_count <- sum(x < lower | x > upper, na.rm = TRUE)

  outlier_summary <- rbind(
    outlier_summary,
    data.frame(Variable = column, Lower_Fence = lower,
               Upper_Fence = upper, Outlier_Count = outlier_count)
  )

  clean_data[[column]] <- pmin(pmax(x, lower), upper)
}

cat("\n--- IQR outlier summary ---\n")
print(outlier_summary)
cat("\nRows after duplicate removal:", nrow(clean_data), "\n")

write.csv(statistics, "outputs/q1_descriptive_statistics.csv", row.names = FALSE)
write.csv(outlier_summary, "outputs/q1_iqr_outliers.csv", row.names = FALSE)
write.csv(clean_data, "outputs/q1_cleaned_titanic.csv", row.names = FALSE)
cat("\nQ1 completed. Results saved in outputs/.\\n")
