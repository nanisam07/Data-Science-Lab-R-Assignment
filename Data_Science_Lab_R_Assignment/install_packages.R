# Run this script once to install the packages required by all experiments.
required_packages <- c(
  "dplyr", "moments", "ggplot2", "GGally", "andrews",
  "class", "e1071", "rpart", "caret", "pROC",
  "ResourceSelection", "MASS"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, dependencies = TRUE)
}

cat("Package installation check completed.\n")
