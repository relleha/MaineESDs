#!/usr/bin/env Rscript
# ==============================================================================
# RANGER RANDOM FOREST - SI CLASSIFICATION COMPARISON
# ==============================================================================
# Uses the same train/val/test splits as CNN models for fair comparison
# Evaluates on combined validation + test sets
# Uses default ranger hyperparameters
# 
# Date: February 2025
# ==============================================================================

library(terra)
library(ranger)
library(caret)

cat("\n")
cat(strrep("=", 80), "\n")
cat("RANGER RANDOM FOREST - SI CLASSIFICATION\n")
cat("Using CNN train/val/test splits\n")
cat(strrep("=", 80), "\n\n")

# ==============================================================================
# CONFIGURATION
# ==============================================================================

PROJECT_DIR <- "/media/nped/wv/spodic_gcp"
OUTPUTS_DIR <- file.path(PROJECT_DIR, "outputs")

# ==============================================================================
# LOAD DATA
# ==============================================================================

cat("STEP 1: Loading data\n")
cat(strrep("-", 80), "\n")

# Load the same data splits used by CNN models
data_splits <- readRDS(file.path(OUTPUTS_DIR, "data_splits.rds"))

# Load points
pts <- vect(file.path(PROJECT_DIR, "data", "train.shp"))
pts_df <- as.data.frame(pts, geom = "XY")

cat("  ✓ Loaded", nrow(pts_df), "points\n")
cat("  ✓ Loaded data splits:\n")
cat("    Training:  ", length(data_splits$train_idx), "samples\n")
cat("    Validation:", length(data_splits$val_idx), "samples\n")
cat("    Test:      ", length(data_splits$test_idx), "samples\n\n")

# ==============================================================================
# EXTRACT COVARIATE VALUES
# ==============================================================================

cat("STEP 2: Extracting covariate values\n")
cat(strrep("-", 80), "\n")

# Load covariates
covariates <- rast(file.path(PROJECT_DIR, "cov", "tiles", "cov.vrt"))
n_bands <- nlyr(covariates)

cat("  Loading", n_bands, "covariate bands...\n")

# Ensure CRS match
if(!identical(crs(pts), crs(covariates))) {
  cat("  Reprojecting points to match raster CRS...\n")
  pts <- project(pts, crs(covariates))
}

# Extract all covariate values at point locations
cat("  Extracting covariate values at point locations...\n")
cov_values <- extract(covariates, pts)
cov_values <- cov_values[, -1]  # Remove ID column

cat("  ✓ Extracted", ncol(cov_values), "covariates\n\n")

# ==============================================================================
# PREPARE DATA SPLITS
# ==============================================================================

cat("STEP 3: Preparing data splits\n")
cat(strrep("-", 80), "\n")

# Extract SI values and remove NAs
si_values <- pts_df$SI
valid_idx <- which(!is.na(si_values))

cat("  Total samples with SI:", length(valid_idx), "\n")

# Map data_splits indices to valid samples
train_valid <- intersect(data_splits$train_idx, valid_idx)
val_valid <- intersect(data_splits$val_idx, valid_idx)
test_valid <- intersect(data_splits$test_idx, valid_idx)

# Combine validation and test for evaluation
eval_valid <- c(val_valid, test_valid)

cat("  After removing SI NAs:\n")
cat("    Training:  ", length(train_valid), "samples\n")
cat("    Eval (val+test):", length(eval_valid), "samples\n\n")

# Prepare training data
train_data <- data.frame(
  SI = factor(si_values[train_valid]),
  cov_values[train_valid, ]
)

# Prepare evaluation data
eval_data <- data.frame(
  SI = factor(si_values[eval_valid]),
  cov_values[eval_valid, ]
)

# Check for constant or NA columns
constant_cols <- sapply(train_data[, -1], function(x) {
  length(unique(x[!is.na(x)])) <= 1
})

if(any(constant_cols)) {
  cat("  ⚠ Removing", sum(constant_cols), "constant columns\n")
  keep_cols <- c(TRUE, !constant_cols)
  train_data <- train_data[, keep_cols]
  eval_data <- eval_data[, keep_cols]
}

cat("\n  Final feature count:", ncol(train_data) - 1, "\n")
cat("  SI class distribution (training):\n")
print(table(train_data$SI))
cat("\n")

# ==============================================================================
# TRAIN RANGER RANDOM FOREST
# ==============================================================================

cat("STEP 4: Training ranger Random Forest\n")
cat(strrep("-", 80), "\n")

cat("  Using default ranger hyperparameters:\n")
cat("    num.trees: 500 (default)\n")
cat("    mtry: sqrt(p) (default for classification)\n")
cat("    min.node.size: 1 (default for classification)\n\n")

# Train model with default parameters
set.seed(123)
rf_model <- ranger(
  SI ~ .,
  data = train_data,
  probability = FALSE,  # Class prediction mode
  num.trees = 500,
  importance = "impurity",
  verbose = TRUE
)

cat("\n  ✓ Model trained\n")
cat("    OOB prediction error:", sprintf("%.2f%%", rf_model$prediction.error * 100), "\n\n")

# ==============================================================================
# PREDICT ON EVALUATION SET
# ==============================================================================

cat("STEP 5: Predicting on evaluation set (val + test)\n")
cat(strrep("-", 80), "\n")

# Make predictions
eval_preds <- predict(rf_model, data = eval_data)$predictions

cat("  ✓ Predictions complete\n\n")

# ==============================================================================
# CALCULATE PERFORMANCE METRICS
# ==============================================================================

cat("STEP 6: Calculating performance metrics\n")
cat(strrep("-", 80), "\n")

# Confusion matrix
cm <- confusionMatrix(eval_preds, eval_data$SI)

# Extract metrics
accuracy <- cm$overall["Accuracy"]
weighted_f1 <- cm$byClass[, "F1"]
weighted_f1_mean <- mean(weighted_f1, na.rm = TRUE)

cat("  Performance on evaluation set (val + test combined):\n")
cat("    Accuracy:    ", sprintf("%.4f", accuracy), "\n")
cat("    Weighted F1: ", sprintf("%.4f", weighted_f1_mean), "\n\n")

# Class-wise performance
cat("  Class-wise metrics:\n")
cat(strrep("-", 60), "\n")
for(i in 1:nrow(cm$byClass)) {
  class_name <- rownames(cm$byClass)[i]
  f1 <- cm$byClass[i, "F1"]
  precision <- cm$byClass[i, "Precision"]
  recall <- cm$byClass[i, "Recall"]
  cat(sprintf("  %s:\n", class_name))
  cat(sprintf("    Precision: %.4f | Recall: %.4f | F1: %.4f\n", 
              precision, recall, f1))
}
cat("\n")

# Confusion matrix
cat("  Confusion Matrix:\n")
print(cm$table)
cat("\n")

# ==============================================================================
# SAVE RESULTS
# ==============================================================================

cat("STEP 7: Saving results\n")
cat(strrep("-", 80), "\n")

# Save detailed results
results <- list(
  model = rf_model,
  confusion_matrix = cm,
  accuracy = accuracy,
  weighted_f1 = weighted_f1_mean,
  class_metrics = cm$byClass,
  predictions = data.frame(
    actual = eval_data$SI,
    predicted = eval_preds
  ),
  split_info = list(
    n_train = length(train_valid),
    n_eval = length(eval_valid),
    n_features = ncol(train_data) - 1
  )
)

saveRDS(results, file.path(OUTPUTS_DIR, "rf_ranger_si_results.rds"))

cat("  ✓ Results saved to:", file.path(OUTPUTS_DIR, "rf_ranger_si_results.rds"), "\n\n")

cat(strrep("=", 80), "\n")
cat("ANALYSIS COMPLETE\n")
cat(strrep("=", 80), "\n\n")
