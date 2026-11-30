#!/usr/bin/env Rscript
# ==============================================================================
# RANDOM FOREST MODELS FOR SI (CATEGORICAL) AND O_THICK (REGRESSION)
# ==============================================================================

library(terra)
library(sf)
library(ranger)
library(caret)

PROJECT_DIR <- "/media/nped/wv/spodic_gcp"

# ==============================================================================
# LOAD DATA AND COVARIATES
# ==============================================================================

cat("Loading training data...\n")
pts <- vect(file.path(PROJECT_DIR, "data", "train.shp"))
pts_df <- as.data.frame(pts, geom = "XY")

cat("Loading covariates...\n")
covs <- rast(file.path(PROJECT_DIR, "cov", "tiles", "cov.vrt"))

# Extract covariate values at point locations
cat("Extracting covariate values...\n")
cov_values <- terra::extract(covs, pts, ID = FALSE)

# Combine with point data
data_full <- cbind(pts_df, cov_values)

# Remove rows with NA in covariates
data_clean <- data_full[complete.cases(cov_values), ]

cat("Dataset size:", nrow(data_clean), "samples\n")
cat("Number of covariates:", ncol(cov_values), "\n\n")

# ==============================================================================
# CREATE OUTPUT DIRECTORIES
# ==============================================================================

OUTPUT_DIR <- file.path(PROJECT_DIR, "outputs", "rf_final")
MAPS_DIR <- file.path(PROJECT_DIR, "maps", "rf_final")

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MAPS_DIR, recursive = TRUE, showWarnings = FALSE)

cat("Output directory:", OUTPUT_DIR, "\n")
cat("Maps directory:", MAPS_DIR, "\n\n")

# ==============================================================================
# MODEL 1: SI AS CATEGORICAL VARIABLE (5-CLASS CLASSIFICATION)
# ==============================================================================

cat("Training Random Forest: SI as 5-class categorical\n")
cat(strrep("=", 60), "\n")

# Prepare data - SI as factor with 5 classes
si_data <- data_clean[!is.na(data_clean$SI), ]
si_features <- si_data[, names(cov_values)]
si_data$SI_factor <- factor(si_data$SI, levels = c(0, 0.5, 1, 1.5, 2))

# Train RF classification
set.seed(123)
rf_si_cat <- ranger(
  x = si_features,
  y = si_data$SI_factor,
  num.trees = 500,
  mtry = floor(sqrt(ncol(si_features))),
  min.node.size = 5,
  importance = 'impurity',
  seed = 123,
  probability = FALSE,
  classification = TRUE
)

# Get OOB predictions
si_cat_pred <- rf_si_cat$predictions
si_cat_actual <- si_data$SI_factor

# Calculate metrics
si_cat_accuracy <- sum(si_cat_pred == si_cat_actual) / length(si_cat_actual)
si_cat_oob_error <- 1 - si_cat_accuracy

# Confusion matrix
si_cat_cm <- confusionMatrix(si_cat_pred, si_cat_actual)

# Weighted F1 score
si_cat_f1_weighted <- si_cat_cm$byClass[, "F1"]
si_cat_f1_weighted[is.na(si_cat_f1_weighted)] <- 0
class_frequencies <- table(si_cat_actual) / length(si_cat_actual)
si_cat_f1 <- sum(si_cat_f1_weighted * class_frequencies)

cat("\nSI Categorical Results (OOB):\n")
cat("  Accuracy:", round(si_cat_accuracy, 3), "\n")
cat("  Weighted F1:", round(si_cat_f1, 3), "\n")
cat("  OOB Error:", round(si_cat_oob_error, 3), "\n\n")

cat("Confusion Matrix:\n")
print(si_cat_cm$table)
cat("\n")

# ==============================================================================
# MODEL 2: O_THICK REGRESSION (LOG1P TRANSFORMED)
# ==============================================================================

cat("Training Random Forest: O_thick regression\n")
cat(strrep("=", 60), "\n")

# Concordance correlation coefficient helper function
calc_ccc <- function(pred, actual) {
  mean_pred <- mean(pred)
  mean_actual <- mean(actual)
  sd_pred <- sd(pred)
  sd_actual <- sd(actual)
  r <- cor(pred, actual)
  ccc <- (2 * r * sd_pred * sd_actual) / 
    (sd_pred^2 + sd_actual^2 + (mean_pred - mean_actual)^2)
  return(ccc)
}

# Prepare O_thick data with log1p transformation
othick_data <- data_clean[!is.na(data_clean$O_thick), ]
othick_features <- othick_data[, names(cov_values)]
othick_target_log <- log1p(othick_data$O_thick)  # log1p transform

# Train RF
set.seed(123)
rf_othick <- ranger(
  x = othick_features,
  y = othick_target_log,
  num.trees = 500,
  mtry = floor(sqrt(ncol(othick_features))),
  min.node.size = 5,
  importance = 'impurity',
  seed = 123,
  oob.error = TRUE
)

# Get OOB predictions and back-transform
othick_pred_log <- rf_othick$predictions
othick_pred_cm <- expm1(othick_pred_log)  # Back-transform to original scale
othick_actual_cm <- othick_data$O_thick

# Calculate metrics in original cm scale
othick_rmse <- sqrt(mean((othick_pred_cm - othick_actual_cm)^2))
othick_mae <- mean(abs(othick_pred_cm - othick_actual_cm))

# R² in original scale
ss_res <- sum((othick_actual_cm - othick_pred_cm)^2)
ss_tot <- sum((othick_actual_cm - mean(othick_actual_cm))^2)
othick_r2 <- 1 - (ss_res / ss_tot)

# CCC in original scale
othick_ccc_val <- calc_ccc(othick_pred_cm, othick_actual_cm)

# OOB R² on log scale
othick_r2_log <- rf_othick$r.squared

cat("\nO_thick Results (OOB, back-transformed to cm):\n")
cat("  RMSE:", round(othick_rmse, 2), "cm\n")
cat("  MAE:", round(othick_mae, 2), "cm\n")
cat("  R²:", round(othick_r2, 3), "\n")
cat("  CCC:", round(othick_ccc_val, 3), "\n")
cat("  OOB R² (log scale):", round(othick_r2_log, 3), "\n\n")

# ==============================================================================
# SAVE MODELS AND RESULTS
# ==============================================================================

cat("\nSaving models and results...\n")

# Save individual models
saveRDS(rf_si_cat, file.path(OUTPUT_DIR, "rf_si_categorical.rds"))
saveRDS(rf_othick, file.path(OUTPUT_DIR, "rf_othick_regression.rds"))

# Save performance metrics
results <- list(
  SI_categorical = list(
    accuracy = si_cat_accuracy,
    weighted_f1 = si_cat_f1,
    oob_error = si_cat_oob_error,
    confusion_matrix = si_cat_cm,
    predictions = si_cat_pred,
    actual = si_cat_actual,
    class_distribution = table(si_cat_actual)
  ),
  O_thick = list(
    rmse = othick_rmse,
    mae = othick_mae,
    r2 = othick_r2,
    ccc = othick_ccc_val,
    r2_log = othick_r2_log,
    predictions_cm = othick_pred_cm,
    predictions_log = othick_pred_log,
    actual = othick_actual_cm
  )
)

saveRDS(results, file.path(OUTPUT_DIR, "rf_performance_metrics.rds"))

# Save feature importance
si_importance <- data.frame(
  feature = names(si_features),
  importance = rf_si_cat$variable.importance
)
si_importance <- si_importance[order(-si_importance$importance), ]
write.csv(si_importance, file.path(OUTPUT_DIR, "si_feature_importance.csv"), row.names = FALSE)

othick_importance <- data.frame(
  feature = names(othick_features),
  importance = rf_othick$variable.importance
)
othick_importance <- othick_importance[order(-othick_importance$importance), ]
write.csv(othick_importance, file.path(OUTPUT_DIR, "othick_feature_importance.csv"), row.names = FALSE)

cat("Models saved to:", OUTPUT_DIR, "\n")
cat("  - rf_si_categorical.rds\n")
cat("  - rf_othick_regression.rds\n")
cat("  - rf_performance_metrics.rds\n")
cat("  - si_feature_importance.csv\n")
cat("  - othick_feature_importance.csv\n\n")

# ==============================================================================
# RENDER MAPS
# ==============================================================================

cat("Rendering prediction maps...\n")
cat(strrep("=", 60), "\n")

# Prepare covariate names for prediction
cov_names <- names(cov_values)

# SI Categorical Map
cat("\nPredicting SI map...\n")
si_map <- predict(covs, rf_si_cat, fun = function(model, newdata) {
  # Ensure column names match
  colnames(newdata) <- cov_names
  # Get class predictions
  preds <- predict(model, newdata, num.threads = 50)$predictions
  # Convert factor to numeric codes (0, 0.5, 1, 1.5, 2)
  as.numeric(as.character(preds))
})
names(si_map) <- "SI_predicted"

si_map_file <- file.path(MAPS_DIR, "si_categorical_rf.tif")
writeRaster(si_map, si_map_file, overwrite = TRUE, datatype = "FLT4S")
cat("SI map saved to:", si_map_file, "\n")

# O_thick Regression Map
cat("\nPredicting O_thick map...\n")
othick_map <- predict(covs, rf_othick, fun = function(model, newdata) {
  # Ensure column names match
  colnames(newdata) <- cov_names
  # Get log predictions
  preds_log <- predict(model, newdata, num.threads = 50)$predictions
  # Back-transform to cm scale
  expm1(preds_log)
})
names(othick_map) <- "O_thick_cm"

othick_map_file <- file.path(MAPS_DIR, "othick_regression_rf.tif")
writeRaster(othick_map, othick_map_file, overwrite = TRUE, datatype = "FLT4S")
cat("O_thick map saved to:", othick_map_file, "\n")

cat("\nMaps saved to:", MAPS_DIR, "\n")
cat("  - si_categorical_rf.tif\n")
cat("  - othick_regression_rf.tif\n")

cat("\n")
cat(strrep("=", 60), "\n")
cat("COMPLETE!\n")
cat(strrep("=", 60), "\n")