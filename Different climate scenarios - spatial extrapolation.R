```r
library(terra)   # Efficient raster processing
library(fs)      # File path management
library(ranger)  # Random Forest prediction
library(ggplot2) # Data visualization
library(sf)      # Vector data processing
library(viridis) # Scientific color palettes

# ----------------------------
# 2. Path Setting (Only need to modify this section)
# ----------------------------
base_dir <- "D:/"  # Keep original Chinese path for file access

# Automatically generate subpaths
farmland_path <- paste0(base_dir, "Global_Farmland_PFT_2022_0.083deg1.tif")
model_path <- paste0(base_dir, "rf_model_0-30cm.rds")
vars_path <- paste0(base_dir, "selected_vars_0-30cm.rds")
unified_dir <- base_dir

# Verify root directory
if (!dir_exists(base_dir)) {
  stop(paste("Root directory does not exist! Please check: ", base_dir))
}

# ----------------------------
# 3. Load and Verify Farmland Raster
# ----------------------------
farmland <- rast(farmland_path)
if (nlyr(farmland) != 1) stop("Farmland raster must be single-layer!")

# Calculate key information
farmland_count <- sum(values(farmland) == 1, na.rm = TRUE)
total_pixel <- ncell(farmland)
farmland_ratio <- farmland_count / total_pixel * 100
farmland_crs <- crs(farmland)
farmland_ext <- as.character(ext(farmland))

cat("=== Farmland Raster Information ===", "\n")
cat("Projection: ", farmland_crs, "\n")
cat("Resolution: ", res(farmland)[1], "x", res(farmland)[2], "degrees\n")
cat("Extent: ", farmland_ext, "\n")
cat("Farmland pixel count: ", farmland_count, " (Percentage: ", round(farmland_ratio, 2), "%)\n\n")

# Warning for abnormal ratio
if (farmland_ratio < 0.5 || farmland_ratio > 5) {
  warning("⚠️  Abnormal farmland percentage, may not be global data!")
}

# ----------------------------
# 4. Define Unified Predictor Variable List
# ----------------------------
var_files <- list(
  # Soil property variables
  "orgc_con_mean" = paste0(unified_dir, "orgc_con_mean_unified.tif"),
  "clay_con_mean" = paste0(unified_dir, "clay_con_mean_unified.tif"),
  "sand_con_mean" = paste0(unified_dir, "sand_con_mean_unified.tif"),
  "silt_con_mean" = paste0(unified_dir, "silt_con_mean_unified.tif"),
  "pH_con_mean"   = paste0(unified_dir, "pH_con_mean_unified.tif"),
  "TN_con_mean"   = paste0(unified_dir, "TN_con_mean_unified.tif"),
  
  # Current climate variables
  "bio1_con_mean" = paste0(unified_dir, "bio1_con_mean_unified.tif"),
  "bio2_con_mean" = paste0(unified_dir, "bio2_con_mean_unified.tif"),
  "bio3_con_mean" = paste0(unified_dir, "bio3_con_mean_unified.tif"),
  "bio4_con_mean" = paste0(unified_dir, "bio4_con_mean_unified.tif"),
  "bio5_con_mean" = paste0(unified_dir, "bio5_con_mean_unified.tif"),
  "bio6_con_mean" = paste0(unified_dir, "bio6_con_mean_unified.tif"),
  "bio7_con_mean" = paste0(unified_dir, "bio7_con_mean_unified.tif"),
  "bio8_con_mean" = paste0(unified_dir, "bio8_con_mean_unified.tif"),
  "bio9_con_mean" = paste0(unified_dir, "bio9_con_mean_unified.tif"),
  "bio10_con_mean" = paste0(unified_dir, "bio10_con_mean_unified.tif"),
  "bio11_con_mean" = paste0(unified_dir, "bio11_con_mean_unified.tif"),
  "bio12_con_mean" = paste0(unified_dir, "bio12_con_mean_unified.tif"),
  "bio13_con_mean" = paste0(unified_dir, "bio13_con_mean_unified.tif"),
  "bio14_con_mean" = paste0(unified_dir, "bio14_con_mean_unified.tif"),
  "bio15_con_mean" = paste0(unified_dir, "bio15_con_mean_unified.tif"),
  "bio16_con_mean" = paste0(unified_dir, "bio16_con_mean_unified.tif"),
  "bio17_con_mean" = paste0(unified_dir, "bio17_con_mean_unified.tif"),
  "bio18_con_mean" = paste0(unified_dir, "bio18_con_mean_unified.tif"),
  "bio19_con_mean" = paste0(unified_dir, "bio19_con_mean_unified.tif"),
  
  # Future climate change variables
  "Abio1" = paste0(unified_dir, "Abio1_unified.tif"),
  "Abio2" = paste0(unified_dir, "Abio2_unified.tif"),
  "Abio3" = paste0(unified_dir, "Abio3_unified.tif"),
  "Abio4" = paste0(unified_dir, "Abio4_unified.tif"),
  "Abio5" = paste0(unified_dir, "Abio5_unified.tif"),
  "Abio6" = paste0(unified_dir, "Abio6_unified.tif"),
  "Abio7" = paste0(unified_dir, "Abio7_unified.tif"),
  "Abio8" = paste0(unified_dir, "Abio8_unified.tif"),
  "Abio9" = paste0(unified_dir, "Abio9_unified.tif"),
  "Abio10" = paste0(unified_dir, "Abio10_unified.tif"),
  "Abio11" = paste0(unified_dir, "Abio11_unified.tif"),
  "Abio12" = paste0(unified_dir, "Abio12_unified.tif"),
  "Abio13" = paste0(unified_dir, "Abio13_unified.tif"),
  "Abio14" = paste0(unified_dir, "Abio14_unified.tif"),
  "Abio15" = paste0(unified_dir, "Abio15_unified.tif"),
  "Abio16" = paste0(unified_dir, "Abio16_unified.tif"),
  "Abio17" = paste0(unified_dir, "Abio17_unified.tif"),
  "Abio18" = paste0(unified_dir, "Abio18_unified.tif"),
  "Abio19" = paste0(unified_dir, "Abio19_unified.tif"),
  
  # Management practice variables
  "N_fertilizer_con4" = paste0(unified_dir, "N_fertilizer_con4_unified.tif"),
  "P_fertilizer_con_mean1" = paste0(unified_dir, "P_fertilizer_con_mean1_unified.tif"),
  "K_fertilizer_con_mean1" = paste0(unified_dir, "K_fertilizer_con_mean1_unified.tif"),
  "Straw_N_Input_con" = paste0(unified_dir, "Straw_N_Input_con_unified.tif"),
  "Organic_N_Input_con" = paste0(unified_dir, "Organic_N_Input_con_unified.tif"),
  "irrigation_con_mean" = paste0(unified_dir, "irrigation_con_mean_unified.tif"),
  
  # Productivity variables
  "npp_con_mean" = paste0(unified_dir, "npp_con_mean_unified.tif"),
  "GCI_value_con" = paste0(unified_dir, "GCI_value_con_unified.tif")
)

# ----------------------------
# 5. Check Existence of Unified Files
# ----------------------------
missing_files <- Filter(function(x) !file_exists(x), var_files)
if (length(missing_files) > 0) {
  stop(paste("The following files are missing:\n", paste(names(missing_files), collapse = "\n")))
} else {
  cat("✅ All", length(var_files), "unified files exist\n\n")
}

# ----------------------------
# 6. Load Model and Filter Variables (Reduce computation by pre-filtering)
# ----------------------------
rf_model <- readRDS(model_path)
selected_vars <- readRDS(vars_path)

# Keep only variables required by the model
var_files <- var_files[selected_vars]
missing_vars <- setdiff(selected_vars, names(var_files))
if (length(missing_vars) > 0) {
  stop(paste("Model variables missing: ", paste(missing_vars, collapse = ", ")))
}

# ----------------------------
# 7. Load Filtered Predictor Stack and Align
# ----------------------------
rast_list <- lapply(var_files, rast)
predictor_stack <- rast(rast_list)
names(predictor_stack) <- selected_vars

# Force alignment with farmland raster
if (crs(predictor_stack) != crs(farmland) || 
    !identical(res(predictor_stack), res(farmland)) || 
    !identical(ext(predictor_stack), ext(farmland))) {
  
  cat("🔄 Forcing raster alignment...\n")
  predictor_stack <- project(predictor_stack, farmland, method = "bilinear")
  predictor_stack <- resample(predictor_stack, farmland, method = "bilinear")
  cat("✅ Alignment completed\n\n")
}

cat("=== Model Information ===", "\n")
cat("Number of selected variables: ", length(selected_vars), "\n")
cat("Variable name alignment: ", identical(names(predictor_stack), selected_vars), "\n\n")

# ----------------------------
# 8. Calculate Predictions Using Original Code
# ----------------------------
predict_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  pred <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    pred[na_mask] <- predict(rf_model, df[na_mask, ])$predictions
  }
  return(pred)
}

output_path <- paste0(base_dir, "predicted_SOC_change_0-30cm_FARMLAND.tif")
cat("=== Starting Prediction ===", "\n")
cat("Output path: ", output_path, "\n")

pred_raster <- app(
  x = predictor_stack,
  fun = predict_fun,
  filename = output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ Prediction completed! Result path: ", output_path, "\n\n")

# ----------------------------
# 9. Farmland Mask (Prediction Values)
# ----------------------------
pred_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(pred_raster)
)

pred_farmland <- mask(pred_aligned, farmland)
final_pred_path <- paste0(base_dir, "predicted_SOC_change_0-30cm_FARMLAND_FINAL.tif")
writeRaster(
  pred_farmland,
  filename = final_pred_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)

# ----------------------------
# 10. New: Independent Standard Error (SE) Calculation
# ----------------------------
# Simplified SE calculation function (using SD of predictions from each tree)
calculate_se_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  se <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    # Get predictions from each tree (key for SE calculation)
    tree_preds <- predict(rf_model, df[na_mask, ], predict.all = TRUE)$predictions
    # Calculate SD for each row as SE (simplified calculation)
    se[na_mask] <- apply(tree_preds, 1, sd, na.rm = TRUE)
  }
  return(se)
}

# SE output path
se_output_path <- paste0(base_dir, "predicted_SOC_change_0-30cm_FARMLAND_SE.tif")
cat("=== Starting SE Calculation ===", "\n")
cat("SE output path: ", se_output_path, "\n")

# Calculate SE raster
se_raster <- app(
  x = predictor_stack,  # Reuse aligned variable stack
  fun = calculate_se_fun,
  filename = se_output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ SE calculation completed! SE path: ", se_output_path, "\n\n")

# ----------------------------
# 11. Farmland Mask (SE Values)
# ----------------------------
se_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(se_raster)
)

se_farmland <- mask(se_aligned, farmland)
final_se_path <- paste0(base_dir, "predicted_SOC_change_0-30cm_FARMLAND_FINAL_SE.tif")
writeRaster(
  se_farmland,
  filename = final_se_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)








```r
library(terra)   # Efficient raster processing
library(fs)      # File path management
library(ranger)  # Random Forest prediction
library(ggplot2) # Data visualization
library(sf)      # Vector data processing
library(viridis) # Scientific color palettes

# ----------------------------
# 2. Path Setting (Only need to modify this section)
# ----------------------------
base_dir <- "D:/"  # Keep original Chinese path for correct file access

# Automatically generate subpaths
farmland_path <- paste0(base_dir, "Global_Farmland_PFT_2022_0.083deg1.tif")
model_path <- paste0(base_dir, "rf_model_0-30cm.rds")
vars_path <- paste0(base_dir, "selected_vars_0-30cm.rds")
unified_dir <- base_dir

# Verify root directory
if (!dir_exists(base_dir)) {
  stop(paste("Root directory does not exist! Please check: ", base_dir))
}

# ----------------------------
# 3. Load and Verify Farmland Raster
# ----------------------------
farmland <- rast(farmland_path)
if (nlyr(farmland) != 1) stop("Farmland raster must be single-layer!")

# Calculate key information
farmland_count <- sum(values(farmland) == 1, na.rm = TRUE)
total_pixel <- ncell(farmland)
farmland_ratio <- farmland_count / total_pixel * 100
farmland_crs <- crs(farmland)
farmland_ext <- as.character(ext(farmland))

cat("=== Farmland Raster Information ===", "\n")
cat("Projection: ", farmland_crs, "\n")
cat("Resolution: ", res(farmland)[1], "x", res(farmland)[2], "degrees\n")
cat("Extent: ", farmland_ext, "\n")
cat("Farmland pixel count: ", farmland_count, " (Percentage: ", round(farmland_ratio, 2), "%)\n\n")

# Warning for abnormal farmland ratio
if (farmland_ratio < 0.5 || farmland_ratio > 5) {
  warning("⚠️  Abnormal farmland percentage, may not be global data!")
}

# ----------------------------
# 4. Define Unified Predictor Variable List
# ----------------------------
var_files <- list(
  # Soil property variables
  "orgc_con_mean" = paste0(unified_dir, "orgc_con_mean_unified.tif"),
  "clay_con_mean" = paste0(unified_dir, "clay_con_mean_unified.tif"),
  "sand_con_mean" = paste0(unified_dir, "sand_con_mean_unified.tif"),
  "silt_con_mean" = paste0(unified_dir, "silt_con_mean_unified.tif"),
  "pH_con_mean"   = paste0(unified_dir, "pH_con_mean_unified.tif"),
  "TN_con_mean"   = paste0(unified_dir, "TN_con_mean_unified.tif"),
  
  # Current climate variables
  "bio1_con_mean" = paste0(unified_dir, "bio1_con_mean_unified.tif"),
  "bio2_con_mean" = paste0(unified_dir, "bio2_con_mean_unified.tif"),
  "bio3_con_mean" = paste0(unified_dir, "bio3_con_mean_unified.tif"),
  "bio4_con_mean" = paste0(unified_dir, "bio4_con_mean_unified.tif"),
  "bio5_con_mean" = paste0(unified_dir, "bio5_con_mean_unified.tif"),
  "bio6_con_mean" = paste0(unified_dir, "bio6_con_mean_unified.tif"),
  "bio7_con_mean" = paste0(unified_dir, "bio7_con_mean_unified.tif"),
  "bio8_con_mean" = paste0(unified_dir, "bio8_con_mean_unified.tif"),
  "bio9_con_mean" = paste0(unified_dir, "bio9_con_mean_unified.tif"),
  "bio10_con_mean" = paste0(unified_dir, "bio10_con_mean_unified.tif"),
  "bio11_con_mean" = paste0(unified_dir, "bio11_con_mean_unified.tif"),
  "bio12_con_mean" = paste0(unified_dir, "bio12_con_mean_unified.tif"),
  "bio13_con_mean" = paste0(unified_dir, "bio13_con_mean_unified.tif"),
  "bio14_con_mean" = paste0(unified_dir, "bio14_con_mean_unified.tif"),
  "bio15_con_mean" = paste0(unified_dir, "bio15_con_mean_unified.tif"),
  "bio16_con_mean" = paste0(unified_dir, "bio16_con_mean_unified.tif"),
  "bio17_con_mean" = paste0(unified_dir, "bio17_con_mean_unified.tif"),
  "bio18_con_mean" = paste0(unified_dir, "bio18_con_mean_unified.tif"),
  "bio19_con_mean" = paste0(unified_dir, "bio19_con_mean_unified.tif"),
  
  # Future climate change variables (SSP245 scenario)
  "Abio1" = paste0(unified_dir, "Abio1_unified_ssp245.tif"),
  "Abio2" = paste0(unified_dir, "Abio2_unified_ssp245.tif"),
  "Abio3" = paste0(unified_dir, "Abio3_unified_ssp245.tif"),
  "Abio4" = paste0(unified_dir, "Abio4_unified_ssp245.tif"),
  "Abio5" = paste0(unified_dir, "Abio5_unified_ssp245.tif"),
  "Abio6" = paste0(unified_dir, "Abio6_unified_ssp245.tif"),
  "Abio7" = paste0(unified_dir, "Abio7_unified_ssp245.tif"),
  "Abio8" = paste0(unified_dir, "Abio8_unified_ssp245.tif"),
  "Abio9" = paste0(unified_dir, "Abio9_unified_ssp245.tif"),
  "Abio10" = paste0(unified_dir, "Abio10_unified_ssp245.tif"),
  "Abio11" = paste0(unified_dir, "Abio11_unified_ssp245.tif"),
  "Abio12" = paste0(unified_dir, "Abio12_unified_ssp245.tif"),
  "Abio13" = paste0(unified_dir, "Abio13_unified_ssp245.tif"),
  "Abio14" = paste0(unified_dir, "Abio14_unified_ssp245.tif"),
  "Abio15" = paste0(unified_dir, "Abio15_unified_ssp245.tif"),
  "Abio16" = paste0(unified_dir, "Abio16_unified_ssp245.tif"),
  "Abio17" = paste0(unified_dir, "Abio17_unified_ssp245.tif"),
  "Abio18" = paste0(unified_dir, "Abio18_unified_ssp245.tif"),
  "Abio19" = paste0(unified_dir, "Abio19_unified_ssp245.tif"),
  
  # Management practice variables
  "N_fertilizer_con4" = paste0(unified_dir, "N_fertilizer_con4_unified.tif"),
  "P_fertilizer_con_mean1" = paste0(unified_dir, "P_fertilizer_con_mean1_unified.tif"),
  "K_fertilizer_con_mean1" = paste0(unified_dir, "K_fertilizer_con_mean1_unified.tif"),
  "Straw_N_Input_con" = paste0(unified_dir, "Straw_N_Input_con_unified.tif"),
  "Organic_N_Input_con" = paste0(unified_dir, "Organic_N_Input_con_unified.tif"),
  "irrigation_con_mean" = paste0(unified_dir, "irrigation_con_mean_unified.tif"),
  
  # Productivity variables
  "npp_con_mean" = paste0(unified_dir, "npp_con_mean_unified.tif"),
  "GCI_value_con" = paste0(unified_dir, "GCI_value_con_unified.tif")
)

# ----------------------------
# 5. Check Existence of Unified Files
# ----------------------------
missing_files <- Filter(function(x) !file_exists(x), var_files)
if (length(missing_files) > 0) {
  stop(paste("The following files are missing:\n", paste(names(missing_files), collapse = "\n")))
} else {
  cat("✅ All", length(var_files), "unified files exist\n\n")
}

# ----------------------------
# 6. Load Model and Filter Variables (Reduce computation via pre-filtering)
# ----------------------------
rf_model <- readRDS(model_path)
selected_vars <- readRDS(vars_path)

# Keep only variables required by the model
var_files <- var_files[selected_vars]
missing_vars <- setdiff(selected_vars, names(var_files))
if (length(missing_vars) > 0) {
  stop(paste("Model variables missing: ", paste(missing_vars, collapse = ", ")))
}

# ----------------------------
# 7. Load Filtered Predictor Stack and Align
# ----------------------------
rast_list <- lapply(var_files, rast)
predictor_stack <- rast(rast_list)
names(predictor_stack) <- selected_vars

# Force alignment with farmland raster
if (crs(predictor_stack) != crs(farmland) || 
    !identical(res(predictor_stack), res(farmland)) || 
    !identical(ext(predictor_stack), ext(farmland))) {
  
  cat("🔄 Forcing raster alignment...\n")
  predictor_stack <- project(predictor_stack, farmland, method = "bilinear")
  predictor_stack <- resample(predictor_stack, farmland, method = "bilinear")
  cat("✅ Alignment completed\n\n")
}

cat("=== Model Information ===", "\n")
cat("Number of selected variables: ", length(selected_vars), "\n")
cat("Variable name alignment: ", identical(names(predictor_stack), selected_vars), "\n\n")

# ----------------------------
# 8. Calculate Predictions Using Original Logic
# ----------------------------
predict_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  pred <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    pred[na_mask] <- predict(rf_model, df[na_mask, ])$predictions
  }
  return(pred)
}

output_path <- paste0(base_dir, "predicted_SOC_change_ssp245_0-30cm_FARMLAND.tif")
cat("=== Starting Prediction ===", "\n")
cat("Output path: ", output_path, "\n")

pred_raster <- app(
  x = predictor_stack,
  fun = predict_fun,
  filename = output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ Prediction completed! Result path: ", output_path, "\n\n")

# ----------------------------
# 9. Farmland Mask (Prediction Values)
# ----------------------------
pred_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(pred_raster)
)

pred_farmland <- mask(pred_aligned, farmland)
final_pred_path <- paste0(base_dir, "predicted_SOC_change_ssp245_0-30cm_FARMLAND_FINAL.tif")
writeRaster(
  pred_farmland,
  filename = final_pred_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)

# ----------------------------
# 10. New: Independent Standard Error (SE) Calculation
# ----------------------------
# Simplified SE function (using SD of predictions from individual trees)
calculate_se_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  se <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    # Get predictions from each tree (key step for SE calculation)
    tree_preds <- predict(rf_model, df[na_mask, ], predict.all = TRUE)$predictions
    # Calculate row-wise standard deviation as SE (simplified method)
    se[na_mask] <- apply(tree_preds, 1, sd, na.rm = TRUE)
  }
  return(se)
}

# SE output path
se_output_path <- paste0(base_dir, "predicted_SOC_change_ssp245_0-30cm_FARMLAND_SE.tif")
cat("=== Starting SE Calculation ===", "\n")
cat("SE output path: ", se_output_path, "\n")

# Calculate SE raster
se_raster <- app(
  x = predictor_stack,  # Reuse aligned variable stack
  fun = calculate_se_fun,
  filename = se_output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ SE calculation completed! SE path: ", se_output_path, "\n\n")

# ----------------------------
# 11. Farmland Mask (SE Values)
# ----------------------------
se_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(se_raster)
)

se_farmland <- mask(se_aligned, farmland)
final_se_path <- paste0(base_dir, "predicted_SOC_change_ssp245_0-30cm_FARMLAND_FINAL_SE.tif")
writeRaster(
  se_farmland,
  filename = final_se_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)
```





```r
library(terra)   # Efficient raster processing
library(fs)      # File path management
library(ranger)  # Random Forest prediction
library(ggplot2) # Data visualization
library(sf)      # Vector data processing
library(viridis) # Scientific color palettes

# ----------------------------
# 2. Path Setting (Only need to modify this section)
# ----------------------------
base_dir <- "D:/"  # Retain original Chinese path for accurate file access

# Automatically generate subpaths
farmland_path <- paste0(base_dir, "Global_Farmland_PFT_2022_0.083deg1.tif")
model_path <- paste0(base_dir, "rf_model_0-30cm.rds")
vars_path <- paste0(base_dir, "selected_vars_0-30cm.rds")
unified_dir <- base_dir

# Verify root directory existence
if (!dir_exists(base_dir)) {
  stop(paste("Root directory does not exist! Please check: ", base_dir))
}

# ----------------------------
# 3. Load and Validate Farmland Raster
# ----------------------------
farmland <- rast(farmland_path)
if (nlyr(farmland) != 1) stop("Farmland raster must be single-layer!")

# Calculate key raster statistics
farmland_count <- sum(values(farmland) == 1, na.rm = TRUE)
total_pixel <- ncell(farmland)
farmland_ratio <- farmland_count / total_pixel * 100
farmland_crs <- crs(farmland)
farmland_ext <- as.character(ext(farmland))

cat("=== Farmland Raster Information ===", "\n")
cat("Projection: ", farmland_crs, "\n")
cat("Resolution: ", res(farmland)[1], "x", res(farmland)[2], "degrees\n")
cat("Extent: ", farmland_ext, "\n")
cat("Farmland pixel count: ", farmland_count, " (Proportion: ", round(farmland_ratio, 2), "%)\n\n")

# Warning for abnormal farmland proportion
if (farmland_ratio < 0.5 || farmland_ratio > 5) {
  warning("⚠️  Abnormal farmland proportion—may not be global data!")
}

# ----------------------------
# 4. Define Unified Predictor Variable List
# ----------------------------
var_files <- list(
  # Soil property variables
  "orgc_con_mean" = paste0(unified_dir, "orgc_con_mean_unified.tif"),
  "clay_con_mean" = paste0(unified_dir, "clay_con_mean_unified.tif"),
  "sand_con_mean" = paste0(unified_dir, "sand_con_mean_unified.tif"),
  "silt_con_mean" = paste0(unified_dir, "silt_con_mean_unified.tif"),
  "pH_con_mean"   = paste0(unified_dir, "pH_con_mean_unified.tif"),
  "TN_con_mean"   = paste0(unified_dir, "TN_con_mean_unified.tif"),
  
  # Current climate variables (WorldClim BIOCLIM indices)
  "bio1_con_mean" = paste0(unified_dir, "bio1_con_mean_unified.tif"),
  "bio2_con_mean" = paste0(unified_dir, "bio2_con_mean_unified.tif"),
  "bio3_con_mean" = paste0(unified_dir, "bio3_con_mean_unified.tif"),
  "bio4_con_mean" = paste0(unified_dir, "bio4_con_mean_unified.tif"),
  "bio5_con_mean" = paste0(unified_dir, "bio5_con_mean_unified.tif"),
  "bio6_con_mean" = paste0(unified_dir, "bio6_con_mean_unified.tif"),
  "bio7_con_mean" = paste0(unified_dir, "bio7_con_mean_unified.tif"),
  "bio8_con_mean" = paste0(unified_dir, "bio8_con_mean_unified.tif"),
  "bio9_con_mean" = paste0(unified_dir, "bio9_con_mean_unified.tif"),
  "bio10_con_mean" = paste0(unified_dir, "bio10_con_mean_unified.tif"),
  "bio11_con_mean" = paste0(unified_dir, "bio11_con_mean_unified.tif"),
  "bio12_con_mean" = paste0(unified_dir, "bio12_con_mean_unified.tif"),
  "bio13_con_mean" = paste0(unified_dir, "bio13_con_mean_unified.tif"),
  "bio14_con_mean" = paste0(unified_dir, "bio14_con_mean_unified.tif"),
  "bio15_con_mean" = paste0(unified_dir, "bio15_con_mean_unified.tif"),
  "bio16_con_mean" = paste0(unified_dir, "bio16_con_mean_unified.tif"),
  "bio17_con_mean" = paste0(unified_dir, "bio17_con_mean_unified.tif"),
  "bio18_con_mean" = paste0(unified_dir, "bio18_con_mean_unified.tif"),
  "bio19_con_mean" = paste0(unified_dir, "bio19_con_mean_unified.tif"),
  
  # Future climate change variables (SSP370 scenario)
  "Abio1" = paste0(unified_dir, "Abio1_unified_ssp370.tif"),
  "Abio2" = paste0(unified_dir, "Abio2_unified_ssp370.tif"),
  "Abio3" = paste0(unified_dir, "Abio3_unified_ssp370.tif"),
  "Abio4" = paste0(unified_dir, "Abio4_unified_ssp370.tif"),
  "Abio5" = paste0(unified_dir, "Abio5_unified_ssp370.tif"),
  "Abio6" = paste0(unified_dir, "Abio6_unified_ssp370.tif"),
  "Abio7" = paste0(unified_dir, "Abio7_unified_ssp370.tif"),
  "Abio8" = paste0(unified_dir, "Abio8_unified_ssp370.tif"),
  "Abio9" = paste0(unified_dir, "Abio9_unified_ssp370.tif"),
  "Abio10" = paste0(unified_dir, "Abio10_unified_ssp370.tif"),
  "Abio11" = paste0(unified_dir, "Abio11_unified_ssp370.tif"),
  "Abio12" = paste0(unified_dir, "Abio12_unified_ssp370.tif"),
  "Abio13" = paste0(unified_dir, "Abio13_unified_ssp370.tif"),
  "Abio14" = paste0(unified_dir, "Abio14_unified_ssp370.tif"),
  "Abio15" = paste0(unified_dir, "Abio15_unified_ssp370.tif"),
  "Abio16" = paste0(unified_dir, "Abio16_unified_ssp370.tif"),
  "Abio17" = paste0(unified_dir, "Abio17_unified_ssp370.tif"),
  "Abio18" = paste0(unified_dir, "Abio18_unified_ssp370.tif"),
  "Abio19" = paste0(unified_dir, "Abio19_unified_ssp370.tif"),
  
  # Agricultural management variables
  "N_fertilizer_con4" = paste0(unified_dir, "N_fertilizer_con4_unified.tif"),
  "P_fertilizer_con_mean1" = paste0(unified_dir, "P_fertilizer_con_mean1_unified.tif"),
  "K_fertilizer_con_mean1" = paste0(unified_dir, "K_fertilizer_con_mean1_unified.tif"),
  "Straw_N_Input_con" = paste0(unified_dir, "Straw_N_Input_con_unified.tif"),
  "Organic_N_Input_con" = paste0(unified_dir, "Organic_N_Input_con_unified.tif"),
  "irrigation_con_mean" = paste0(unified_dir, "irrigation_con_mean_unified.tif"),
  
  # Productivity variables
  "npp_con_mean" = paste0(unified_dir, "npp_con_mean_unified.tif"),
  "GCI_value_con" = paste0(unified_dir, "GCI_value_con_unified.tif")
)

# ----------------------------
# 5. Check Existence of Unified Files
# ----------------------------
missing_files <- Filter(function(x) !file_exists(x), var_files)
if (length(missing_files) > 0) {
  stop(paste("The following files are missing:\n", paste(names(missing_files), collapse = "\n")))
} else {
  cat("✅ All", length(var_files), "unified files exist\n\n")
}

# ----------------------------
# 6. Load Model and Filter Variables (Reduce computation via pre-filtering)
# ----------------------------
rf_model <- readRDS(model_path)
selected_vars <- readRDS(vars_path)

# Retain only variables required by the model
var_files <- var_files[selected_vars]
missing_vars <- setdiff(selected_vars, names(var_files))
if (length(missing_vars) > 0) {
  stop(paste("Model variables missing: ", paste(missing_vars, collapse = ", ")))
}

# ----------------------------
# 7. Load Filtered Predictor Stack and Align
# ----------------------------
rast_list <- lapply(var_files, rast)
predictor_stack <- rast(rast_list)
names(predictor_stack) <- selected_vars

# Force alignment with farmland raster (projection, resolution, extent)
if (crs(predictor_stack) != crs(farmland) || 
    !identical(res(predictor_stack), res(farmland)) || 
    !identical(ext(predictor_stack), ext(farmland))) {
  
  cat("🔄 Forcing raster alignment...\n")
  predictor_stack <- project(predictor_stack, farmland, method = "bilinear")  # Reproject to farmland CRS
  predictor_stack <- resample(predictor_stack, farmland, method = "bilinear") # Match resolution/extent
  cat("✅ Alignment completed\n\n")
}

cat("=== Model Information ===", "\n")
cat("Number of selected variables: ", length(selected_vars), "\n")
cat("Variable name alignment: ", identical(names(predictor_stack), selected_vars), "\n\n")

# ----------------------------
# 8. Calculate Predictions Using Original Logic
# ----------------------------
predict_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)  # Identify rows with no missing values
  pred <- rep(NA_real_, nrow(df))  # Initialize prediction vector with NA
  
  if (sum(na_mask) > 0) {
    # Predict only for rows with complete data
    pred[na_mask] <- predict(rf_model, df[na_mask, ])$predictions
  }
  return(pred)
}

# Define output path for raw predictions
output_path <- paste0(base_dir, "predicted_SOC_change_ssp370_0-30cm_FARMLAND.tif")
cat("=== Starting Prediction ===", "\n")
cat("Output path: ", output_path, "\n")

# Run prediction and write to file
pred_raster <- app(
  x = predictor_stack,
  fun = predict_fun,
  filename = output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",  # 32-bit floating point for precision
    progress = TRUE,     # Show progress bar
    memfrac = 0.7,       # Use 70% of available memory
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")  # Optimize GDAL settings
  )
)

cat("✅ Prediction completed! Result path: ", output_path, "\n\n")

# ----------------------------
# 9. Apply Farmland Mask to Predictions
# ----------------------------
# Align prediction raster with farmland raster (redundant check but safe)
pred_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(pred_raster)
)

# Mask: retain only predictions for farmland pixels (value = 1)
pred_farmland <- mask(pred_aligned, farmland)
final_pred_path <- paste0(base_dir, "predicted_SOC_change_ssp370_0-30cm_FARMLAND_FINAL.tif")
writeRaster(
  pred_farmland,
  filename = final_pred_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")  # Compress to save space
)

# ----------------------------
# 10. New: Independent Standard Error (SE) Calculation
# ----------------------------
# Simplified SE function: uses SD of predictions from individual Random Forest trees
calculate_se_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  se <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    # Get predictions from every tree in the Random Forest (key for SE)
    tree_preds <- predict(rf_model, df[na_mask, ], predict.all = TRUE)$predictions
    # Calculate row-wise standard deviation as SE (measure of prediction uncertainty)
    se[na_mask] <- apply(tree_preds, 1, sd, na.rm = TRUE)
  }
  return(se)
}

# Define SE output path
se_output_path <- paste0(base_dir, "predicted_SOC_change_ssp370_0-30cm_FARMLAND_SE.tif")
cat("=== Starting SE Calculation ===", "\n")
cat("SE output path: ", se_output_path, "\n")

# Calculate SE raster and write to file
se_raster <- app(
  x = predictor_stack,  # Reuse aligned predictor stack (no need to reload)
  fun = calculate_se_fun,
  filename = se_output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ SE calculation completed! SE path: ", se_output_path, "\n\n")

# ----------------------------
# 11. Apply Farmland Mask to SE Values
# ----------------------------
# Align SE raster with farmland raster
se_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(se_raster)
)

# Mask SE to farmland pixels
se_farmland <- mask(se_aligned, farmland)
final_se_path <- paste0(base_dir, "predicted_SOC_change_ssp370_0-30cm_FARMLAND_FINAL_SE.tif")
writeRaster(
  se_farmland,
  filename = final_se_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)
```







```r
library(terra)   # Efficient raster processing
library(fs)      # File path management
library(ranger)  # Random Forest prediction
library(ggplot2) # Data visualization
library(sf)      # Vector data processing
library(viridis) # Scientific color palettes

# ----------------------------
# 2. Path Setting (Only need to modify this section)
# ----------------------------
base_dir <- "D:/"

# Automatically generate subpaths
farmland_path <- paste0(base_dir, "Global_Farmland_PFT_2022_0.083deg1.tif")
model_path <- paste0(base_dir, "rf_model_SIC_0-30cm.rds")
vars_path <- paste0(base_dir, "selected_vars_SIC_0-30cm.rds")
unified_dir <- base_dir

# Verify root directory
if (!dir_exists(base_dir)) {
  stop(paste("Root directory does not exist! Please check: ", base_dir))
}

# ----------------------------
# 3. Load and Verify Farmland Raster
# ----------------------------
farmland <- rast(farmland_path)
if (nlyr(farmland) != 1) stop("Farmland raster must be single-layer!")

# Calculate key information
farmland_count <- sum(values(farmland) == 1, na.rm = TRUE)
total_pixel <- ncell(farmland)
farmland_ratio <- farmland_count / total_pixel * 100
farmland_crs <- crs(farmland)
farmland_ext <- as.character(ext(farmland))

cat("=== Farmland Raster Information ===", "\n")
cat("Projection: ", farmland_crs, "\n")
cat("Resolution: ", res(farmland)[1], "x", res(farmland)[2], "degrees\n")
cat("Extent: ", farmland_ext, "\n")
cat("Farmland pixel count: ", farmland_count, " (Percentage: ", round(farmland_ratio, 2), "%)\n\n")

# Abnormal ratio warning
if (farmland_ratio < 0.5 || farmland_ratio > 5) {
  warning("⚠️  Abnormal farmland percentage, may not be global data!")
}

# ----------------------------
# 4. Define Unified Predictor Variable List
# ----------------------------
var_files <- list(
  # Soil property variables
  "orgc_con_mean" = paste0(unified_dir, "orgc_con_mean_unified.tif"),
  "clay_con_mean" = paste0(unified_dir, "clay_con_mean_unified.tif"),
  "sand_con_mean" = paste0(unified_dir, "sand_con_mean_unified.tif"),
  "silt_con_mean" = paste0(unified_dir, "silt_con_mean_unified.tif"),
  "pH_con_mean"   = paste0(unified_dir, "pH_con_mean_unified.tif"),
  "TN_con_mean"   = paste0(unified_dir, "TN_con_mean_unified.tif"),
  "totc_con_mean" = paste0(unified_dir, "totc_con_mean_unified.tif"),
  "SIC_combined_con_mean" = paste0(unified_dir, "SIC_combined_con_mean_unified.tif"),
  # Current climate variables
  "bio1_con_mean" = paste0(unified_dir, "bio1_con_mean_unified.tif"),
  "bio2_con_mean" = paste0(unified_dir, "bio2_con_mean_unified.tif"),
  "bio3_con_mean" = paste0(unified_dir, "bio3_con_mean_unified.tif"),
  "bio4_con_mean" = paste0(unified_dir, "bio4_con_mean_unified.tif"),
  "bio5_con_mean" = paste0(unified_dir, "bio5_con_mean_unified.tif"),
  "bio6_con_mean" = paste0(unified_dir, "bio6_con_mean_unified.tif"),
  "bio7_con_mean" = paste0(unified_dir, "bio7_con_mean_unified.tif"),
  "bio8_con_mean" = paste0(unified_dir, "bio8_con_mean_unified.tif"),
  "bio9_con_mean" = paste0(unified_dir, "bio9_con_mean_unified.tif"),
  "bio10_con_mean" = paste0(unified_dir, "bio10_con_mean_unified.tif"),
  "bio11_con_mean" = paste0(unified_dir, "bio11_con_mean_unified.tif"),
  "bio12_con_mean" = paste0(unified_dir, "bio12_con_mean_unified.tif"),
  "bio13_con_mean" = paste0(unified_dir, "bio13_con_mean_unified.tif"),
  "bio14_con_mean" = paste0(unified_dir, "bio14_con_mean_unified.tif"),
  "bio15_con_mean" = paste0(unified_dir, "bio15_con_mean_unified.tif"),
  "bio16_con_mean" = paste0(unified_dir, "bio16_con_mean_unified.tif"),
  "bio17_con_mean" = paste0(unified_dir, "bio17_con_mean_unified.tif"),
  "bio18_con_mean" = paste0(unified_dir, "bio18_con_mean_unified.tif"),
  "bio19_con_mean" = paste0(unified_dir, "bio19_con_mean_unified.tif"),
  
  # Future climate change variables
  "Abio1" = paste0(unified_dir, "Abio1_unified_ssp245.tif"),
  "Abio2" = paste0(unified_dir, "Abio2_unified_ssp245.tif"),
  "Abio3" = paste0(unified_dir, "Abio3_unified_ssp245.tif"),
  "Abio4" = paste0(unified_dir, "Abio4_unified_ssp245.tif"),
  "Abio5" = paste0(unified_dir, "Abio5_unified_ssp245.tif"),
  "Abio6" = paste0(unified_dir, "Abio6_unified_ssp245.tif"),
  "Abio7" = paste0(unified_dir, "Abio7_unified_ssp245.tif"),
  "Abio8" = paste0(unified_dir, "Abio8_unified_ssp245.tif"),
  "Abio9" = paste0(unified_dir, "Abio9_unified_ssp245.tif"),
  "Abio10" = paste0(unified_dir, "Abio10_unified_ssp245.tif"),
  "Abio11" = paste0(unified_dir, "Abio11_unified_ssp245.tif"),
  "Abio12" = paste0(unified_dir, "Abio12_unified_ssp245.tif"),
  "Abio13" = paste0(unified_dir, "Abio13_unified_ssp245.tif"),
  "Abio14" = paste0(unified_dir, "Abio14_unified_ssp245.tif"),
  "Abio15" = paste0(unified_dir, "Abio15_unified_ssp245.tif"),
  "Abio16" = paste0(unified_dir, "Abio16_unified_ssp245.tif"),
  "Abio17" = paste0(unified_dir, "Abio17_unified_ssp245.tif"),
  "Abio18" = paste0(unified_dir, "Abio18_unified_ssp245.tif"),
  "Abio19" = paste0(unified_dir, "Abio19_unified_ssp245.tif"),
  
  # Management practice variables
  "N_fertilizer_con4" = paste0(unified_dir, "N_fertilizer_con4_unified.tif"),
  "P_fertilizer_con_mean1" = paste0(unified_dir, "P_fertilizer_con_mean1_unified.tif"),
  "K_fertilizer_con_mean1" = paste0(unified_dir, "K_fertilizer_con_mean1_unified.tif"),
  "Straw_N_Input_con" = paste0(unified_dir, "Straw_N_Input_con_unified.tif"),
  "Organic_N_Input_con" = paste0(unified_dir, "Organic_N_Input_con_unified.tif"),
  "irrigation_con_mean" = paste0(unified_dir, "irrigation_con_mean_unified.tif"),
  
  # Productivity variables
  "npp_con_mean" = paste0(unified_dir, "npp_con_mean_unified.tif"),
  "GCI_value_con" = paste0(unified_dir, "GCI_value_con_unified.tif")
)

# ----------------------------
# 5. Check Existence of Unified Files
# ----------------------------
missing_files <- Filter(function(x) !file_exists(x), var_files)
if (length(missing_files) > 0) {
  stop(paste("The following files are missing:\n", paste(names(missing_files), collapse = "\n")))
} else {
  cat("✅ All", length(var_files), "unified files exist\n\n")
}

# ----------------------------
# 6. Load Model and Filter Variables (Reduce computation by pre-filtering)
# ----------------------------
rf_model <- readRDS(model_path)
selected_vars <- readRDS(vars_path)

# Keep only variables required by the model
var_files <- var_files[selected_vars]
missing_vars <- setdiff(selected_vars, names(var_files))
if (length(missing_vars) > 0) {
  stop(paste("Model variables missing: ", paste(missing_vars, collapse = ", ")))
}

# ----------------------------
# 7. Load Filtered Predictor Stack and Align
# ----------------------------
rast_list <- lapply(var_files, rast)
predictor_stack <- rast(rast_list)
names(predictor_stack) <- selected_vars

# Force alignment with farmland raster
if (crs(predictor_stack) != crs(farmland) || 
    !identical(res(predictor_stack), res(farmland)) || 
    !identical(ext(predictor_stack), ext(farmland))) {
  
  cat("🔄 Forcing raster alignment...\n")
  predictor_stack <- project(predictor_stack, farmland, method = "bilinear")
  predictor_stack <- resample(predictor_stack, farmland, method = "bilinear")
  cat("✅ Alignment completed\n\n")
}

cat("=== Model Information ===", "\n")
cat("Number of selected variables: ", length(selected_vars), "\n")
cat("Variable name alignment: ", identical(names(predictor_stack), selected_vars), "\n\n")

# ----------------------------
# 8. Calculate Predictions Using Original Code
# ----------------------------
predict_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  pred <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    pred[na_mask] <- predict(rf_model, df[na_mask, ])$predictions
  }
  return(pred)
}

output_path <- paste0(base_dir, "predicted_SIC_change_ssp245_0-30cm_FARMLAND.tif")
cat("=== Starting Prediction ===", "\n")
cat("Output path: ", output_path, "\n")

pred_raster <- app(
  x = predictor_stack,
  fun = predict_fun,
  filename = output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ Prediction completed! Result path: ", output_path, "\n\n")

# ----------------------------
# 9. Farmland Mask (Prediction Values)
# ----------------------------
pred_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(pred_raster)
)

pred_farmland <- mask(pred_aligned, farmland)
final_pred_path <- paste0(base_dir, "predicted_SIC_change_ssp245_0-30cm_FARMLAND_FINAL.tif")
writeRaster(
  pred_farmland,
  filename = final_pred_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)

# ----------------------------
# 10. New: Independent Standard Error (SE) Calculation
# ----------------------------
# Simplified SE calculation function (using SD of predictions from each tree)
calculate_se_fun <- function(x) {
  df <- as.data.frame(x)
  colnames(df) <- selected_vars
  na_mask <- complete.cases(df)
  se <- rep(NA_real_, nrow(df))
  
  if (sum(na_mask) > 0) {
    # Get predictions from each tree (key for SE calculation)
    tree_preds <- predict(rf_model, df[na_mask, ], predict.all = TRUE)$predictions
    # Calculate SD for each row as SE (simplified calculation)
    se[na_mask] <- apply(tree_preds, 1, sd, na.rm = TRUE)
  }
  return(se)
}

# SE output path
se_output_path <- paste0(base_dir, "predicted_SIC_change_ssp245_0-30cm_FARMLAND_SE.tif")
cat("=== Starting SE Calculation ===", "\n")
cat("SE output path: ", se_output_path, "\n")

# Calculate SE raster
se_raster <- app(
  x = predictor_stack,  # Reuse aligned variable stack
  fun = calculate_se_fun,
  filename = se_output_path,
  overwrite = TRUE,
  wopt = list(
    datatype = "FLT4S",
    progress = TRUE,
    memfrac = 0.7,
    gdal = c("COMPRESS=LZW", "NUM_THREADS=4", "BIGTIFF=IF_NEEDED")
  )
)

cat("✅ SE calculation completed! SE path: ", se_output_path, "\n\n")

# ----------------------------
# 11. Farmland Mask (SE Values)
# ----------------------------
se_aligned <- rast(
  nrows = nrow(farmland),
  ncols = ncol(farmland),
  extent = ext(farmland),
  crs = crs(farmland),
  vals = values(se_raster)
)

se_farmland <- mask(se_aligned, farmland)
final_se_path <- paste0(base_dir, "predicted_SIC_change_ssp245_0-30cm_FARMLAND_FINAL_SE.tif")
writeRaster(
  se_farmland,
  filename = final_se_path,
  overwrite = TRUE,
  gdal = c("COMPRESS=LZW", "NUM_THREADS=4")
)

# ----------------------------
# 12. Result Statistics and Validation
# ----------------------------
# Prediction value statistics
soc_min <- global(pred_farmland, min, na.rm = TRUE)[[1]]
soc_mean <- round(global(pred_farmland, mean, na.rm = TRUE)[[1]], 4)
soc_max <- global(pred_farmland, max, na.rm = TRUE)[[1]]
soc_count <- global(pred_farmland, "notNA", na.rm = TRUE)[[1]]
match_ratio <- round(soc_count / farmland_count * 100, 2)

# SE statistics
se_min <- global(se_farmland, min, na.rm = TRUE)[[1]]
se_mean <- round(global(se_farmland, mean, na.rm = TRUE)[[1]], 4)
se_max <- global(se_farmland, max, na.rm = TRUE)[[1]]
se_count <- global(se_farmland, "notNA", na.rm = TRUE)[[1]]

cat("=== Final Result Statistics ===", "\n")
cat("【Prediction Values】\n")
cat("1. SOC change range: ", soc_min, "~", soc_max, "\n")
cat("2. Mean value: ", soc_mean, "\n")
cat("3. Valid pixel count: ", soc_count, " (Match rate: ", match_ratio, "%)\n")
cat("4. Result path: ", final_pred_path, "\n\n")

cat("【Standard Error (SE)】\n")
cat("1. SE range: ", se_min, "~", se_max, "\n")
cat("2. Mean SE: ", se_mean, "\n")
cat("3. Valid pixel count: ", se_count, "\n")
cat("4. SE result path: ", final_se_path, "\n\n")

if (match_ratio < 80) {
  warning("⚠️  Match rate < 80%, please check alignment steps!")
}

#####################################################
library(terra)
library(ggplot2)
library(sf)
library(maps)
library(dplyr)  # New: Load dplyr package for the mutate() function

# Load raster data
farmland_base <- terra::rast("predicted_SIC_change_ssp245_0-30cm_FARMLAND_FINAL.tif")
farmland_base
# Convert SpatRaster to data frame
farmland_df <- as.data.frame(farmland_base, xy = TRUE)
names(farmland_df)[3] <- "LRR"  # Explicitly name the column as LRR

# Use mutate() to add percentage change column (depends on dplyr)
farmland_df <- farmland_df %>%
  mutate(percent_change = (exp(LRR) - 1) * 30)  # Convert LRR to percentage: (exp(LRR)-1)*100

# Calculate global mean (exclude NA values, based on percentage data)
global_mean_percent <- mean(farmland_df$percent_change, na.rm = TRUE)
cat("Global mean of SOC change percentage:", round(global_mean_percent, 2), "%\n")  # Print mean to console

# Get world map data (exclude Antarctica)
world_map <- map_data("world")
world_map <- subset(world_map, region != "Antarctica")

# Plot the map
ggplot() +
  # Add raster data (filled with percentage change values)
  geom_tile(data = farmland_df, aes(x = x, y = y, fill = percent_change)) +
  # Add world boundaries (thin gray lines, no fill)
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    fill = NA,
    alpha = 0.3, # New: Set transparency
    color = "gray",
    linewidth = 0.1
  ) +
  # Set color gradient (adapt to the range of LRR-converted percentages: adjust based on your data min/max)
  scale_fill_gradientn(
    colours = c(
      "#67001f", "#b2182b", "#d6604d", "#f4a582",  # Dark red to light red (strong negative to weak negative)
      "#fddbc7", "#ffffcc",                           # Transition colors near zero value
      "#d1e5f0", "#92c5de", "#4393c3", "#2166ac",    # Light blue to dark blue (weak positive to strong positive)
      "#053061"
    ),
    name = "Change (%)",  # Legend name
    limits = c(-100, 100),  # Color range limits
    oob = scales::squish  # Optional: Compress values beyond limits to boundaries (avoid uncolored extreme values)
  ) +
  # Plot title (includes global mean)
  labs(title = paste0("SSP126 (SIC 0-30 cm)\nMean= ", round(global_mean_percent, 2), "%")) +
  # Equal-scale coordinates (ensure map is not stretched)
  coord_fixed() +
  # Theme settings (clean with no redundant elements)
  theme_bw() +
  theme(
    panel.grid = element_blank(),    # Remove grid lines
    panel.border = element_blank(),  # Remove panel border
    axis.line = element_blank(),     # Remove axis lines
    axis.text = element_blank(),     # Remove axis text
    axis.ticks = element_blank(),    # Remove axis ticks
    axis.title = element_blank(),    # New: Remove X/Y axis labels (e.g., "Longitude"/"Latitude")
    plot.title = element_text(hjust = 0.5, size = 12),  # Center title and adjust size
    legend.title = element_text(size = 10),  # Adjust legend title size
    legend.key.height = unit(1.0, "cm")     # Set legend height
  )





#####################################################
library(terra)
library(ggplot2)
library(sf)
library(maps)
library(dplyr)  # New: Load dplyr package for the mutate() function

# Load raster data
farmland_base <- terra::rast("predicted_SIC_change_ssp245_0-30cm_FARMLAND_FINAL_SE.tif")

# Convert SpatRaster to data frame
farmland_df <- as.data.frame(farmland_base, xy = TRUE)
names(farmland_df)[3] <- "LRR"  # Explicitly name the column as LRR

# Use mutate() to add percentage change column (depends on dplyr)
farmland_df <- farmland_df %>%
  mutate(percent_change = (exp(LRR) - 1) * 15)  # Convert LRR to percentage: (exp(LRR)-1)*100

# Calculate global mean (exclude NA values, based on percentage data)
global_mean_percent <- mean(farmland_df$percent_change, na.rm = TRUE)
cat("Global mean of SOC change percentage:", round(global_mean_percent, 2), "%\n")  # Print mean to console

# Get world map data (exclude Antarctica)
world_map <- map_data("world")
world_map <- subset(world_map, region != "Antarctica")

# Plot the map
ggplot() +
  # Add raster data (filled with percentage change values)
  geom_tile(data = farmland_df, aes(x = x, y = y, fill = percent_change)) +
  # Add world boundaries (thin gray lines, no fill)
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group),
    fill = NA,
    alpha = 0.3, # New: Set transparency
    color = "gray",
    linewidth = 0.1
  ) +
  # Set color gradient (adapt to the range of LRR-converted percentages: adjust based on your data min/max)
  scale_fill_gradientn(
    colours = c(   "white" ,                     # Transition color near zero value
                   "#d1e5f0", "#92c5de", "#4393c3", "#2166ac",    # Light blue to dark blue (weak positive to strong positive)
                   "#053061"
    ),
    name = "Uncertainty (%)",  # Legend name
    limits = c(0, 100),  # Color range limits
    oob = scales::squish  # Optional: Compress values beyond limits to boundaries (avoid uncolored extreme values)
  ) +
  # Plot title 
  labs(title = paste0("SSP126 (SIC 0-30 cm)")) +
  # Equal-scale coordinates (ensure map is not stretched)
  coord_fixed() +
  # Theme settings (clean with no redundant elements)
  theme_bw() +
  theme(
    panel.grid = element_blank(),    # Remove grid lines
    panel.border = element_blank(),  # Remove panel border
    axis.line = element_blank(),     # Remove axis lines
    axis.text = element_blank(),     # Remove axis text
    axis.ticks = element_blank(),    # Remove axis ticks
    axis.title = element_blank(),    # New: Remove X/Y axis labels (e.g., "Longitude"/"Latitude")
    plot.title = element_text(hjust = 0.5, size = 12),  # Center title and adjust size
    legend.title = element_text(size = 10),  # Adjust legend title size
    legend.key.height = unit(1.0, "cm")     # Set legend height
  )





