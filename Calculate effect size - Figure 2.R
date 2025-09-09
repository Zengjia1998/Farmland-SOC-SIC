###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################Inorganic Carbon - Cropland

# Load required libraries 
library(data.table)
library(metafor)
library(readxl)

# Read dataset (uncomment to execute)
#d0 <- read_excel('data4.xlsx', sheet = 1)

# Filter data: select 0-30cm soil depth
d1 <- subset(d0, depth_tre == "0-30cm")###Additional filter (optional): irrigation_con_mean == "0" & 
d1 <- as.data.table(d1)

# Define treatment group information (precipitation change rates)
d01.treat <- data.table(
  treatment = c("40", "30", "20", "10", "0", "-40", "-30", "-20", "-10"),
  desc = c("40%", "30%", "20%", "10%",  "0%", "-40%", "-30%", "-20%", "-10%")
)

# Initialize list to store results
out2 = list()

# Convert study ID to factor for random-effects modeling
d1$ID <- as.factor(d1$ID)

# Iterate over specific precipitation change rates (exclude "ALL" if present)
for(i in d01.treat$treatment) {
  # Mixed-effects meta-analysis for each precipitation change rate
  r_n2O <- rma.mv(
    yi = SIC_combined_SIC_combined_yi,  # Effect size (SIC change)
    vi = SIC_combined_SIC_combined_vi,  # Variance of effect size
    data = d1[change_rate == i,],       # Filter data by current treatment
    random = list(~ 1|ID),              # Random effect: study ID
    method = "REML",                    # Estimation method: Restricted Maximum Likelihood
    sparse = TRUE                       # Use sparse matrix for efficiency
  )
  
  # Extract and store results in data.table format
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),  # Convert log(OR) to percentage change
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100),  # Lower 95% CI (percentage)
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),  # Upper 95% CI (percentage)
    pval = round(as.numeric(r_n2O$pval), 4),  # P-value for effect significance
    n_studies = r_n2O$k,  # Number of studies included in meta-analysis
    n_obs = r_n2O$k,      # Number of observations (equal to n_studies here)
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')  # Treatment label with sample size
  )
}

# Combine all treatment results into a single data.table
out2 <- rbindlist(out2)

# Reorder treatment levels (from -40% to 40% precipitation change)
out2$treatment <- factor(out2$treatment, levels = c("-40", "-30", "-20", "-10", "0", "10", "20", "30", "40"))

# Sort results by treatment level (descending order)
out2 <- out2[order(treatment, decreasing = TRUE)]

# Print combined results
print(out2)

# Load library for visualization
library(ggplot2)

# Add color column to indicate significance of effects
out2$color <- "gray"  # Default: gray (non-significant, p ≥ 0.05)
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # Significant positive effect (red)
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC"  # Significant negative effect (blue)

# Simplify sample size label (only show number of studies)
out2$n_label <- paste0(out2$n_studies)

# Create forest plot with cubic polynomial fit
p1 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # Convert treatment to numeric for curve fitting
  
  # Set basic plot theme (white background with black borders)
  theme_bw() +
  
  # Add horizontal dashed line at y=0 (no change reference)
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # Add cubic polynomial fit (to show trend of precipitation effect)
  geom_smooth(
    method = "lm", 
    formula = y ~ poly(x, 3),  # Cubic polynomial (3rd degree)
    color = "black", 
    se = FALSE,  # Hide confidence interval of the fit
    linetype = "solid", 
    linewidth = 0.8
  ) +
  
  # Add error bars (95% CI for each treatment)
  geom_errorbar(
    aes(ymin = ci.lb, ymax = ci.ub, color = color), 
    width = 0.2,  # Width of error bar caps
    linewidth = 0.7
  ) +
  
  # Add points (mean effect size for each treatment)
  geom_point(
    aes(fill = color), 
    size = 4, 
    shape = 21,  # Circle with border
    color = "black",  # Border color of points
    stroke = 0.8  # Thickness of point border
  ) +
  
  # Use pre-defined colors (no legend needed for color mapping)
  scale_color_identity() +
  scale_fill_identity() +
  
  # Set x-axis ticks (match treatment levels)
  scale_x_continuous(
    breaks = as.numeric(out2$treatment),
    labels = out2$treatment
  ) +
  
  # Format y-axis labels as percentages
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # Add axis labels and subtitle (soil depth)
  labs(
    x = "Precipitation Change (%)", 
    y = "Soil Inorganic Carbon (SIC) Change (%)",
    subtitle = "0-30 cm Soil Depth"
  ) +
  
  # Customize plot theme (remove grid lines, adjust text sizes)
  theme(
    panel.grid.major = element_blank(),  # Remove major grid lines
    panel.grid.minor = element_blank(),  # Remove minor grid lines
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),  # Thicken plot border
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black", size = 10),  # Rotate x-axis labels
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),  # Font size of axis titles
    plot.subtitle = element_text(hjust = 0.5, size = 12),  # Center and size subtitle
    legend.position = "none"  # Hide legend (colors are self-explanatory)
  ) +
  
  # Add sample size labels (above/below error bars)
  geom_text(
    aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)),  # Place label outside CI
    size = 3.2, 
    color = "black", 
    vjust = 0.5
  ) +
  
  # Add statistics for cubic polynomial fit (R² and p-value)
  annotate(
    "text", 
    x = min(as.numeric(out2$treatment)),  # Leftmost x-position
    y = max(out2$mean) * -0.2,  # Y-position below the plot area
    label = paste0(
      "R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
      "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)
    ),
    hjust = 0,  # Left-align text
    vjust = 1,  # Bottom-align text
    size = 4, 
    color = "black"
  )
# Display the plot
p1

# Save results to CSV (uncomment to execute)
#fwrite(out2, "Precipitation_Impact_on_SIC_0-30cm.csv")







###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################Inorganic Carbon (SIC) - Cropland (30-100cm Soil Depth)

# Load required R libraries
# - data.table: Efficient data manipulation (for large datasets)
# - metafor: Mixed-effects meta-analysis (core tool for effect size synthesis)
# - readxl: Read Excel files (to import raw dataset)
library(data.table)
library(metafor)
library(readxl)

# Read raw dataset (uncomment the line below to execute; ensure file path is correct)
# d0 <- read_excel('data4.xlsx', sheet = 1)  # 'sheet = 1' specifies the first worksheet in the Excel file

# Filter dataset: Select only samples from 30-100cm soil depth
# Optional filter (commented out): Add 'irrigation_con_mean == "0"' to focus on rain-fed croplands
d1 <- subset(d0, depth_tre == "30-100cm")  
d1 <- as.data.table(d1)  # Convert to data.table format for faster operations

# Define precipitation change treatment groups
# - treatment: Numeric code for precipitation change rate (e.g., "40" = +40% precipitation)
# - desc: Readable label for treatment (with percentage sign)
d01.treat <- data.table(
  treatment = c("40", "30", "20", "10", "0", "-40", "-30", "-20", "-10"),
  desc = c("40%", "30%", "20%", "10%", "0%", "-40%", "-30%", "-20%", "-10%")
)

# Initialize an empty list to store meta-analysis results for each treatment
out2 = list()

# Convert study ID to factor (required for defining random effects in metafor)
d1$ID <- as.factor(d1$ID)

# Loop through each precipitation change treatment to run meta-analysis
# Skip "ALL" group (not included in d01.treat)
for(i in d01.treat$treatment) {
  # Run mixed-effects meta-analysis (rma.mv = multivariate meta-analysis)
  # Key parameters:
  # - yi = SIC_combined_SIC_combined_yi: Effect size (log-transformed for SIC change)
  # - vi = SIC_combined_SIC_combined_vi: Variance of the effect size
  # - data = d1[change_rate == i, ]: Subset data for current treatment (i)
  # - random = list(~ 1|ID): Random effect of study ID (accounts for between-study heterogeneity)
  # - method = "REML": Restricted Maximum Likelihood (robust method for variance estimation)
  # - sparse = TRUE: Use sparse matrix computation (improves efficiency for large datasets)
  r_n2O <- rma.mv(
    yi = SIC_combined_SIC_combined_yi,
    vi = SIC_combined_SIC_combined_vi, 
    data = d1[change_rate == i, ], 
    random = list(~ 1|ID), 
    method = "REML", 
    sparse = TRUE
  )
  
  # Extract results and store in a data.table (for each treatment)
  out2[[i]] <- data.table(
    treatment = i,  # Current precipitation change treatment
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),  # Convert log(mean) to % change (back-transformation)
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100),  # Lower 95% confidence interval (% change)
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),  # Upper 95% confidence interval (% change)
    pval = round(as.numeric(r_n2O$pval), 4),  # P-value for effect significance (rounded to 4 decimals)
    n_studies = r_n2O$k,  # Number of studies included in the meta-analysis (k = number of effect sizes)
    n_obs = r_n2O$k,      # Number of observations (equal to n_studies here, as 1 effect size per study)
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')  # Treatment label + sample size
  )
}

# Combine results from all treatments into a single data.table
out2 <- rbindlist(out2)

# Reorder treatment levels for visualization (from -40% to 40% precipitation change)
# "50" is added as a placeholder (no data, but ensures consistent level ordering if needed later)
out2$treatment <- factor(
  out2$treatment, 
  levels = c("-40", "-30", "-20", "-10", "0", "10", "20", "30", "40", "50")
)

# Sort the final results by treatment level (descending order: -40% → 40%)
out2 <- out2[order(treatment, decreasing = TRUE)]

# Print the combined results to the console (for quick quality check)
print(out2)

# Load ggplot2 library for creating publication-quality figures
library(ggplot2)

# Add color coding to indicate statistical significance of effects
# - Gray: Non-significant (p ≥ 0.05)
# - Red (#EA4321): Significant positive effect (p < 0.05 and mean % change > 0)
# - Blue (#3F6EAC): Significant negative effect (p < 0.05 and mean % change < 0)
out2$color <- "gray"  
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC"  

# Simplify sample size label (only show the number of studies, e.g., "5" instead of "n=5")
out2$n_label <- paste0(out2$n_studies)

# Create the final plot (forest plot with cubic polynomial trend line)
p11 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  
  # Convert 'treatment' to numeric for curve fitting (x-axis = precipitation change %)
  
  # Set basic plot theme (white background with black borders; standard for scientific figures)
  theme_bw() +
  
  # Add horizontal dashed line at y=0 (reference line for "no change" in SIC)
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # Add cubic polynomial trend line (to visualize non-linear relationship between precipitation and SIC)
  # - method = "lm": Linear model (used here for polynomial fitting)
  # - formula = y ~ poly(x, 3): 3rd-degree polynomial (captures non-linear trends)
  # - se = F: Hide confidence interval of the trend line (reduces visual clutter)
  geom_smooth(
    method = "lm", 
    formula = y ~ poly(x, 3), 
    color = "black", 
    se = FALSE, 
    linetype = "solid", 
    linewidth = 0.8
  ) +
  
  # Add error bars (represent 95% confidence intervals for each treatment's mean effect)
  geom_errorbar(
    aes(ymin = ci.lb, ymax = ci.ub, color = color), 
    width = 0.2,  # Width of error bar "caps"
    linewidth = 0.7  # Thickness of error bar lines
  ) +
  
  # Add points (represent mean % change in SIC for each treatment)
  # - shape = 21: Circle with black border (improves visibility against background)
  # - stroke = 0.8: Thickness of point border
  geom_point(
    aes(fill = color), 
    size = 4, 
    shape = 21, 
    color = "black", 
    stroke = 0.8
  ) +
  
  # Use pre-defined color codes (no legend needed—colors are intuitively linked to significance)
  scale_color_identity() +
  scale_fill_identity() +
  
  # Set x-axis ticks (match treatment levels; ensures all precipitation changes are labeled)
  scale_x_continuous(
    breaks = as.numeric(out2$treatment),
    labels = out2$treatment
  ) +
  
  # Format y-axis labels as percentages (clearly indicates "change in SIC %")
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # Add axis labels and subtitle (subtitle specifies soil depth for clarity)
  labs(
    x = "Precipitation Change (%)", 
    y = "Soil Inorganic Carbon (SIC) Change (%)",
    subtitle = "30-100 cm Soil Depth"
  ) +
  
  # Customize plot theme (optimize for readability in publications)
  theme(
    panel.grid.major = element_blank(),  # Remove major grid lines (reduces clutter)
    panel.grid.minor = element_blank(),  # Remove minor grid lines
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),  # Thicken plot border
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black", size = 10),  # Rotate x-labels (prevents overlap)
    axis.text.y = element_text(size = 10, color = "black"),  # Y-label font size
    axis.title = element_text(size = 12),  # Axis title font size
    plot.subtitle = element_text(hjust = 0.5, size = 12),  # Center and size subtitle
    legend.position = "none"  # Hide legend (colors are self-explanatory)
  ) +
  
  # Add sample size labels (place above positive effects, below negative effects to avoid overlap)
  geom_text(
    aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
    size = 3.2, 
    color = "black", 
    vjust = 0.5
  ) +
  
  # Add statistics for the cubic polynomial trend line (R² and p-value)
  # - R²: Proportion of variance in SIC change explained by precipitation change
  # - p-value: Significance of the polynomial trend
  annotate(
    "text", 
    x = min(as.numeric(out2$treatment)),  # Place text at leftmost x-position
    y = max(out2$mean) * -1.1,  # Place text below the plot (avoids overlapping with data)
    label = paste0(
      "R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
      "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)
    ),
    hjust = 0,  # Left-align text
    vjust = 1,  # Bottom-align text
    size = 4, 
    color = "black"
  )

# Display the plot in the R plotting window
p11





###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################SOC

# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "0-30cm")
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("50", "40", "30", "20", "10", "0","-50", "-40", "-30", "-20", "-10"),
  desc = c("50%", "40%", "30%", "20%", "10%",  "0%","-50%", "-40%", "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(orgc_orgc_yi, orgc_orgc_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c("-50", "-40", "-30", "-20", "-10","0", "10", "20", "30", "40", "50"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p3 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  #
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  #
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SOC Change (%)",
       subtitle = "0-30 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * 1.1, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p3
# 
#fwrite(out2, "SOC.csv")





###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################   30-100cm

# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "30-100cm")###irrigation == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("50", "40", "30", "20", "10", "0","-50", "-40", "-30", "-20", "-10"),
  desc = c("50%", "40%", "30%", "20%", "10%", "0%","-50%", "-40%", "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(orgc_orgc_yi, orgc_orgc_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c("-50", "-40", "-30", "-20", "-10","0", "10", "20", "30", "40", "50"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p33 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SOC Change (%)",
       subtitle = "30-100 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * 1.7, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p33
# 
#fwrite(out2, "SOC.csv")




###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################

# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "0-30cm")###irrigation == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("40", "30", "20", "10", "0","-40","-30", "-20", "-10"),
  desc = c("40%", "30%", "20%", "10%",  "0%","-40%", "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(totc_totc_yi, totc_totc_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c("-40","-30", "-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p5 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "TC Change (%)",
       subtitle = "0-30 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * -0.8, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p5
# 
#fwrite(out2, "SOC.csv")




###############################################################################################################
###############################################################################################################
###############################################################################################################
#####################################        30-100cm

# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "30-100cm")###irrigation == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("40","30", "20", "10", "0", "-40","-30", "-20", "-10"),
  desc = c("40%", "30%", "20%", "10%","0%", "-40%","-30%","-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(totc_totc_yi, totc_totc_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c("-40","-30","-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p55 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "TC Change (%)",
       subtitle = "30-100cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * 1.5, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p55
# 
#fwrite(out2, "SOC.csv")




# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "0-30cm")###irrigation_con_mean == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("30", "20", "10", "0", "-30", "-20", "-10"),
  desc = c("30%", "20%", "10%",  "0%",  "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(SOC_TC_yi,SOC_TC_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c( "-40", "-30", "-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p6 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SOC/TC Change (%)",
       subtitle = "0-30 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * 1.2, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p6
# 
#fwrite(out2, "SIC.csv")




# 
d1 <- subset(d0, depth_tre == "30-100cm")###irrigation_con_mean == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("30", "20", "10", "0", "-30", "-20", "-10"),
  desc = c("30%", "20%", "10%",  "0%",  "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(SOC_TC_yi,SOC_TC_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c( "-40", "-30", "-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p66 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SOC/TC Change (%)",
       subtitle = "30-100 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * 1.4, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p66
# 
#fwrite(out2, "SIC.csv")


# 
library(data.table)
library(metafor)
library(readxl)

# 
#d0 <- read_excel('data4.xlsx', sheet = 1)

# 
d1 <- subset(d0, depth_tre == "0-30cm")###irrigation_con_mean == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("30", "20", "10", "0", "-30", "-20", "-10"),
  desc = c( "30%", "20%", "10%",  "0%", "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(SIC_TC_yi,SIC_TC_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c( "-40", "-30", "-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p7 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SIC/TC Change (%)",
       subtitle = "0-30 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * -0.2, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p7
# 
#fwrite(out2, "SIC.csv")



# 
d1 <- subset(d0, depth_tre == "30-100cm")###irrigation_con_mean == "0" & 
d1 <- as.data.table(d1)

# 
d01.treat <- data.table(
  treatment = c("30", "20", "10", "0", "-30", "-20", "-10"),
  desc = c( "30%", "20%", "10%",  "0%", "-30%", "-20%", "-10%")
)

# 
out2 = list()

# 
d1$ID <- as.factor(d1$ID)

# 
for(i in d01.treat$treatment) {
  # 
  r_n2O <- rma.mv(SIC_TC_yi,SIC_TC_vi, 
                  data = d1[change_rate == i,], 
                  random = list(~ 1|ID), 
                  method = "REML", 
                  sparse = TRUE)
  
  # 
  out2[[i]] <- data.table(
    treatment = i,
    mean = as.numeric((exp(r_n2O$b) - 1) * 100),
    ci.lb = as.numeric((exp(r_n2O$ci.lb) - 1) * 100), 
    ci.ub = as.numeric((exp(r_n2O$ci.ub) - 1) * 100),
    pval = round(as.numeric(r_n2O$pval), 4),
    n_studies = r_n2O$k,  # 
    n_obs = r_n2O$k,      # 
    label = paste0(d01.treat[treatment == i, desc], ' (n=', r_n2O$k, ')')
  )
}

# 
out2 <- rbindlist(out2)

# 
out2$treatment <- factor(out2$treatment, levels = c( "-40", "-30", "-20", "-10","0", "10", "20", "30", "40"))

# 
out2 <- out2[order(treatment, decreasing = TRUE)]

# 
print(out2)

# 
# 
library(ggplot2)

# 
out2$color <- "gray"  # 
out2$color[out2$pval < 0.05 & out2$mean > 0] <- "#EA4321"  # 
out2$color[out2$pval < 0.05 & out2$mean < 0] <- "#3F6EAC" # 

# 
out2$n_label <- paste0(out2$n_studies)

# 
# 
p77 <- ggplot(out2, aes(x = as.numeric(treatment), y = mean)) +  # 
  
  # 
  theme_bw() +
  
  # 
  geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.5) +
  
  # 
  geom_smooth(method = "lm", formula = y ~ poly(x, 3), 
              color = "black", se = F, linetype = "solid", linewidth = 0.8) +
  
  # 
  geom_errorbar(aes(ymin = ci.lb, ymax = ci.ub, color = color), 
                width = 0.2, linewidth = 0.7) +
  
  # 
  geom_point(aes(fill = color), size = 4, shape = 21, color = "black", stroke = 0.8) +
  
  # 
  scale_color_identity() +
  scale_fill_identity() +
  
  # 
  scale_x_continuous(breaks = as.numeric(out2$treatment),
                     labels = out2$treatment) +
  
  # 
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  
  # 
  labs(x = "Precipitation Change (%)", 
       y = "SIC/TC Change (%)",
       subtitle = "30-100 cm") +
  
  # 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black",size = 10),
    axis.text.y = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 12),#####, face = "bold"
    #plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "none"
  ) +
  
  # 
  geom_text(aes(label = n_label, y = ifelse(mean > 0, ci.ub + 9, ci.lb - 9)), 
            size = 3.2, color = "black", vjust = 0.5) +
  
  # 
  annotate("text", x = min(as.numeric(out2$treatment)), 
           y = max(out2$mean) * -2.1, 
           label = paste0("R² = ", round(summary(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$r.squared, 2),
                          "\np = ", format.pval(anova(lm(mean ~ poly(as.numeric(treatment), 3), data = out2))$`Pr(>F)`[1], digits = 2)),
           hjust = 0, vjust = 1, size = 4, color = "black")
p77
# 
#fwrite(out2, "SIC.csv")

# 
library(ggpubr)
pp1 <- ggarrange(p3,p33,p1,p11,p5,p55,p6,p66,p7,p77,ncol = 2, 
                 nrow = 5,labels = c(), common.legend = TRUE,  legend = "right")
pp1