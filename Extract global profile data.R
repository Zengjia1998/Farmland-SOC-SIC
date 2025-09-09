# 设置工作目录
setwd("D:/WoSIS_2023_December/")

# 加载必要的包
library(dplyr)
library(readr)
library(purrr)

# 1. 读取核心数据文件
profiles <- read_tsv('wosis_202312_profiles.tsv', 
                     col_types = cols(
                       profile_id = col_character(),
                       .default = col_character(),
                       longitude = col_double(),
                       latitude = col_double(),
                       wrb_publication_year = col_integer(),
                       fao_publication_year = col_integer(),
                       usda_publication_year = col_integer()
                     ))

layers <- read_tsv('wosis_202312_layers.tsv',
                   col_types = cols(
                     profile_id = col_character(),
                     layer_id = col_integer(),
                     .default = col_character(),
                     upper_depth = col_integer(),
                     lower_depth = col_integer(),
                     layer_number = col_integer(),
                     organic_surface = col_logical()
                   ))

# 2. 确定需要提取的土壤属性
target_properties <- c("orgc", "bdfiod", "totc", "elco25","nitkjd","phaq","ecec",
                       "tceq", "clay", "sand", "silt", "cecph7")

# 3. 读取属性文件的函数
read_property_file <- function(prop) {
  filename <- paste0('wosis_202312_', prop, '.tsv')
  
  if(file.exists(filename)) {
    df <- read_tsv(filename, 
                   col_types = cols(
                     profile_id = col_character(),
                     layer_id = col_integer(),
                     value_avg = col_double(),
                     .default = col_character()
                   )) %>%
      select(profile_id, layer_id, value_avg) %>%
      rename(!!prop := value_avg)
    
    message(paste("成功读取:", prop, "包含", nrow(df), "行数据"))
    return(df)
  } else {
    warning(paste("文件未找到:", filename))
    return(NULL)
  }
}

# 4. 读取属性数据
property_data_list <- map(target_properties, read_property_file)

# 过滤掉NULL结果
property_data_list <- property_data_list[!sapply(property_data_list, is.null)]

# 合并属性数据
if(length(property_data_list) > 0) {
  property_data <- reduce(property_data_list, full_join, by = c("profile_id", "layer_id"))
} else {
  stop("没有找到任何属性文件")
}

# 5. 合并所有数据（使用正确的列名）
full_data <- layers %>%
  inner_join(profiles, by = "profile_id") %>%
  left_join(property_data, by = c("profile_id", "layer_id")) %>%
  select(profile_id, layer_id, 
         longitude, latitude,  # 直接使用列名
         upper_depth, lower_depth, 
         all_of(target_properties),
         wrb_reference_soil_group, usda_order_name,
         layer_name, organic_surface)

# 6. 添加计算列
full_data <- full_data %>%
  mutate(
    depth_mid = (upper_depth + lower_depth) / 2,
    depth_range = lower_depth - upper_depth
  )

# 7. 检查结果
cat("合并后的数据维度:", dim(full_data), "\n")
cat("列名:", colnames(full_data), "\n")
summary(full_data)

# 8. 保存合并后的数据
write_csv(full_data, "WoSIS2023_merged_soil_properties.csv")





#########################################################
# 加载必要的包
library(dplyr)
library(tidyr)

# 1. 读取之前保存的数据
full_data <- read_csv("WoSIS2023_merged_soil_properties.csv")

# 2. 删除既无orgc/totc/tceq，或这些值均为0的行
# 注意：首先确保这些列存在，如果不存在则创建（用NA填充）
if (!"tceq" %in% colnames(full_data)) {
  full_data$tceq <- NA_real_
}

filtered_data <- full_data %>%
  # 创建标识列
  mutate(
    has_orgc = !is.na(orgc) & orgc > 0,
    has_totc = !is.na(totc) & totc > 0,
    has_tceq = !is.na(tceq) & tceq > 0
  ) %>%
  # 保留至少一个有有效值的行
  filter(has_orgc | has_totc | has_tceq) %>%
  select(-has_orgc, -has_totc, -has_tceq)

# 3. 筛选有效土层深度 (0 < depth_mid <= 100)
depth_filtered <- filtered_data %>%
  mutate(depth_mid = (upper_depth + lower_depth) / 2) %>%
  filter(depth_mid > 0 & depth_mid <= 100)

# 4. 划分土层为0-30cm和30-100cm两部分
split_data <- depth_filtered %>%
  mutate(
    # 确定土层与目标区间的交集
    top_intersect = pmax(upper_depth, 0),
    bottom_intersect = pmin(lower_depth, 100),
    
    # 计算在0-30cm区间内的厚度
    thickness_0_30 = pmax(0, pmin(lower_depth, 30) - pmax(upper_depth, 0)),
    
    # 计算在30-100cm区间内的厚度
    thickness_30_100 = pmax(0, pmin(lower_depth, 100) - pmax(upper_depth, 30)),
    
    # 标记土层属于哪个区间
    interval = case_when(
      thickness_0_30 > 0 & thickness_30_100 > 0 ~ "both",
      thickness_0_30 > 0 ~ "0-30cm",
      thickness_30_100 > 0 ~ "30-100cm",
      TRUE ~ "none"
    )
  ) %>%
  filter(interval != "none") %>%
  # 为跨区间的土层创建副本
  mutate(interval = ifelse(interval == "both", "0-30cm", interval)) %>%
  bind_rows(
    depth_filtered %>%
      mutate(
        top_intersect = pmax(upper_depth, 0),
        bottom_intersect = pmin(lower_depth, 100),
        thickness_0_30 = pmax(0, pmin(lower_depth, 30) - pmax(upper_depth, 0)),
        thickness_30_100 = pmax(0, pmin(lower_depth, 100) - pmax(upper_depth, 30)),
        interval = case_when(
          thickness_0_30 > 0 & thickness_30_100 > 0 ~ "both",
          thickness_0_30 > 0 ~ "0-30cm",
          thickness_30_100 > 0 ~ "30-100cm",
          TRUE ~ "none"
        )
      ) %>%
      filter(interval == "both") %>%
      mutate(interval = "30-100cm")
  ) %>%
  # 为每个区间创建厚度列
  mutate(
    interval_thickness = ifelse(interval == "0-30cm", thickness_0_30, thickness_30_100)
  ) %>%
  # 选择需要的列
  select(profile_id, layer_id, interval, interval_thickness, 
         longitude, latitude, upper_depth, lower_depth, depth_mid,
         orgc, totc, tceq, bdfiod, clay, sand, silt,nitkjd,phaq,ecec,cecph7,elco25,
         wrb_reference_soil_group, usda_order_name)



# 5. 检查结果
cat("原始数据行数:", nrow(full_data), "\n")
cat("筛选后数据行数:", nrow(filtered_data), "\n")
cat("深度筛选后行数:", nrow(depth_filtered), "\n")
cat("最终分区数据行数:", nrow(split_data), "\n")

# 按区间统计
split_data %>%
  group_by(interval) %>%
  summarise(
    n_profiles = n_distinct(profile_id),
    n_layers = n(),
    mean_thickness = mean(interval_thickness, na.rm = TRUE),
    mean_orgc = mean(orgc, na.rm = TRUE)
  )

# 6. 保存处理后的数据
write_csv(split_data, "WoSIS2023_split_soil_intervals.csv")






#####################################
# 加载必要的包
library(dplyr)

# 读取数据
split_data <- read_csv("WoSIS2023_split_soil_intervals.csv")

# 1. 将tceq（CaCO3含量）转化为无机碳含量，命名为SIC_CaCO3
processed_data <- split_data %>%
  mutate(
    SIC_CaCO3 = tceq * 0.1198,  # 转换系数：12/100.0869 ≈ 0.1198
    SIC_CaCO3 = if_else(!is.na(SIC_CaCO3) & SIC_CaCO3 < 0, NA_real_, SIC_CaCO3)  # 负值转为NA
  )

# 2. 排除totc和orgc列的异常值
processed_data <- processed_data %>%
  mutate(
    totc = if_else(!is.na(totc) & totc <= 0, NA_real_, totc),
    orgc = if_else(!is.na(orgc) & orgc <= 0, NA_real_, orgc)
  )

# 3. 通过碳平衡公式计算新的SIC列
processed_data <- processed_data %>%
  mutate(
    # 直接计算SIC_balance = totc - orgc
    SIC_balance = case_when(
      !is.na(totc) & !is.na(orgc) ~ totc - orgc,  # 两者都存在时计算
      TRUE ~ NA_real_  # 其他情况设为NA
    ),
    
    # 确保计算出的SIC非负
    SIC_balance = if_else(!is.na(SIC_balance) & SIC_balance < 0, NA_real_, SIC_balance)
  )

# 4. 对比两种SIC计算方法
# 统计两种SIC数据的可用性
cat("SIC_CaCO3统计（来自tceq转换）:\n")
cat(" - 可用记录数:", sum(!is.na(processed_data$SIC_CaCO3)), 
    "(", round(mean(!is.na(processed_data$SIC_CaCO3)) * 100, 1), "%)\n")
cat(" - 平均值:", mean(processed_data$SIC_CaCO3, na.rm = TRUE), "g/kg\n")
cat(" - 标准差:", sd(processed_data$SIC_CaCO3, na.rm = TRUE), "g/kg\n")
cat(" - 范围:", range(processed_data$SIC_CaCO3, na.rm = TRUE), "\n\n")

cat("SIC_balance统计（来自碳平衡计算）:\n")
cat(" - 可用记录数:", sum(!is.na(processed_data$SIC_balance)), 
    "(", round(mean(!is.na(processed_data$SIC_balance)) * 100, 1), "%)\n")
cat(" - 平均值:", mean(processed_data$SIC_balance, na.rm = TRUE), "g/kg\n")
cat(" - 标准差:", sd(processed_data$SIC_balance, na.rm = TRUE), "g/kg\n")
cat(" - 范围:", range(processed_data$SIC_balance, na.rm = TRUE), "\n\n")

# 5. 比较两种方法的一致性
comparison <- processed_data %>%
  filter(!is.na(SIC_CaCO3) & !is.na(SIC_balance)) %>%
  mutate(
    difference = SIC_balance - SIC_CaCO3,
    relative_diff = ifelse(SIC_CaCO3 > 0, difference / SIC_CaCO3, NA)
  )

cat("两种SIC方法比较:\n")
cat(" - 同时有数据的记录数:", nrow(comparison), "\n")
cat(" - 平均差异:", mean(comparison$difference, na.rm = TRUE), "g/kg\n")
cat(" - 平均相对差异:", mean(comparison$relative_diff, na.rm = TRUE) * 100, "%\n\n")

# 6. 创建SIC_combined列（优先使用碳平衡计算结果）
processed_data <- processed_data %>%
  mutate(
    SIC_combined = coalesce(SIC_balance, SIC_CaCO3)
  )

# 7. 保存处理后的数据
write_csv(processed_data, "WoSIS2023_carbon_SIC_comparison.csv")

# 8. 可选：可视化比较
library(ggplot2)

ggplot(comparison, aes(x = SIC_CaCO3, y = SIC_balance)) +
  geom_point(alpha = 0.3) +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  labs(title = "SIC_CaCO3 vs SIC_balance比较",
       x = "来自CaCO3的无机碳 (g/kg)",
       y = "来自碳平衡的无机碳 (g/kg)") +
  theme_minimal()






#############合并气候因子数据
###################### 添加生物气候因子到SOC剖面数据
library(terra)
library(dplyr)
library(readr)

# 步骤1: 加载生物气候数据堆栈
bioclim_stack <- rast("D:/博士/大论文整合思路/wc2.1_2.5m_bio/bioclimatic_stack.tif")
cat("\n生物气候数据信息:\n")
print(bioclim_stack)

# 步骤2: 加载SOC剖面数据
soc_data <- read_csv("D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/WoSIS2023_carbon_SIC_comparison.csv")
cat("\nSOC数据预览:", nrow(soc_data), "行数据加载完成\n")

# 步骤3: 创建空间点对象
soc_points <- vect(
  soc_data, 
  geom = c("longitude", "latitude"),
  crs = crs(bioclim_stack)
)

# 步骤4: 提取所有19个气候因子（使用terra::extract明确指定）
extracted_data <- terra::extract(bioclim_stack, soc_points) %>% # 添加terra::
  as_tibble() %>%
  select(-ID)  # 移除自动生成的ID列

# 步骤5: 重命名提取的气候因子列
bio_names <- paste0("bio", 1:19)
names(extracted_data) <- bio_names

# 步骤6: 合并气候因子到SOC数据
soc_data <- bind_cols(soc_data, extracted_data)

# 步骤7: 验证提取结果
cat("\n气候因子提取质量检查:\n")
cat("- 无效值数量: ", sum(is.na(soc_data$bio1)), 
    "(", round(mean(is.na(soc_data$bio1)) * 100, 1), "% )\n")
cat("- 气候因子范围:\n")
summary(select(soc_data, starts_with("bio")))

# 步骤8: 保存最终数据集
output_csv <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_cropland_and_bioclim.csv"
write_csv(soc_data, output_csv)
cat("\n处理完成! 新数据已保存至:", output_csv)

# 步骤9: 更新元数据文件
meta_update <- data.frame(
  Column_Name = c(bio_names, "bio_factor_reference"),
  Description = c(
    "Annual Mean Temperature",
    "Mean Diurnal Range (Mean of monthly (max temp - min temp))",
    "Isothermality (BIO2/BIO7) (×100)",
    "Temperature Seasonality (standard deviation ×100)",
    "Max Temperature of Warmest Month",
    "Min Temperature of Coldest Month",
    "Temperature Annual Range (BIO5-BIO6)",
    "Mean Temperature of Wettest Quarter",
    "Mean Temperature of Driest Quarter",
    "Mean Temperature of Warmest Quarter",
    "Mean Temperature of Coldest Quarter",
    "Annual Precipitation",
    "Precipitation of Wettest Month",
    "Precipitation of Driest Month",
    "Precipitation Seasonality (Coefficient of Variation)",
    "Precipitation of Wettest Quarter",
    "Precipitation of Driest Quarter",
    "Precipitation of Warmest Quarter",
    "Precipitation of Coldest Quarter",
    "气候因子来源: Fick, S.E. and Hijmans, R.J., 2017. WorldClim 2: new 1km spatial resolution climate surfaces for global land areas. International journal of climatology, 37(12), pp.4302-4315."
  )
)

meta_output <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_metadata_v2.txt"
write.csv(meta_update, meta_output, row.names = FALSE)
cat("\n更新后的元数据已保存至:", meta_output)

# 步骤10: 创建验证图（随机抽样1000点）
set.seed(123)
sample_points <- soc_data %>% 
  sample_n(1000) %>% 
  filter(!is.na(bio1))

# 创建年均温分布图
plot(bioclim_stack[[1]], 
     main = "SOC采样点的年均温(bio1)分布",
     col = hcl.colors(100, "Viridis"))

points(sample_points$longitude, sample_points$latitude,
       col = colorRampPalette(c("blue", "red"))(100)[cut(sample_points$bio1, 100)],
       pch = 19, cex = 0.5)






####################合并NPP数据
###################### 添加NPP数据到SOC剖面数据
####################合并NPP数据
###################### 添加NPP数据到SOC剖面数据
library(terra)
library(dplyr)
library(readr)

# 步骤1: 加载NPP数据
npp_raster <- rast("D:/博士/大论文整合思路/TIF/Global_NPP_Mean_1982_to_2018.tif")
cat("\nNPP数据信息:\n")
print(npp_raster)

# 步骤2: 加载已有的SOC剖面数据
soc_data <- read_csv("D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_cropland_and_bioclim.csv")
cat("\n已加载SOC数据:", nrow(soc_data), "行\n")

# 步骤3: 创建空间点对象（使用SOC数据中的经纬度）
soc_points <- vect(
  soc_data, 
  geom = c("longitude", "latitude"),
  crs = crs(npp_raster)  # 确保使用与NPP相同的CRS
)

# 步骤4: 提取NPP值
extracted_npp <- terra::extract(npp_raster, soc_points, method = "bilinear") %>%
  as_tibble() %>%
  rename(npp = "Global_NPP_Mean_1982_to_2018") %>%  # 重命名为更简洁的列名
  select(-ID)  # 移除自动生成的ID列

# 步骤5: 合并NPP数据到SOC数据
soc_data <- bind_cols(soc_data, extracted_npp)

# 步骤6: 验证提取结果
cat("\nNPP提取质量检查:\n")
cat("- NPP平均值:", mean(soc_data$npp, na.rm = TRUE), "gC/m²/year\n")
cat("- 无效值数量:", sum(is.na(soc_data$npp)), 
    "(", round(mean(is.na(soc_data$npp)) * 100, 1), "%)\n")
cat("- NPP范围:\n")
summary(soc_data$npp)

# 步骤7: 保存最终数据集
output_csv <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_bioclim_and_npp.csv"
write_csv(soc_data, output_csv)
cat("\n处理完成! 新数据已保存至:", output_csv)

# 步骤8: 更新元数据
meta_update <- data.frame(
  Column_Name = "npp",
  Description = "Net Primary Productivity (mean annual from 1982-2018) in gC/m²/year"
)

meta_output <- "D:/博士/大论文整合思路/全球剖面SOC/SOC_profile_data_metadata_v3.txt"
write.table(meta_update, meta_output, row.names = FALSE, sep = "\t")
cat("\n更新后的元数据已保存至:", meta_output)





################################合并耕作方式
################################合并耕作方式
library(terra)
library(dplyr)
library(readr)

# 设置文件路径
tillage_raster_path <- "D:/博士/大论文整合思路/全球耕作方式数据/corrected_tillage.tif"
soc_data_path <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_bioclim_and_npp.csv"
output_path <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_tillage.csv"

# 1. 加载耕作方式栅格数据
cat("加载耕作方式栅格数据...\n")
tillage_raster <- rast(tillage_raster_path)
cat("耕作方式栅格信息:\n")
print(tillage_raster)

# 2. 加载土壤剖面数据
cat("\n加载土壤剖面数据...\n")
soc_data <- read_csv(soc_data_path)
cat("土壤数据行数:", nrow(soc_data), "\n")

# 3. 创建空间点对象
cat("\n创建空间点对象...\n")
soc_points <- vect(
  soc_data,
  geom = c("longitude", "latitude"),
  crs = crs(tillage_raster)
)

# 4. 提取耕作方式值（修正参数）
cat("\n提取耕作方式值...\n")

# 方法1：使用正确的参数名（推荐）
if (packageVersion("terra") >= "1.7.0") {
  extracted_tillage <- terra::extract(tillage_raster, soc_points, method = "bilinear")
} else {
  # 旧版terra包使用不同参数名
  extracted_tillage <- terra::extract(tillage_raster, soc_points)
}

# 选择需要的列并重命名
extracted_tillage <- extracted_tillage %>%
  select(tillage = names(tillage_raster)[1])

cat("\n提取结果预览:\n")
print(head(extracted_tillage))

# 5. 合并数据
cat("\n合并耕作方式数据到土壤剖面数据...\n")
soc_data_with_tillage <- bind_cols(soc_data, extracted_tillage)

# 6. 检查合并结果
cat("\n合并后数据预览:\n")
print(head(soc_data_with_tillage[, c("profile_id", "longitude", "latitude", "tillage")]))

# 7. 保存更新后的数据
cat("\n保存更新后的数据...\n")
write_csv(soc_data_with_tillage, output_path)
cat("新数据已保存至:", output_path, "\n")

# 8. 验证提取结果
cat("\n耕作方式分布统计:\n")
tillage_counts <- table(soc_data_with_tillage$tillage, useNA = "always")
print(tillage_counts)

# 9. 检查NA值比例
na_proportion <- mean(is.na(soc_data_with_tillage$tillage))
cat("NA值比例:", round(na_proportion * 100, 1), "%\n")

# 10. 创建可视化
cat("\n创建验证图...\n")
plot(tillage_raster, main = "耕作方式分布")
points(soc_points, pch = 19, cex = 0.1, col = "red")






###########################################合并施肥量
library(terra)
library(dplyr)
library(readr)
library(sf)

# 1. 加载并校正栅格数据
correct_fertilizer_raster <- function(file_path) {
  r <- rast(file_path)
  
  # 关键修复1：校正数据缩放
  cat("校正数据缩放（移除放大因子）...\n")
  r <- r / 1  # 
  
  # 关键修复2：设置正确的地理范围
  cat("设置地理参考...\n")
  ext(r) <- c(-180, 180, -90, 90)
  crs(r) <- "EPSG:4326"
  
  # 验证数据范围
  r_values <- values(r)
  r_values <- r_values[!is.na(r_values)]
  cat("校正后值范围：", min(r_values), "-", max(r_values), "\n")
  
  return(r)
}

# 2. 应用校正
data_dir <- "D:/博士/大论文整合思路/全球173 种作物NPK施用量/"
global_N <- correct_fertilizer_raster(file.path(data_dir, "Global_N_Fertilizer.tif"))
global_P <- correct_fertilizer_raster(file.path(data_dir, "Global_P_Fertilizer.tif"))
global_K <- correct_fertilizer_raster(file.path(data_dir, "Global_K_Fertilizer.tif"))

# 3. 重新加载土壤数据
input_csv <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_tillage.csv"
output_csv <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_tillage_and_fertilizer.csv"

soc_data <- read_csv(input_csv) %>%
  filter(!is.na(longitude) & !is.na(latitude)) %>%
  filter(between(longitude, -180, 180) & between(latitude, -90, 90))

# 4. 创建空间点对象
soc_points <- vect(soc_data, geom = c("longitude", "latitude"), crs = "EPSG:4326")

# 5. 精确提取肥料值
soc_data$N_fertilizer <- terra::extract(global_N, soc_points, method = "bilinear")[, 2]
soc_data$P_fertilizer <- terra::extract(global_P, soc_points, method = "bilinear")[, 2]
soc_data$K_fertilizer <- terra::extract(global_K, soc_points, method = "bilinear")[, 2]

# 6. 验证提取结果
cat("\n=== 提取结果统计 ===")
cat("\n氮肥最小值:", min(soc_data$N_fertilizer, na.rm = TRUE))
cat("\n氮肥最大值:", max(soc_data$N_fertilizer, na.rm = TRUE))
cat("\n氮肥平均值:", mean(soc_data$N_fertilizer, na.rm = TRUE))

# 7. 农业高产区验证
validate_high_production_areas <- function(data) {
  hotspots <- list(
    china = data %>% filter(between(longitude, 115, 120), between(latitude, 35, 40)),
    usa = data %>% filter(between(longitude, -100, -90), between(latitude, 40, 45)),
    europe = data %>% filter(between(longitude, 0, 15), between(latitude, 45, 55)),
    india = data %>% filter(between(longitude, 75, 85), between(latitude, 20, 30))
  )
  
  cat("\n\n=== 农业高产区验证 ===")
  for (region in names(hotspots)) {
    region_data <- hotspots[[region]]
    avg_N <- mean(region_data$N_fertilizer, na.rm = TRUE)
    cat(sprintf("\n%-8s 平均氮肥量: %.1f kg/ha", 
                toupper(region), avg_N))
  }
}

validate_high_production_areas(soc_data)

# 8. 保存结果
soc_data <- soc_data %>%
  mutate(
    N_fertilizer = ifelse(is.na(N_fertilizer), 0, N_fertilizer),
    P_fertilizer = ifelse(is.na(P_fertilizer), 0, P_fertilizer),
    K_fertilizer = ifelse(is.na(K_fertilizer), 0, K_fertilizer)
  )

write_csv(soc_data, output_csv)






#####################提取灌溉水数据
library(terra)   # 处理栅格数据
library(sf)      # 处理空间矢量数据
library(data.table) # 高效处理大型CSV

# 设置工作路径
setwd("D:/博士/大论文整合思路/农田灌溉水数据")

# 读取平均灌溉栅格数据
avg_irrigation <- rast("global_irrigation_avg_2013-2018.tiff")
names(avg_irrigation) <- "irrigation"  # 重命名图层以便提取

# 读取土壤剖面数据CSV
soc_data <- fread("D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/SOC_profile_data_with_tillage_and_fertilizer.csv")

# 确保CSV包含正确的坐标列
coord_cols <- c("longitude", "latitude")

# 转换为空间矢量对象
soc_sf <- st_as_sf(soc_data, 
                   coords = coord_cols, 
                   crs = 4326)  # WGS84坐标系

# 关键修正：使用terra::extract并转换为SpatVector
soc_spatvec <- as(soc_sf, "SpatVector")
extracted_values <- terra::extract(avg_irrigation, soc_spatvec, ID = FALSE)

# 添加灌溉值列（直接创建新列）
soc_data[, irrigation := extracted_values$irrigation]  # 使用:=操作符避免警告

# 保存更新后的CSV
output_filename <- "SOC_profile_data_with_tillage_fertilizer_irrigation.csv"
fwrite(soc_data, file = output_filename)

# 结果验证
cat("==== 空间匹配成功完成 ====\n")
cat("输入土壤数据点数:", nrow(soc_data), "\n")
cat("成功匹配点数:", sum(!is.na(soc_data$irrigation)), "\n")
cat("NA点数:", sum(is.na(soc_data$irrigation)), "\n")
cat("灌溉值统计摘要:\n")
print(summary(soc_data$irrigation))

# 创建空间分布验证图
png("irrigation_matching_validation.png", width = 1200, height = 800)
plot(avg_irrigation, main = "灌溉数据与土壤点空间匹配")
plot(soc_spatvec[!is.na(soc_data$irrigation)], 
     add = TRUE, col = "red", cex = 0.1, alpha = 0.5)
dev.off()

cat("匹配点空间验证图已保存为: irrigation_matching_validation.png\n")
cat("最终文件保存为:", output_filename)






############################种植强度
library(terra)
library(sf)
library(data.table)

# 设置工作路径
gci_path <- "D:/博士/大论文整合思路/复种指数/GCI&QC/"
soc_path <- "D:/博士/大论文整合思路/全球剖面SOC/WoSIS_2023_December/"

# 1. 读取种植强度栅格数据
gci_raster <- rast(paste0(gci_path, "GCI_mean_2001-2019.tif"))
names(gci_raster) <- "planting_intensity"  # 确保图层名称清晰

# 2. 读取土壤剖面数据
soc_data <- fread(paste0(soc_path, "SOC_profile_data_with_tillage_fertilizer_irrigation.csv"))

# 3. 转换为空间点对象
soc_sf <- st_as_sf(soc_data, 
                   coords = c("longitude", "latitude"), 
                   crs = 4326)

# 4. 高效空间匹配
# 使用SpatVector格式提高提取速度
soc_spatvec <- as(soc_sf, "SpatVector")

# 5. 提取种植强度值
tic("提取种植强度值")
gci_values <- terra::extract(gci_raster, soc_spatvec, ID = FALSE)
toc()

# 6. 添加新列到原始数据
soc_data[, planting_intensity := gci_values$planting_intensity]

# 7. 保存更新后的CSV
output_filename <- paste0(soc_path, "SOC_profile_data_with_all_vars.csv")
fwrite(soc_data, file = output_filename)

# 8. 结果验证
cat("\n==== 空间匹配成功完成 ====\n")
cat("输入土壤数据点数:", nrow(soc_data), "\n")
cat("成功匹配点数:", sum(!is.na(soc_data$planting_intensity)), "\n")
cat("NA点数:", sum(is.na(soc_data$planting_intensity)), "\n")
cat("种植强度值统计摘要:\n")
print(summary(soc_data$planting_intensity))

# 9. 创建空间分布验证图
png(paste0(soc_path, "planting_intensity_matching.png"), width = 1200, height = 800)
plot(gci_raster, main = "全球种植强度分布与土壤点匹配")
plot(soc_spatvec[!is.na(soc_data$planting_intensity)], 
     add = TRUE, col = "red", cex = 0.1, alpha = 0.3)
dev.off()

# 10. 输出关键信息
cat("\n最终文件保存为:", output_filename, "\n")
cat("空间验证图保存为:", paste0(soc_path, "planting_intensity_matching.png"), "\n")