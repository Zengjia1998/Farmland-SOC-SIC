library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选0-30cm的样本
df <- df[interval == "0-30cm", ]
df <- df[planting_intensity == "0", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples.csv\n")
}





############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选0-30cm的样本
df <- df[interval == "0-30cm", ]
df <- df[planting_intensity == "1", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles1.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles1.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples1.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples1.csv\n")
}





############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选0-30cm的样本
df <- df[interval == "0-30cm", ]
df <- df[planting_intensity == "2", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles2.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles2.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples2.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples2.csv\n")
}







############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选0-30cm的样本
df <- df[interval == "0-30cm", ]
df <- df[planting_intensity == "3", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles3.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles3.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples3.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples3.csv\n")
}






########################################30-100cm#############################################
#########################################30-100cm######################################################
##########################################30-100cm###########################################################
##########################################30-100cm################################################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选30-100cm的样本
df <- df[interval == "30-100cm", ]
df <- df[planting_intensity == "0", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles00.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles00.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples00.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples00.csv\n")
}





############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选30-100cm的样本
df <- df[interval == "30-100cm", ]
df <- df[planting_intensity == "1", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles11.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles11.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples11.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples11.csv\n")
}





############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选30-100cm的样本
df <- df[interval == "30-100cm", ]
df <- df[planting_intensity == "2", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles22.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles22.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples22.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples22.csv\n")
}







############################################
library(data.table)
library(dplyr)

# 读取数据 - 替换为您的实际文件路径
df <- fread("SOC_profile_1_FARMLAND2.csv")
names(df)
# 筛选30-100cm的样本
df <- df[interval == "30-100cm", ]
df <- df[planting_intensity == "3", ]
# 检查关键列是否存在
required_cols <- c("interval", "bio1", "tillage", "N_fertilizer", "P_fertilizer", 
                   "K_fertilizer", "irrigation", "planting_intensity", "Straw_N_Input",
                   "Organic_N_Input", "bio12")

if (!all(required_cols %in% colnames(df))) {
  missing_cols <- setdiff(required_cols, colnames(df))
  stop(paste("以下必需列不存在于数据集中:", paste(missing_cols, collapse = ", ")))
}

# 添加唯一标识符
df$row_id <- 1:nrow(df)

# 创建目标变化率向量（降雨变化量）
target_changes <- c(seq(-0.5, 0.5, by = 0.1))

# 创建空结果数据框
result_df <- data.table()

# 主匹配函数 - 包括所有条件
match_profiles <- function(current, candidate_treatment, target_changes) {
  # 初始化本轮匹配结果
  result_this_round <- data.table()
  
  # 确保候选池中仍有样本
  if (nrow(candidate_treatment) == 0) return(list(result = result_this_round, candidate_treatment = candidate_treatment))
  
  for (change in target_changes) {
    # 计算降雨范围（包含5%偏差）
    target_low <- current$bio12 * (1 + change - 0.05)
    target_high <- current$bio12 * (1 + change + 0.05)
    
    # 定义所有匹配条件
    matches <- candidate_treatment %>%
      filter(
        interval == current$interval,
        abs(bio1 - current$bio1) <= 1,
        tillage == current$tillage,
        planting_intensity == current$planting_intensity,
        
        dplyr::between(N_fertilizer, current$N_fertilizer * 0.95, current$N_fertilizer * 1.05),
        dplyr::between(P_fertilizer, current$P_fertilizer * 0.95, current$P_fertilizer * 1.05),
        dplyr::between(K_fertilizer, current$K_fertilizer * 0.95, current$K_fertilizer * 1.05),
        dplyr::between(irrigation, current$irrigation * 0.95, current$irrigation * 1.05),
        dplyr::between(Straw_N_Input, current$Straw_N_Input * 0.95, current$Straw_N_Input * 1.05),
        dplyr::between(Organic_N_Input, current$Organic_N_Input * 0.95, current$Organic_N_Input * 1.05),
        dplyr::between(bio12, target_low, target_high)
      )
    
    # 如果有匹配项
    if (nrow(matches) > 0) {
      # 随机选择一个匹配项
      if (nrow(matches) > 1) {
        selected_match <- matches[sample(.N, 1)]
      } else {
        selected_match <- matches
      }
      
      # 从候选池中移除已选样本
      candidate_treatment <- candidate_treatment[!row_id %in% selected_match$row_id, ]
      
      # 创建控制组副本
      control_renamed <- as.data.table(current)
      setnames(control_renamed, paste0(names(control_renamed), "_con"))
      
      # 创建处理组副本
      treatment_renamed <- as.data.table(selected_match)
      setnames(treatment_renamed, paste0(names(treatment_renamed), "_tre"))
      
      # 合并控制和治疗组数据
      merged_row <- cbind(control_renamed, treatment_renamed)
      merged_row$change_rate <- change
      
      # 添加到本轮结果
      result_this_round <- rbind(result_this_round, merged_row, fill = TRUE)
    }
  }
  
  # 返回结果和更新后的候选池
  return(list(result = result_this_round, candidate_treatment = candidate_treatment))
}

# 初始化处理组候选池
treatment_pool <- copy(df)

# 遍历每个基准样本
for (i in 1:nrow(df)) {
  current <- df[i, ]
  
  # 执行匹配
  match_result <- match_profiles(
    current = current, 
    candidate_treatment = treatment_pool,
    target_changes = target_changes
  )
  
  # 更新结果和处理组候选池
  result_df <- rbind(result_df, match_result$result, fill = TRUE)
  treatment_pool <- match_result$candidate_treatment
  
  # 如果没有更多候选样本则停止
  if (nrow(treatment_pool) == 0) break
  
  # 进度显示
  if (i %% 100 == 0) {
    cat(sprintf("[%s] 已处理 %d/%d 个基准样本，剩余候选样本: %d\n", 
                format(Sys.time(), "%H:%M:%S"), i, nrow(df), nrow(treatment_pool)))
  }
}

# 清理临时列
result_df[, c("row_id_con", "row_id_tre") := NULL]

# 保存结果
fwrite(result_df, "soil_matched_profiles33.csv", dateTimeAs = "write.csv")

# 显示匹配统计
cat("\n===== 匹配完成 =====\n")
cat("原始数据行数:", nrow(df), "\n")
cat("匹配组合数:", nrow(result_df), "\n")
cat("匹配率:", round(nrow(result_df)/nrow(df)*100, 1), "%\n")
cat("输出文件: soil_matched_profiles33.csv\n")

# 输出未匹配的样本（可选）
unmatched_samples <- df[!row_id %in% unique(c(result_df$row_id_con, result_df$row_id_tre))]
if (nrow(unmatched_samples) > 0) {
  fwrite(unmatched_samples, "unmatched_samples33.csv")
  cat("未匹配样本数:", nrow(unmatched_samples), "已保存至: unmatched_samples33.csv\n")
}









#####################################
############################################
# 加载必要的包
library(data.table)   # 提供高性能数据处理功能
library(dplyr)        # 提供数据操作语法

# 读取CSV文件到数据框
df <- fread("data包含0.csv", 
            na.strings = c("NA", "", "NaN")) # 指定空值表示符

# 定义需要完整计算统计量（均值、标准差、样本量）的变量
special_vars <- c(
  "orgc_con",         # 有机碳含量
  "totc_con",         # 总碳含量
  "tceq_con",         # 平衡碳当量
  "bdfiod_con",       # 生物可分解碳
  "clay_con",         # 粘土含量
  "sand_con",         # 沙含量
  "silt_con",         # 粉沙含量
  "nitkjd_con",       # 氮含量
  "phaq_con",         # 酸碱度
  "ecec_con",         # 有效阳离子交换量
  "cecph7_con",       # 阳离子交换量(pH7)
  "elco25_con",       # 电导率(25°C)
  "SIC_combined_con"  # 硅碳组合含量
)

# 添加上次行号位置标识符 - 用于最终恢复原始行顺序
df$original_row <- 1:nrow(df)

# 创建唯一分组键 = 土层类型 + 经度 + 纬度
# 使用"|"分隔确保不同组合不会冲突
df$group_key <- paste(df$interval_con,    # 土层类型 (如0-30cm)
                      df$longitude_con,    # 经度值
                      df$latitude_con,     # 纬度值
                      sep = "|")           # 分隔符

##############################################################################
# 步骤1: 计算特殊变量的统计量
# 对于每个分组，计算三个统计量：均值、标准差、样本量
##############################################################################
group_stats <- df %>%  # 使用dplyr管道操作符
  group_by(group_key) %>%  # 按分组键分组
  summarise(             # 分组汇总计算
    across(              # 对多个列同时应用函数
      all_of(special_vars),  # 所有特殊变量
      list(                # 定义多个计算函数
        # 均值计算：排除NA值
        mean = ~ if (all(is.na(.))) NA else mean(., na.rm = TRUE),
        # 标准差计算：只有≥2个非NA值时计算
        sd = ~ if (sum(!is.na(.)) < 2) NA else sd(., na.rm = TRUE),
        # 样本量统计：非NA值计数
        n = ~ sum(!is.na(.))
      ),
      # 输出列命名规则：原始变量名_统计类型
      .names = "{.col}_{.fn}"
    )
  )

##############################################################################
# 步骤2: 计算其他以"_con"结尾变量的均值
# 这些变量只需计算均值，不需标准差和样本量
##############################################################################
# 找出所有以"_con"结尾的变量名
con_ending_vars <- names(df)[grep("_con$", names(df))]

# 排除特殊变量和辅助列
other_vars <- setdiff(
  con_ending_vars,               # 所有_con结尾变量
  c(special_vars,                # 特殊变量
    "group_key",                 # 分组键
    "original_row")              # 行号列
)

# 筛选出数值型变量（避免对非数值变量求均值）
numeric_other_vars <- other_vars[sapply(df[, ..other_vars], is.numeric)]

# 计算这些变量的分组均值
other_means <- df %>%
  group_by(group_key) %>%       # 按分组键分组
  summarise(                    # 分组汇总
    across(                     # 对多列应用函数
      all_of(numeric_other_vars),  # 所有数值型其他变量
      # 均值计算：排除NA值
      ~ if (all(is.na(.))) NA else mean(., na.rm = TRUE),
      # 输出列命名：原始变量名_mean
      .names = "{.col}_mean"
    )
  )

##############################################################################
# 步骤3: 合并计算结果到原始数据
# 保留所有原始数据，添加统计计算结果
##############################################################################
# 将分组统计量合并到原始数据
df_processed <- df %>%
  # 添加特殊变量统计量
  left_join(group_stats, by = "group_key") %>%
  # 添加其他变量平均值
  left_join(other_means, by = "group_key")

# 按原始行号恢复顺序（保证输出顺序与输入完全一致）
df_processed <- df_processed[order(df_processed$original_row), ]

# 移除辅助列（分组键和原始行号）
df_processed <- df_processed[, -c("group_key", "original_row")]

# 保存结果到新CSV文件（包含原始数据和统计列）
fwrite(df_processed, "processed_data_with_original_order.csv")

##############################################################################
# 步骤4: 结果验证
# 确保处理结果符合预期
##############################################################################
# 验证数据完整性
cat("处理完成！原始行数:", nrow(df), "处理后行数:", nrow(df_processed), "\n")

# 提取第一行信息（用于验证）
first_row_key <- df[1, "group_key", with = FALSE][[1]]  # 分组键值
first_row_orgc_mean <- df_processed[1, "orgc_con_mean", with = FALSE][[1]]  # 有机碳均值
first_row_orgc_sd <- df_processed[1, "orgc_con_sd", with = FALSE][[1]]  # 有机碳标准差
first_row_orgc_n <- df_processed[1, "orgc_con_n", with = FALSE][[1]]  # 有机碳样本量

# 打印第一组关键统计信息
cat("第一行group_key:", first_row_key, "\n")
cat("orgc_mean:", first_row_orgc_mean, "\n")
cat("orgc_sd:", first_row_orgc_sd, "\n")
cat("orgc_n:", first_row_orgc_n, "\n\n")

# 查看第一组数据详细信息
cat("===== 第一组数据详细统计 =====\n")
# 第一组数据的经纬度
cat("经纬度:", df[1, "longitude_con", with = FALSE][[1]], 
    df[1, "latitude_con", with = FALSE][[1]], "\n")
# 有机碳原始值及计算结果
cat("orgc原始值:", df[1:2, "orgc_con", with = FALSE][[1]], "\n")
cat("计算均值:", first_row_orgc_mean, "\n")
cat("计算标准差:", first_row_orgc_sd, "\n")
cat("样本量:", first_row_orgc_n, "\n")
# 粘土含量原始值及计算结果
cat("clay原始值:", df[1:2, "clay_con", with = FALSE][[1]], "\n")
cat("计算均值:", df_processed[1, "clay_con_mean", with = FALSE][[1]], "\n")
# 硅碳组合原始值及计算结果
cat("SIC原始值:", df[1:2, "SIC_combined_con", with = FALSE][[1]], "\n")
cat("计算均值:", df_processed[1, "SIC_combined_con_mean", with = FALSE][[1]], "\n")






#####################################
############################################
# 加载必要的包
library(data.table)   # 提供高性能数据处理功能
library(dplyr)        # 提供数据操作语法

# 读取CSV文件到数据框
df <- fread("data包含0.csv", 
            na.strings = c("NA", "", "NaN")) # 指定空值表示符

# 定义需要完整计算统计量（均值、标准差、样本量）的变量
special_vars <- c(
  "orgc_tre",         # 有机碳含量
  "totc_tre",         # 总碳含量
  "tceq_tre",         # 平衡碳当量
  "bdfiod_tre",       # 生物可分解碳
  "clay_tre",         # 粘土含量
  "sand_tre",         # 沙含量
  "silt_tre",         # 粉沙含量
  "nitkjd_tre",       # 氮含量
  "phaq_tre",         # 酸碱度
  "ecec_tre",         # 有效阳离子交换量
  "cecph7_tre",       # 阳离子交换量(pH7)
  "elco25_tre",       # 电导率(25°C)
  "SIC_combined_tre"  # 硅碳组合含量
)

# 添加上次行号位置标识符 - 用于最终恢复原始行顺序
df$original_row <- 1:nrow(df)

# 创建唯一分组键 = 土层类型 + 经度 + 纬度
# 使用"|"分隔确保不同组合不会冲突
df$group_key <- paste(df$interval_tre,    # 土层类型 (如0-30cm)
                      df$longitude_tre,    # 经度值
                      df$latitude_tre,     # 纬度值
                      sep = "|")           # 分隔符

##############################################################################
# 步骤1: 计算特殊变量的统计量
# 对于每个分组，计算三个统计量：均值、标准差、样本量
##############################################################################
group_stats <- df %>%  # 使用dplyr管道操作符
  group_by(group_key) %>%  # 按分组键分组
  summarise(             # 分组汇总计算
    across(              # 对多个列同时应用函数
      all_of(special_vars),  # 所有特殊变量
      list(                # 定义多个计算函数
        # 均值计算：排除NA值
        mean = ~ if (all(is.na(.))) NA else mean(., na.rm = TRUE),
        # 标准差计算：只有≥2个非NA值时计算
        sd = ~ if (sum(!is.na(.)) < 2) NA else sd(., na.rm = TRUE),
        # 样本量统计：非NA值计数
        n = ~ sum(!is.na(.))
      ),
      # 输出列命名规则：原始变量名_统计类型
      .names = "{.col}_{.fn}"
    )
  )

##############################################################################
# 步骤2: 计算其他以"_tre"结尾变量的均值
# 这些变量只需计算均值，不需标准差和样本量
##############################################################################
# 找出所有以"_tre"结尾的变量名
tre_ending_vars <- names(df)[grep("_tre$", names(df))]

# 排除特殊变量和辅助列
other_vars <- setdiff(
  tre_ending_vars,               # 所有_tre结尾变量
  c(special_vars,                # 特殊变量
    "group_key",                 # 分组键
    "original_row")              # 行号列
)

# 筛选出数值型变量（避免对非数值变量求均值）
numeric_other_vars <- other_vars[sapply(df[, ..other_vars], is.numeric)]

# 计算这些变量的分组均值
other_means <- df %>%
  group_by(group_key) %>%       # 按分组键分组
  summarise(                    # 分组汇总
    across(                     # 对多列应用函数
      all_of(numeric_other_vars),  # 所有数值型其他变量
      # 均值计算：排除NA值
      ~ if (all(is.na(.))) NA else mean(., na.rm = TRUE),
      # 输出列命名：原始变量名_mean
      .names = "{.col}_mean"
    )
  )

##############################################################################
# 步骤3: 合并计算结果到原始数据
# 保留所有原始数据，添加统计计算结果
##############################################################################
# 将分组统计量合并到原始数据
df_processed <- df %>%
  # 添加特殊变量统计量
  left_join(group_stats, by = "group_key") %>%
  # 添加其他变量平均值
  left_join(other_means, by = "group_key")

# 按原始行号恢复顺序（保证输出顺序与输入完全一致）
df_processed <- df_processed[order(df_processed$original_row), ]

# 移除辅助列（分组键和原始行号）
df_processed <- df_processed[, -c("group_key", "original_row")]

# 保存结果到新CSV文件（包含原始数据和统计列）
fwrite(df_processed, "processed_data_with_original_order1.csv")

##############################################################################







###################################################################删除重复行
library(data.table)

# 读取数据
df <- fread("data1包含0.csv", showProgress = TRUE)
names(df)
# 检查总行数和列数
cat("数据总行数:", nrow(df), "\n")
cat("数据总列数:", ncol(df), "\n")

# 识别所有125列完全相同的行
dup_rows <- duplicated(df) | duplicated(df, fromLast = TRUE)

# 计算重复行的总数
total_duplicates <- sum(dup_rows)
cat("重复行总数(包含所有重复行):", total_duplicates, "\n")

# 按组合统计重复情况
duplicate_groups <- unique(df[duplicated(df)])
duplicate_groups_count <- nrow(duplicate_groups)
cat("独特的重复组合数量:", duplicate_groups_count, "\n")

# 统计每个重复组合的出现次数
if (duplicate_groups_count > 0) {
  duplicates_df <- df[duplicated(df)]
  
  # 为每个组合计数
  duplicates_df[, duplicate_count := .N, by = names(duplicates_df)]
  unique_duplicates <- unique(duplicates_df, by = names(duplicates_df))
  
  # 按频率排序
  setorder(unique_duplicates, -duplicate_count)
  
  cat("\n重复组合详情 (按频率降序):\n")
  print(unique_duplicates[, .(duplicate_count)], nrows = min(10, nrow(unique_duplicates)))
  
  # 保存重复组合到CSV文件
  fwrite(unique_duplicates, "duplicate_analysis.csv")
  cat("\n重复组合已保存到 duplicate_analysis.csv\n")
} else {
  cat("\n没有找到任何重复行!\n")
}

# 报告所有完全重复的行
if (any(dup_rows)) {
  duplicate_rows_count <- sum(dup_rows)
  original_rows_count <- nrow(df) - duplicate_rows_count
  duplicate_percent <- round(duplicate_rows_count / nrow(df) * 100, 2)
  
  cat("\n===== 重复行报告 =====\n")
  cat("唯一行数:", original_rows_count, "\n")
  cat("重复行数:", duplicate_rows_count, "\n")
  cat("重复率:", duplicate_percent, "%\n")
} else {
  cat("\n数据中没有完全重复的行\n")
}




############################################删除重复行
library(data.table)

# 读取数据
df <- fread("data1包含0.csv", showProgress = TRUE)

# 记录原始数据行数和列数
original_rows <- nrow(df)
original_cols <- ncol(df)

# 删除重复行 - 保留每组重复中的第一次出现
unique_df <- unique(df)

# 保存清理后的数据
fwrite(unique_df, "data1_unique.csv", showProgress = TRUE)

# 输出统计信息
cat("\n===== 重复行清理报告 =====\n")
cat("原始数据行数:", original_rows, "\n")
cat("清理后唯一行数:", nrow(unique_df), "\n")
cat("移除的重复行数:", original_rows - nrow(unique_df), "\n")
cat("重复率:", round((original_rows - nrow(unique_df)) / original_rows * 100, 2), "%\n")
cat("数据列数保持不变:", original_cols, "列\n")
cat("\n清理后的数据已保存为: data1_unique.csv\n")

# 验证结果：随机抽样检查一个重复组合
if (original_rows > nrow(unique_df)) {
  # 查找出现次数最多的变量组合
  most_common_var <- names(df)[which.max(sapply(df, function(x) max(table(x))))]
  most_common_value <- names(which.max(table(df[[most_common_var]])))
  
  cat("\n随机验证示例:\n")
  cat("选择变量:", most_common_var, "\n")
  cat("最常见值:", most_common_value, "\n")
  
  # 在原始数据中查找该组合
  original_occurrences <- nrow(df[df[[most_common_var]] == most_common_value])
  
  # 在清理后数据中查找该组合
  unique_occurrences <- nrow(unique_df[unique_df[[most_common_var]] == most_common_value])
  
  cat("原始数据中出现次数:", original_occurrences, "\n")
  cat("清理后数据中出现次数:", unique_occurrences, "\n")
  
  if (original_occurrences == unique_occurrences) {
    cat("验证通过: 该值组合没有完全重复行\n")
  } else {
    cat("验证发现重复行: 清理前", original_occurrences, "次 → 清理后", unique_occurrences, "次\n")
  }
}





############################################
# 设置工作目录到文件所在位置
setwd("E:/博士数据备份/曾嘉论文/球蛋白meta/土壤、气候数据补充/")



library(raster) # 主要包
library(terra)
library(ncdf4)
library(readxl)
#setwd("E:/educate/climate") #设置工作路径
occur<-read_xlsx("经纬度1.xlsx") #读取经纬度文件
names(occur)
#coordinates(occur)=c("longitude","latitude") #设置你的经纬度

bio1<-raster("TEXTURE1.tif")  #加载栅格数据
#设置参考坐标系，一般选取 wGS84:
crs.wgs <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
#图层及位置信息的坐标系转换:
crs(bio1) <- crs.wgs


occ <- SpatialPointsDataFrame(
  occur[,c('longitude', 'latitude')],
  proj4string=CRS(crs.wgs),
  data=occur)
#根据位置信息提取气候变量值：
lo_bio1 <- raster::extract(bio1,occ)


# 指定要提取的文件编号
i <- 1

file_path <- paste0("E:/博士数据备份/曾嘉论文/球蛋白meta/土壤、气候数据补充/TEXTURE", i, ".tif")

# 检查文件是否存在
if (!file.exists(file_path)) {
  stop("文件不存在：", file_path)
}

# 提取栅格数据
var <- raster(file_path)
var_val <- raster::extract(var, occ)
occur <- cbind(occur, var_val)
colnames(occur)[i+2] <- paste0("bio", i)


write.csv(occur, '土壤数据-TEXTURE1.csv', quote = FALSE)






############################################删除处理和对照土壤质地不一致的
library(data.table)

# 读取数据
df <- fread("data2.csv", showProgress = TRUE)

# 记录原始行数
original_rows <- nrow(df)

# 1. 找出TEXTURE_con和TEXTURE_tre不一致的行
inconsistent_rows <- df[TEXTURE_con != TEXTURE_tre]

# 2. 统计不一致的行数
inconsistent_count <- nrow(inconsistent_rows)
consistent_count <- original_rows - inconsistent_count

# 3. 删除不一致的行（保留一致的行）
consistent_df <- df[TEXTURE_con == TEXTURE_tre]

# 4. 保存处理后的数据
fwrite(consistent_df, "data2_consistent_texture.csv", showProgress = TRUE)

# 5. 输出统计信息
cat("===== 土壤质地一致性分析 =====\n")
cat("原始数据行数:", original_rows, "\n")
cat("TEXTURE一致的行数:", consistent_count, "\n")
cat("TEXTURE不一致的行数:", inconsistent_count, "\n")
cat("不一致比例:", round(inconsistent_count/original_rows*100, 2), "%\n")
cat("\n处理后的数据已保存到: data2_consistent_texture.csv\n")

# 6. 可选：保存不一致的行以供分析
if (inconsistent_count > 0) {
  fwrite(inconsistent_rows, "inconsistent_texture_rows.csv")
  cat("不一致的行已保存到: inconsistent_texture_rows.csv\n")
  
  # 分析不一致的常见组合
  cat("\n===== 常见不一致组合 =====\n")
  top_combinations <- inconsistent_rows[, .N, by = .(TEXTURE_con, TEXTURE_tre)][order(-N)]
  print(head(top_combinations, 10))
}

# 7. 验证结果
cat("\n===== 结果验证 =====\n")
cat("处理后数据行数:", nrow(consistent_df), "\n")
cat("随机抽样验证:\n")
set.seed(123)
sample_rows <- sample(nrow(consistent_df), min(5, nrow(consistent_df)))
print(consistent_df[sample_rows, .(TEXTURE_con, TEXTURE_tre)])




############################################数据处理，填充SD空值
library(data.table)
library(readxl)

# 读取Excel文件
df <- read_excel("data-减雨变化01.xlsx")
setDT(df)  # 转换为data.table以提高处理效率

# 定义需要处理的均值列（将0值替换为NA）
mean_columns_to_clean <- c(
  "orgc_con_mean", "totc_con_mean", "SIC_combined_con_mean", "TN_con_mean", "pH_con_mean",
  "orgc_tre_mean", "totc_tre_mean", "SIC_combined_tre_mean", "TN_tre_mean", "pH_tre_mean"
)

# 将均值列中的0值替换为NA
for (col in mean_columns_to_clean) {
  # 计算0值的数量
  zero_count <- sum(df[[col]] == 0, na.rm = TRUE)
  
  # 替换0值为NA
  df[get(col) == 0, (col) := NA_real_]
  
  # 输出处理统计
  cat(sprintf("列 %s: 替换了 %d 个0值为NA\n", col, zero_count))
}

# 定义需要处理的列对（标准差列）
sd_columns <- c(
  "orgc_con_sd", "totc_con_sd", "SIC_combined_con_sd", "TN_con_sd", "pH_con_sd",
  "orgc_tre_sd", "totc_tre_sd", "SIC_combined_tre_sd", "TN_tre_sd", "pH_tre_sd"
)

# 对应的均值列
mean_columns <- c(
  "orgc_con_mean", "totc_con_mean", "SIC_combined_con_mean", "TN_con_mean", "pH_con_mean",
  "orgc_tre_mean", "totc_tre_mean", "SIC_combined_tre_mean", "TN_tre_mean", "pH_tre_mean"
)

# 处理每个标准差列
for (i in seq_along(sd_columns)) {
  sd_col <- sd_columns[i]
  mean_col <- mean_columns[i]
  
  # 计算需要替换的行索引（NA或0）
  replace_idx <- which(is.na(df[[sd_col]]) | df[[sd_col]] == 0)
  
  # 计算替换值（均值的1/10）
  # 注意：如果均值为NA，则标准差也会设为NA
  df[replace_idx, (sd_col) := ifelse(is.na(get(mean_col)), NA, get(mean_col) * 0.1)]
  
  # 输出处理统计
  cat(sprintf("列 %s: 替换了 %d 个值 (NA或0)\n", sd_col, length(replace_idx)))
}

# 保存处理后的数据
fwrite(df, "data2_processed_sd1.csv")

# 验证结果
cat("\n===== 处理结果验证 =====\n")

# 验证均值列0值处理
for (col in mean_columns_to_clean) {
  zero_count <- sum(df[[col]] == 0, na.rm = TRUE)
  na_count <- sum(is.na(df[[col]]))
  
  cat(sprintf("列 %s:\n", col))
  cat(sprintf("  - 0值数量: %d\n", zero_count))
  cat(sprintf("  - NA值数量: %d\n", na_count))
  
  if (zero_count > 0) {
    warning(sprintf("列 %s 仍有 %d 个0值", col, zero_count))
  }
}




