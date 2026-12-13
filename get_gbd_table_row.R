library(dplyr)
library(tidyr)
library(stringr)

# ==============================================================================
# 2. 核心功能函数封装
# ==============================================================================

#' 格式化输出函数: 12.3 (10.1-14.5)
#' @param val 数值
#' @param lower 下限
#' @param upper 上限
#' @param digits 小数位数
format_ui <- function(val, lower, upper, digits = 1) {
  # 统一保留小数位
  v <- formatC(round(val, digits), format = "f", digits = digits)
  l <- formatC(round(lower, digits), format = "f", digits = digits)
  u <- formatC(round(upper, digits), format = "f", digits = digits)
  
  # 拼接字符串
  paste0(v, " (", l, "-", u, ")")
}

#' GBD 核心分析函数
#' @param data GBD 原始数据集 (data1)
#' @param measure_target 目标指标: "Prevalence", "Incidence", "Deaths", "DALYs..."
#' @param start_year 起始年份 (默认 1990)
#' @param end_year 终止年份 (默认 2021)
#' @param location_list 地区列表
#' @param target_sex 性别 (默认 "Both")
#' 
get_gbd_table_row <- function(data, 
                              measure_target, 
                              start_year = 1990, 
                              end_year = 2021, 
                              location_list = target_locations,
                              target_sex = "Both") {
  
  message(paste("Processing:", measure_target, "..."))
  
  # A. 数据筛选
  sub_data <- data %>%
    filter(
      str_detect(measure_name, measure_target),
      sex_name == target_sex,
      location_name %in% location_list
    )
  
  # B. 提取 Number (绝对数)
  df_num <- sub_data %>%
    filter(metric_name == "Number", age_name == "All ages") %>%
    filter(year %in% c(start_year, end_year)) %>%
    # 如果 val 为空或 NA，防止报错
    mutate(formatted = if_else(is.na(val), "NA", format_ui(val, lower, upper, digits = 1))) %>%
    select(location_name, year, formatted) %>%
    pivot_wider(names_from = year, values_from = formatted, names_prefix = "Number_")
  
  # C. 提取 Rate (标准化率)
  df_rate <- sub_data %>%
    filter(metric_name == "Rate", age_name == "Age-standardized") %>%
    filter(year %in% c(start_year, end_year)) %>%
    mutate(formatted = if_else(is.na(val), "NA", format_ui(val, lower, upper, digits = 1))) %>%
    select(location_name, year, formatted) %>%
    pivot_wider(names_from = year, values_from = formatted, names_prefix = "ASR_")
  
  # D. 计算 EAPC (核心修正部分)
  # -------------------------------------------------------------
  eapc_data <- sub_data %>%
    filter(metric_name == "Rate", age_name == "Age-standardized") %>%
    filter(year >= start_year & year <= end_year) %>%
    # 【关键修正1】: 过滤掉 val <= 0 的行，防止 log(0) = -Inf 导致模型崩溃
    filter(val > 0) 
  
  df_eapc <- eapc_data %>%
    group_by(location_name) %>%
    # 使用 Base R 方法直接提取系数，比 broom 更稳健
    summarise(
      fit_data = list(cur_data()), # 临时存储当前组数据
      .groups = "drop"
    ) %>%
    mutate(
      res = purrr::map(fit_data, function(df) {
        # 线性回归: ln(ASR) ~ Year
        mod <- lm(log(df$val) ~ df$year)
        mod_sum <- summary(mod)
        
        # 提取系数
        # 检查是否成功拟合且包含 year 项
        if (nrow(mod_sum$coefficients) >= 2) {
          beta <- mod_sum$coefficients[2, 1]      # 斜率 Estimate
          se   <- mod_sum$coefficients[2, 2]      # 标准误 Std. Error
          
          # EAPC 公式
          est <- 100 * (exp(beta) - 1)
          low <- 100 * (exp(beta - 1.96 * se) - 1)
          high <- 100 * (exp(beta + 1.96 * se) - 1)
          
          return(format_ui(est, low, high, digits = 2))
        } else {
          return("NA")
        }
      })
    ) %>%
    mutate(EAPC_95CI = as.character(res)) %>% # 确保是字符型
    select(location_name, EAPC_95CI)
  
  # E. 合并
  final_df <- df_num %>%
    left_join(df_rate, by = "location_name") %>%
    left_join(df_eapc, by = "location_name") %>%
    mutate(Measure = measure_target) %>%
    select(Measure, location_name, everything()) %>%
    mutate(location_name = factor(location_name, levels = location_list)) %>%
    arrange(location_name)
  
  return(final_df)
}