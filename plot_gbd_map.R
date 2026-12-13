library(dplyr)
library(ggplot2)
library(patchwork)
library(mapdata)
library(stringr)

# ==============================================================================
# 1. 核心清洗函数 (包含改名 + 岛屿拆分)
# ==============================================================================
clean_gbd_names <- function(df, col_name = "location_name") {
  # 确保列名存在
  if(!col_name %in% colnames(df)) {
    stop(paste0("错误：你的数据中找不到列名 '", col_name, "'。请检查 colnames(data2)。"))
  }
  
  df_renamed <- df %>%
    mutate(!!sym(col_name) := case_when(
      !!sym(col_name) == "United States of America" ~ "USA",
      !!sym(col_name) == "Russian Federation" ~ "Russia",
      !!sym(col_name) == "United Kingdom" ~ "UK",
      !!sym(col_name) == "Congo" ~ "Republic of Congo",
      !!sym(col_name) == "Democratic Republic of the Congo" ~ "Democratic Republic of the Congo",
      !!sym(col_name) == "Iran (Islamic Republic of)" ~ "Iran",
      !!sym(col_name) == "Democratic People's Republic of Korea" ~ "North Korea",
      !!sym(col_name) == "Taiwan (Province of China)" ~ "Taiwan",
      !!sym(col_name) == "Republic of Korea" ~ "South Korea",
      !!sym(col_name) == "United Republic of Tanzania" ~ "Tanzania",
      !!sym(col_name) == "Bolivia (Plurinational State of)" ~ "Bolivia",
      !!sym(col_name) == "Venezuela (Bolivarian Republic of)" ~ "Venezuela",
      !!sym(col_name) == "Czechia" ~ "Czech Republic",
      !!sym(col_name) == "Republic of Moldova" ~ "Moldova",
      !!sym(col_name) == "Viet Nam" ~ "Vietnam",
      !!sym(col_name) == "Lao People's Democratic Republic" ~ "Laos",
      !!sym(col_name) == "Syrian Arab Republic" ~ "Syria",
      !!sym(col_name) == "North Macedonia" ~ "Macedonia", 
      !!sym(col_name) == "Micronesia (Federated States of)" ~ "Micronesia",
      !!sym(col_name) == "Cabo Verde" ~ "Cape Verde",
      !!sym(col_name) == "United States Virgin Islands" ~ "Virgin Islands",
      !!sym(col_name) == "Côte d'Ivoire" ~ "Ivory Coast",
      !!sym(col_name) == "Eswatini" ~ "Swaziland",
      !!sym(col_name) == "Brunei Darussalam" ~ "Brunei",
      TRUE ~ !!sym(col_name)
    ))
  
  # 岛屿拆分逻辑
  split_map <- list(
    "Trinidad and Tobago"              = c("Trinidad", "Tobago"),
    "Antigua and Barbuda"              = c("Antigua", "Barbuda"), 
    "Saint Kitts and Nevis"            = c("Saint Kitts", "Nevis"),
    "Saint Vincent and the Grenadines" = c("Saint Vincent", "Grenadines")
  )
  
  for (orig_name in names(split_map)) {
    target_row <- df_renamed %>% filter(!!sym(col_name) == orig_name)
    if (nrow(target_row) > 0) {
      df_renamed <- df_renamed %>% filter(!!sym(col_name) != orig_name)
      part1 <- target_row %>% mutate(!!sym(col_name) := split_map[[orig_name]][1])
      part2 <- target_row %>% mutate(!!sym(col_name) := split_map[[orig_name]][2])
      df_renamed <- bind_rows(df_renamed, part1, part2)
    }
  }
  return(df_renamed)
}

# ==============================================================================
# 2. 终极绘图函数 (带 Debug 功能)
# ==============================================================================
generate_final_gbd_map <- function(data, 
                                   target_measure = "Prevalence", 
                                   target_metric = "Rate",
                                   target_year = 2021,
                                   join_col = "location_name") { # 【关键】这里增加列名参数
  
  message(paste0(">>> 1. 正在筛选数据: ", target_measure, " (", target_year, ") ..."))
  
  # A. 筛选数据
  plot_data <- data %>%
    filter(measure_name == target_measure,
           year == target_year,
           sex_name == "Both",
           metric_name == target_metric,
           age_name == "Age-standardized")
  
  if(nrow(plot_data) == 0) stop("错误：筛选后数据为空！请检查 measure_name/metric_name/year 是否正确。")
  
  # B. 清洗国家名称
  message(paste0(">>> 2. 正在清洗国家名称 (使用列: ", join_col, ")..."))
  plot_data <- clean_gbd_names(plot_data, col_name = join_col)
  
  # C. 计算颜色分段
  breaks_val <- quantile(plot_data$val, probs = seq(0, 1, length.out = 8), na.rm = TRUE)
  labels_val <- c()
  for(i in 1:(length(breaks_val)-1)) labels_val[i] <- paste0(round(breaks_val[i], 1), " - ", round(breaks_val[i+1], 1))
  
  plot_data <- plot_data %>%
    mutate(val_cut = cut(val, breaks = breaks_val, labels = labels_val, include.lowest = TRUE, right = TRUE))
  
  # D. 合并地图 (带 Debug 信息)
  world_map <- map_data('world')
  
  # 【诊断步骤】检查是否有匹配
  common_names <- intersect(unique(world_map$region), unique(plot_data[[join_col]]))
  message(paste0(">>> 成功匹配到的国家数量: ", length(common_names)))
  
  if(length(common_names) < 10) {
    warning("警告：匹配到的国家非常少！这通常意味着列名 join_col 不对，或者改名逻辑没生效。")
    print(head(unique(plot_data[[join_col]]), 10)) # 打印前10个名字看看
  }
  
  # 执行合并
  # 注意：这里动态使用了 join_col 参数
  map_merged <- left_join(world_map, plot_data, by = setNames(join_col, "region")) |>
    filter(val != "NA")
  
  # E. 绘图
  message(">>> 3. 开始绘图...")
  my_colors <- rev(c(
    "#D32522",
    "#658D36",
    "#0088A5",
    "#765691",
    "#C87C7C",
    "#EAA07D",
    "#E3CA13"
  ))
  
  # 主图
  fig <- ggplot(map_merged) +
    geom_polygon(aes(x = long, y = lat, group = group, fill = val_cut), color = "black", linewidth = 0.1) +
    scale_fill_manual(values = my_colors, na.value = "grey90", name = paste0(target_measure, "\n(", target_metric, ")")) +
    theme_void() +
    theme(legend.position = c(0.05, 0.35), legend.text = element_text(size = 11,family='Times New Roman'), 
          legend.title = element_text(size = 11,family='Times New Roman'))
  
  # 局部图函数
  draw_inset <- function(xlim, ylim, title) {
    ggplot(map_merged) +
      geom_polygon(aes(x = long, y = lat, group = group, fill = val_cut), color = "black", linewidth = 0.2) +
      scale_fill_manual(values = my_colors, na.value = "grey90") +
      theme_bw() + coord_cartesian(xlim = xlim, ylim = ylim) + labs(title = title) +
      theme(legend.position = "none", axis.title = element_blank(), axis.text = element_blank(),
            axis.ticks = element_blank(), panel.grid = element_blank(),
            plot.title = element_text(size = 13,  hjust = 0.5),
            axis.title.x = element_blank(), #取消x轴标题
            axis.text.x = element_blank(), #取消x轴标签
            axis.ticks.x = element_blank(), #取消x轴刻度标
            axis.title.y = element_blank(), #取消y轴标题
            axis.text.y = element_blank(), #取消y轴标签
            axis.ticks.y = element_blank(), #取消y轴刻度标
            plot.margin = margin(1,1,1,1)) +ggplot_themes(text_size = 13)
    
  }
  
  # 生成局部图
  p_carib   <- draw_inset(c(-92,-60), c(5,27), "Caribbean")
  p_gulf    <- draw_inset(c(40,60), c(15,35), "Persian Gulf")
  p_balkan  <- draw_inset(c(12,32), c(35,50), "Balkan Peninsula")
  p_se_asia <- draw_inset(c(95,125), c(-10,15), "SE Asia")
  
  # 复杂的 A 部分拼图
  p_w_africa <- draw_inset(c(-18,5), c(4,20), "West Africa")
  p_emed     <- draw_inset(c(30,40), c(28,38), "E. Med")
  p_neurope  <- draw_inset(c(-10,30), c(45,65), "N. Europe")
  
  # 拼图逻辑 (复刻你的原始布局)
  block_A <- (p_w_africa | p_emed) / p_neurope
  bottom_row <- p_carib + p_gulf + p_balkan + p_se_asia + block_A + 
    plot_layout(ncol = 5, widths = c(1.5, 1, 1.1, 1.2, 1))
  
  final_plot <- fig / bottom_row + plot_layout(ncol = 1, heights = c(9, 3))
  
  return(final_plot)
}

