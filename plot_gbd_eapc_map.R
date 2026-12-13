# ==============================================================================
# 3. EAPC 地图绘图函数：先计算 1990-2021 EAPC，再复用地图格式
# ==============================================================================

plot_gbd_eapc_map <- function(data,
                                        target_measure = "ASPR per 100,000",
                                        target_metric = "Rate",
                                        start_year = 1990,
                                        end_year = 2021,
                                        join_col = "location_name") {
  
  message(paste0(">>> 1. 正在计算 EAPC: ", target_measure, " (", start_year, "-", end_year, ") ..."))
  
  # A. 筛选 1990-2021 年 ASR 数据
  eapc_raw <- data %>%
    filter(
      measure_name == target_measure,
      metric_name == target_metric,
      sex_name == "Both",
      age_name == "Age-standardized",
      year >= start_year,
      year <= end_year,
      !is.na(val),
      val > 0
    )
  
  if (nrow(eapc_raw) == 0) {
    stop("错误：筛选后数据为空！请检查 target_measure / metric_name / year / age_name。")
  }
  
  # B. 清洗国家名称
  message(paste0(">>> 2. 正在清洗国家名称 (使用列: ", join_col, ")..."))
  eapc_raw <- clean_gbd_names(eapc_raw, col_name = join_col)
  
  # C. 按国家计算 EAPC
  eapc_data <- eapc_raw %>%
    group_by(.data[[join_col]]) %>%
    group_modify(~{
      dat <- .x
      
      if (nrow(dat) < 5) {
        return(tibble(
          EAPC = NA_real_,
          EAPC_lower = NA_real_,
          EAPC_upper = NA_real_
        ))
      }
      
      fit <- lm(log(val) ~ year, data = dat)
      beta <- summary(fit)$coefficients["year", "Estimate"]
      se   <- summary(fit)$coefficients["year", "Std. Error"]
      
      tibble(
        EAPC       = (exp(beta) - 1) * 100,
        EAPC_lower = (exp(beta - 1.96 * se) - 1) * 100,
        EAPC_upper = (exp(beta + 1.96 * se) - 1) * 100
      )
    }) %>%
    ungroup()
  
  # D. EAPC 分段
  breaks_val <- quantile(
    eapc_data$EAPC,
    probs = seq(0, 1, length.out = 8),
    na.rm = TRUE
  )
  
  # 避免分位数重复导致 cut 报错
  breaks_val <- unique(breaks_val)
  
  if (length(breaks_val) < 4) {
    breaks_val <- pretty(eapc_data$EAPC, n = 7)
  }
  
  labels_val <- paste0(
    sprintf("%.2f", head(breaks_val, -1)),
    " to ",
    sprintf("%.2f", tail(breaks_val, -1))
  )
  
  eapc_data <- eapc_data %>%
    mutate(
      EAPC_cut = cut(
        EAPC,
        breaks = breaks_val,
        labels = labels_val,
        include.lowest = TRUE,
        right = TRUE
      )
    )
  
  # E. 合并地图
  world_map <- map_data("world")
  
  common_names <- intersect(unique(world_map$region), unique(eapc_data[[join_col]]))
  message(paste0(">>> 成功匹配到的国家数量: ", length(common_names)))
  
  if (length(common_names) < 10) {
    warning("警告：匹配到的国家非常少！请检查 join_col 或 clean_gbd_names()。")
    print(head(unique(eapc_data[[join_col]]), 10))
  }
  
  map_merged <- left_join(
    world_map,
    eapc_data,
    by = setNames(join_col, "region")
  ) %>%
    filter(!is.na(EAPC_cut))
  
  # F. 配色：低 EAPC 到高 EAPC
  my_colors <- rev(c(
    "#D32522",
    "#658D36",
    "#0088A5",
    "#765691",
    "#C87C7C",
    "#EAA07D",
    "#E3CA13"
  ))
  
  n_bins <- length(levels(eapc_data$EAPC_cut))
  my_colors_use <- my_colors[seq_len(n_bins)]
  
  message(">>> 3. 开始绘制 EAPC 地图...")
  
  # G. 主图
  fig <- ggplot(map_merged) +
    geom_polygon(
      aes(x = long, y = lat, group = group, fill = EAPC_cut),
      color = "black",
      linewidth = 0.1
    ) +
    scale_fill_manual(
      values = my_colors_use,
      na.value = "grey90",
      name = paste0("EAPC of ", target_measure, "\n(", start_year, "-", end_year, ", %)")
    ) +
    theme_void(base_family = "Times New Roman") +
    theme(
      legend.position = c(0.07, 0.35),
      legend.text = element_text(size = 11, family = "Times New Roman"),
      legend.title = element_text(size = 11, family = "Times New Roman")
    )
  
  # H. 局部图函数
  draw_inset <- function(xlim, ylim, title) {
    ggplot(map_merged) +
      geom_polygon(
        aes(x = long, y = lat, group = group, fill = EAPC_cut),
        color = "black",
        linewidth = 0.2
      ) +
      scale_fill_manual(values = my_colors_use, na.value = "grey90") +
      coord_cartesian(xlim = xlim, ylim = ylim) +
      labs(title = title) +
      theme_bw(base_family = "Times New Roman") +
      theme(
        legend.position = "none",
        axis.title = element_blank(),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(),
        plot.title = element_text(
          size = 13,
          hjust = 0.5,
          family = "Times New Roman"
        ),
        plot.margin = margin(1, 1, 1, 1)
      )
  }
  
  # I. 局部图
  p_carib   <- draw_inset(c(-92, -60), c(5, 27), "Caribbean")
  p_gulf    <- draw_inset(c(40, 60), c(15, 35), "Persian Gulf")
  p_balkan  <- draw_inset(c(12, 32), c(35, 50), "Balkan Peninsula")
  p_se_asia <- draw_inset(c(95, 125), c(-10, 15), "SE Asia")
  
  p_w_africa <- draw_inset(c(-18, 5), c(4, 20), "West Africa")
  p_emed     <- draw_inset(c(30, 40), c(28, 38), "E. Med")
  p_neurope  <- draw_inset(c(-10, 30), c(45, 65), "N. Europe")
  
  block_A <- (p_w_africa | p_emed) / p_neurope
  
  bottom_row <- p_carib + p_gulf + p_balkan + p_se_asia + block_A +
    plot_layout(ncol = 5, widths = c(1.5, 1, 1.1, 1.2, 1))
  
  final_plot <- fig / bottom_row +
    plot_layout(ncol = 1, heights = c(9, 3))
  
  return(final_plot)
}