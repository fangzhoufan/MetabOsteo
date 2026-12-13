library(tidyverse)
library(patchwork)

# 1. 样式与配色
color_palette <- c(
  "Positive" = "#D32522",
  "Not Sig" = "grey80",
  "Negative" = "#0088A5"
)

my_theme <- theme_classic() +
  theme(
    text = element_text(family = "Times New Roman", size = 13),
    strip.text.x = element_text(size = 14, family = "Times New Roman", color = "black"),
    strip.background.x = element_rect(color = "black", linewidth = 0.8),
    axis.text.y = element_text(size = 12, family = "Times New Roman", color = "black"),
    axis.text.x = element_text(size = 12, family = "Times New Roman", color = "black")
  )

# 2. 绘图函数
generate_plots <- function(long_data, p_threshold = p_threshold) {
  
  wide_data <- long_data %>%
    select(trait1, trait2, rg, rg_p, source) %>%
    pivot_wider(names_from = source, values_from = c(rg, rg_p), names_sep = "_")
  
  plot_list <- list()
  trait_list <- unique(long_data$trait1)
  
  # 固定颜色图例
  all_levels <- c("Positive", "Not Sig", "Negative")
  
  fixed_legend <- function() {
    scale_color_manual(
      name = "LDSC",
      values = color_palette,
      limits = all_levels,
      breaks = all_levels,
      labels = all_levels,
      drop = FALSE,
      guide = guide_legend(
        override.aes = list(size = 3, alpha = 1)
      )
    )
  }
  
  # 固定形状图例
  fixed_shape <- function() {
    scale_shape_manual(
      name = "Bonferroni",
      values = c("TRUE" = 17, "FALSE" = 16),
      breaks = c("TRUE", "FALSE"),
      labels = c("TRUE", "FALSE"),
      drop = FALSE,
      guide = guide_legend(
        override.aes = list(size = 3, color = "black")
      )
    )
  }
  
  for (t in trait_list) {
    
    sub_df <- wide_data %>% filter(trait1 == t)
    
    has_meta <- "rg_Meta" %in% names(sub_df) && sum(!is.na(sub_df$rg_Meta)) > 0
    has_ukb <- "rg_Ukb" %in% names(sub_df) && sum(!is.na(sub_df$rg_Ukb)) > 0
    
    p <- NULL
    
    # 模式 A：Meta vs UKB 散点图
    if (has_meta && has_ukb) {
      
      plot_df <- sub_df %>%
        filter(!is.na(rg_Meta) & !is.na(rg_Ukb)) %>%
        mutate(
          sig = !is.na(rg_p_Meta) & !is.na(rg_p_Ukb) &
            rg_p_Meta < p_threshold & rg_p_Ukb < p_threshold,
          class = case_when(
            sig & rg_Meta > 0 & rg_Ukb > 0 ~ "Positive",
            sig & rg_Meta < 0 & rg_Ukb < 0 ~ "Negative",
            TRUE ~ "Not Sig"
          ),
          class = factor(class, levels = all_levels)
        )
      
      if (nrow(plot_df) == 0) next
      
      x_min <- min(plot_df$rg_Meta, na.rm = TRUE)
      y_max <- max(plot_df$rg_Ukb, na.rm = TRUE)
      line_height <- diff(range(plot_df$rg_Ukb, na.rm = TRUE)) * 0.15
      if (line_height == 0) line_height <- 0.1
      
      p <- ggplot(plot_df, aes(x = rg_Meta, y = rg_Ukb, color = class)) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
        geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
        geom_abline(slope = 1, intercept = 0, linetype = "dotted", color = "grey50") +
        geom_point(aes(shape = sig), size = 3, alpha = 1, show.legend = TRUE) +
        geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 0.5) +
        fixed_legend() +
        fixed_shape() +
        labs(x = "Meta rg", y = "Ukb rg") +
        facet_grid(~trait1) +
        my_theme
      
      current_y <- y_max
      for (lbl in c("Positive", "Negative")) {
        n <- sum(as.character(plot_df$class) == lbl)
        if (n > 0) {
          p <- p + annotate(
            "text", x = x_min, y = current_y,
            label = paste0(lbl, ": ", n),
            color = color_palette[lbl], hjust = 0, vjust = 1,
            fontface = "bold", family = "Times New Roman"
          )
          current_y <- current_y - line_height
        }
      }
      
    } else {
      
      # 模式 B：单来源火山图
      col_rg <- if (has_meta) "rg_Meta" else "rg_Ukb"
      col_p <- if (has_meta) "rg_p_Meta" else "rg_p_Ukb"
      
      plot_df <- sub_df %>%
        rename(eff = !!sym(col_rg), pval = !!sym(col_p)) %>%
        filter(!is.na(eff) & !is.na(pval)) %>%
        mutate(
          logP = -log10(pval),
          sig = pval < p_threshold,
          class = case_when(
            sig & eff > 0 ~ "Positive",
            sig & eff < 0 ~ "Negative",
            TRUE ~ "Not Sig"
          ),
          class = factor(class, levels = all_levels)
        )
      
      if (nrow(plot_df) == 0) next
      
      x_min <- min(plot_df$eff, na.rm = TRUE)
      y_max <- max(plot_df$logP, na.rm = TRUE)
      line_height <- diff(range(plot_df$logP, na.rm = TRUE)) * 0.15
      if (line_height == 0) line_height <- 1
      
      p <- ggplot(plot_df, aes(x = eff, y = logP, color = class)) +
        geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
        geom_hline(yintercept = -log10(p_threshold), linetype = "dashed", color = "grey60") +
        geom_point(aes(shape = sig), size = 3, alpha = 1, show.legend = TRUE) +
        fixed_legend() +
        fixed_shape() +
        facet_grid(~trait1) +
        labs(x = "Meta rg", y = "-log10(P)") +
        my_theme
      
      current_y <- y_max
      for (lbl in c("Positive", "Negative")) {
        n <- sum(as.character(plot_df$class) == lbl)
        if (n > 0) {
          p <- p + annotate(
            "text", x = x_min, y = current_y,
            label = paste0(lbl, ": ", n),
            color = color_palette[lbl], hjust = 0, vjust = 1,
            fontface = "bold", family = "Times New Roman"
          )
          current_y <- current_y - line_height
        }
      }
    }
    
    if (!is.null(p)) plot_list[[t]] <- p
  }
  
  return(plot_list)
}