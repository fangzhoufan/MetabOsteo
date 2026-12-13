plot_mr_forest <- function(data) {
  
  # 数据整理
  d <- data %>%
    left_join(
      Finngen %>% distinct(phenocode, .keep_all = TRUE) %>%
        select(phenocode, phenotype),
      by = c("outcome" = "phenocode")
    ) %>%
    arrange(match(trait, trait_order), outcome) %>%
    mutate(
      Exposure = coalesce(unname(trait_labels[trait]), trait),
      Outcome = str_wrap(coalesce(phenotype, outcome), 40),
      
      OR_Meta = exp(b_Meta),
      LCL_Meta = exp(b_Meta - 1.96 * se_Meta),
      UCL_Meta = exp(b_Meta + 1.96 * se_Meta),
      
      OR_UKB = exp(b_UKB),
      LCL_UKB = exp(b_UKB - 1.96 * se_UKB),
      UCL_UKB = exp(b_UKB + 1.96 * se_UKB),
      
      OR_text = sprintf(
        "Meta: %.2f (%.2f–%.2f)\nUKB:  %.2f (%.2f–%.2f)",
        OR_Meta, LCL_Meta, UCL_Meta,
        OR_UKB, LCL_UKB, UCL_UKB
      )
    )
  
  # 表格
  plot_table <- d %>%
    transmute(
      Exposure,
      Outcome,
      `MR estimates` = "                         ",
      `OR (95% CI)` = OR_text
    )
  
  # 统一样式
  tm <- forest_theme(
    base_size = 11,
    base_family = "Times New Roman",
    ci_pch = c(15, 16),
    ci_col = c("#D32522", "#0088A5"),
    ci_fill = c("#D32522", "#0088A5"),
    ci_lwd = 3,
    ci_Theight = 0,
    refline_gp = gpar(lwd = 1, col = "black"),
    legend_name = "IVW source",
    legend_value = c("Meta IVW", "UKB IVW"),
    legend_position = "top",
    core = list(
      fg_params = list(hjust = 0.5, x = 0.5),
      bg_params = list(fill = "white")
    ),
    colhead = list(
      fg_params = list(fontface = "bold", hjust = 0.5, x = 0.5)
    )
  )
  
  # 森林图
  p <- forest(
    data = plot_table,
    est = list(d$OR_Meta, d$OR_UKB),
    lower = list(d$LCL_Meta, d$LCL_UKB),
    upper = list(d$UCL_Meta, d$UCL_UKB),
    ci_column = 3,
    sizes = 0.6,
    nudge_y = 0.4,
    ref_line = 1,
    x_trans = "log",
    xlim = c(
      min(0.8, min(d$LCL_Meta, d$LCL_UKB, na.rm = TRUE) * 0.95),
      max(3.3, max(d$UCL_Meta, d$UCL_UKB, na.rm = TRUE) * 1.05)
    ),
    ticks_at = c(0.8, 1, 1.5, 2, 3),
    xlab = "Odds ratio (95% CI)",
    theme = tm
  )
  
  # 表头及行分隔线
  p <- add_border(
    p, part = "header", row = c(0,1),
    where = "bottom", gp = gpar(lwd = 1.2)
  )
  
  for (i in seq_len(nrow(d))) {
    p <- add_border(
      p, part = "body", row = i,
      where = "bottom", gp = gpar(lwd = 0.5, col = "grey85")
    )
  }
  
  return(p)
}