
library(dplyr)
library(stringr)
library(forestploter)
library(grid)
library(gtable)

plot_mr_forest_new <- function(data, xlim = NULL, legend_position = "top",
                               outcome_width = 2.5, outcome_wrap = 36) {
  
  fmt_ci <- function(b, se) {
    ifelse(is.finite(b) & is.finite(se),
           sprintf("%.2f (%.2f – %.2f)", b, b-1.96*se, b+1.96*se), "")
  }
  
  fmt_p <- function(p) {
    ifelse(!is.finite(p), "",
           ifelse(p < 0.001, sprintf("%.2e", p), sprintf("%.3f", p)))
  }
  
  cat_order <- c(
    "Arthropathies (M00-M25)",
    "Systemic connective tissue disorders (M30-M36)",
    "Dorsopathies (M40-M54)",
    "Soft tissue disorders (M60-M79)",
    "Osteopathies and chondropathies (M80-M94)"
  )
  
  if (anyDuplicated(data[c("exposure", "outcome")])) {
    stop("存在重复的 exposure-outcome 组合。")
  }
  
  d0 <- data |>
    mutate(
      method_primary = as.character(method_primary),
      method_LD001 = as.character(method_LD001),
      Major_Category = trimws(as.character(Major_Category)),
      .row = row_number(),
      same_wald = coalesce(
        method_primary == "Wald ratio" &
          method_LD001 == "Wald ratio" &
          nsnp_primary == 1 & nsnp_LD001 == 1 &
          source_primary == source_LD001 &
          abs(b_primary-b_LD001) < 1e-10 &
          abs(se_primary-se_LD001) < 1e-10 &
          abs(p_primary-p_LD001) < 1e-10,
        FALSE
      )
    )
  
  # Primary analysis
  primary_rows <- d0 |>
    filter(method_primary %in% c("LD-adjusted IVW", "Wald ratio"),
           is.finite(b_primary), is.finite(se_primary)) |>
    transmute(
      exposure, outcome, phenotype, Major_Category, PH4, .row,
      method = method_primary,
      b = b_primary, se = se_primary, p = p_primary,
      method_order = 1L
    )
  
  # LD r² < 0.01
  ld001_rows <- d0 |>
    filter(method_LD001 %in% c("Inverse variance weighted", "Wald ratio"),
           is.finite(b_LD001), is.finite(se_LD001),
           !(method_LD001 == "Wald ratio" & same_wald)) |>
    transmute(
      exposure, outcome, phenotype, Major_Category, PH4, .row,
      method = if_else(method_LD001 == "Inverse variance weighted",
                       "LD r² < 0.01 IVW", "Wald ratio"),
      b = b_LD001, se = se_LD001, p = p_LD001,
      method_order = 2L
    )
  
  plot_long <- bind_rows(primary_rows, ld001_rows) |>
    mutate(
      Beta_text = paste0(method, ": ", fmt_ci(b, se)),
      P_text = fmt_p(p),
      is_group = FALSE,
      pair_key = paste(exposure, outcome, sep = "\r")
    )
  
  # 疾病分类行
  group_rows <- plot_long |>
    distinct(Major_Category) |>
    transmute(
      exposure = NA_character_, outcome = NA_character_,
      phenotype = NA_character_, Major_Category,
      PH4 = NA_real_, .row = NA_integer_,
      method = NA_character_, b = NA_real_, se = NA_real_,
      p = NA_real_, method_order = 0L,
      Beta_text = "", P_text = "",
      is_group = TRUE, pair_key = NA_character_
    )
  
  cat_order <- unique(c(cat_order, setdiff(unique(plot_long$Major_Category), cat_order)))
  
  d <- bind_rows(plot_long, group_rows) |>
    mutate(
      Major_Category = factor(Major_Category, levels = cat_order),
      Category_label = str_remove(as.character(Major_Category), "\\s*\\([^)]*\\)$")
    ) |>
    arrange(Major_Category, desc(is_group), .row, method_order) |>
    mutate(
      .plot_row = row_number(),
      pair_last = !is_group & (is.na(lead(pair_key)) | lead(pair_key) != pair_key),
      Exposure = "",
      Outcome = if_else(is_group, Category_label, ""),
      PH4_text = "",
      LCL = b - 1.96*se,
      UCL = b + 1.96*se,
      est_LDadj = if_else(!is_group & method == "LD-adjusted IVW", b, NA_real_),
      est_LD001 = if_else(!is_group & method == "LD r² < 0.01 IVW", b, NA_real_),
      est_Wald = if_else(!is_group & method == "Wald ratio", b, NA_real_),
      lower_LDadj = if_else(method == "LD-adjusted IVW", LCL, NA_real_),
      upper_LDadj = if_else(method == "LD-adjusted IVW", UCL, NA_real_),
      lower_LD001 = if_else(method == "LD r² < 0.01 IVW", LCL, NA_real_),
      upper_LD001 = if_else(method == "LD r² < 0.01 IVW", UCL, NA_real_),
      lower_Wald = if_else(method == "Wald ratio", LCL, NA_real_),
      upper_Wald = if_else(method == "Wald ratio", UCL, NA_real_)
    )
  
  # 每个pair的合并信息
  pair_labels <- d |>
    filter(!is_group) |>
    group_by(pair_key) |>
    summarise(
      row_start = min(.plot_row),
      row_end = max(.plot_row),
      exposure = first(exposure),
      outcome = str_wrap(first(coalesce(phenotype, outcome)), outcome_wrap),
      PH4 = first(PH4),
      .groups = "drop"
    )
  
  plot_table <- d |>
    transmute(
      Exposure, Outcome,
      `MR estimates` = strrep(" ", 28),
      `β (95% CI)` = Beta_text,
      `P value` = P_text,
      `PP.H4` = PH4_text
    )
  
  # 坐标范围
  if (is.null(xlim)) {
    values <- c(d$LCL, d$UCL, 0)
    values <- values[is.finite(values)]
    xlim <- range(pretty(range(values), n = 5))
  }
  
  ticks_at <- pretty(xlim, n = 5)
  ticks_at <- sort(unique(c(ticks_at[ticks_at >= xlim[1] & ticks_at <= xlim[2]],
                            if (0 >= xlim[1] && 0 <= xlim[2]) 0)))
  
  # 森林图主题
  tm <- forest_theme(
    base_size = 10,
    base_family = "Times New Roman",
    ci_pch = c(16, 17, 15),
    ci_col = rev(c("#658D36", "#0088A5", "#D32522")),
    ci_fill = rev(c("#658D36", "#0088A5", "#D32522")),
    ci_lwd = 2,
    ci_Theight = 0,
    refline_gp = gpar(lwd = 1, col = "black"),
    legend_name = "MR method",
    legend_value = c("LD-adjusted IVW", "LD r² < 0.01 IVW", "Wald ratio"),
    legend_position = legend_position,
    core = list(
      fg_params = list(hjust = 0.5, x = 0.5),
      bg_params = list(fill = "white")
    ),
    colhead = list(
      fg_params = list(fontface = "bold", hjust = 0.5, x = 0.5)
    )
  )
  
  p <- forest(
    data = plot_table,
    est = list(d$est_LDadj, d$est_LD001, d$est_Wald),
    lower = list(d$lower_LDadj, d$lower_LD001, d$lower_Wald),
    upper = list(d$upper_LDadj, d$upper_LD001, d$upper_Wald),
    ci_column = 3,
    sizes = 0.6,
    nudge_y = 0,
    ref_line = 0,
    x_trans = "none",
    xlim = xlim,
    ticks_at = ticks_at,
    xlab = "Beta (95% CI)",
    theme = tm
  )
  
  # 疾病分类标题
  group_idx <- which(d$is_group)
  
  if (length(group_idx)) {
    p <- edit_plot(
      p, row = group_idx, col = 2, which = "text",
      gp = gpar(fontface = "bold", col = "black", hjust = 0.5, x = 0.5)
    )
    p <- edit_plot(
      p, row = group_idx, which = "background",
      gp = gpar(fill = "grey98")
    )
  }
  
  # 分隔线
  p <- add_border(p, part = "header", row = c(0, 1),
                  where = "bottom", gp = gpar(lwd = 1.2))
  
  for (i in seq_len(nrow(d))) {
    if (d$is_group[i] || d$pair_last[i]) {
      p <- add_border(
        p, part = "body", row = i, where = "bottom",
        gp = gpar(lwd = if (d$is_group[i]) 0.9 else 0.5,
                  col = if (d$is_group[i]) "grey75" else "grey85")
      )
    }
  }
  
  # 获取gtable布局
  core <- p$layout[grepl("^core-fg", p$layout$name), , drop = FALSE]
  body_t <- sort(unique(core$t))
  body_l <- sort(unique(core$l))
  
  if (length(body_t) != nrow(d) || length(body_l) != ncol(plot_table)) {
    stop("森林图布局与数据行列不匹配，请检查forestploter版本。")
  }
  
  # 单独设置Outcome列宽度
  p$widths[body_l[2]] <- unit(outcome_width, "in")
  
  # 跨行合并并居中显示
  add_span_cell <- function(plot, label, r1, r2, col) {
    if (length(label) == 0 || is.na(label) || !nzchar(label)) return(plot)
    
    l <- body_l[col]
    r <- max(core$r[core$l == l])
    
    gtable_add_grob(
      plot,
      grobs = textGrob(
        label, x = unit(0.5, "npc"), y = unit(0.5, "npc"),
        just = "centre",
        gp = gpar(fontfamily = "Times New Roman", fontsize = 10, lineheight = 1.05)
      ),
      t = body_t[r1], b = max(core$b[core$t == body_t[r2]]),
      l = l, r = r, z = Inf, clip = "off"
    )
  }
  
  for (i in seq_len(nrow(pair_labels))) {
    r1 <- pair_labels$row_start[i]
    r2 <- pair_labels$row_end[i]
    
    p <- add_span_cell(p, pair_labels$exposure[i], r1, r2, 1)
    p <- add_span_cell(p, pair_labels$outcome[i], r1, r2, 2)
    p <- add_span_cell(
      p, if (is.finite(pair_labels$PH4[i])) sprintf("%.3f", pair_labels$PH4[i]) else "",
      r1, r2, 6
    )
  }
  
  return(p)
}
