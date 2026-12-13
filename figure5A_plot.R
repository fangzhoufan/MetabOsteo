plot_drug_orthopedic_bubble <- function(df, positive, category_map = NULL, bonf = 0.05/234) {
  library(dplyr); library(tidyr); library(ggplot2)
  
  targets <- c("HMGCR","NPC1L1","PCSK9","APOB","PPARA","ANGPTL3","APOC3","CETP",
               "SLC5A2","GLP1R","ABCC8/KCNJ11","PPARG","CACNA1C","CACNA1D","CACNB2","SLC12A1")
  types <- c(rep("Lipid-\nlowering",8),rep("Glucose-\nlowering",4),rep("Antihyper-\ntensive",4))
  info <- tibble(target = targets, metabolic_type = types)
  
  cats <- c("Infectious arthropathies","Inflammatory polyarthropathies","Osteoarthritis","Other joint disorders",
            "Systemic connective tissue disorders","Deforming dorsopathies","Spondylopathies","Other dorsopathies",
            "Disorders of muscles","Disorders of synovium and tendon","Other soft tissue disorders",
            "Disorders of bone density and structure","Other osteopathies","Chondropathies",
            "Other musculoskeletal disorders","CHD","T2DM","Hypertension")
  groups <- c(rep("Arthropathies",4),"Others",rep("Dorsopathies",3),rep("Soft tissue\ndisorders",3),
              rep("Osteopathies &\nChondropathies",3),"Others",rep("Positive\nControl",3))
  dict <- tibble(label = cats, icd10_main = groups)
  major_order <- c("Arthropathies","Dorsopathies","Soft tissue\ndisorders",
                   "Osteopathies &\nChondropathies","Others","Positive\nControl")
  
  if (!"Sub_Category" %in% names(df)) {
    if (is.null(category_map)) stop("请提供outcome与Sub_Category的对应表")
    df <- left_join(df, category_map |> distinct(outcome, Sub_Category), by = "outcome")
  }
  
  prep <- function(x) x |>
    filter(method %in% c("LD-adjusted IVW","Wald ratio"), is.finite(pval), is.finite(b)) |>
    mutate(exposure = trimws(gsub("\\s+", " ", exposure)),
           target = if_else(exposure %in% c("ABCC8","KCNJ11"), "ABCC8/KCNJ11", exposure)) |>
    arrange(desc(exposure == "ABCC8"), desc(method == "Inverse variance weighted")) |>
    group_by(target, source, outcome) |> slice(1) |> ungroup()
  
  msk <- prep(df); pc <- prep(positive)
  source_map <- msk |> group_by(target) |>
    summarise(primary_source = if_else("Meta" %in% source, "Meta", "UKB"), .groups = "drop")
  msk <- msk |> inner_join(source_map, by = "target") |> filter(source == primary_source)
  pc <- pc |> inner_join(source_map, by = "target") |>
    group_by(target, outcome) |> arrange(desc(source == primary_source), .by_group = TRUE) |>
    slice(1) |> ungroup()
  
  msk <- msk |> mutate(label = trimws(sub("\\s*\\(.*$", "", Sub_Category))) |>
    left_join(dict, by = "label") |> left_join(info, by = "target")
  if (any(is.na(msk$icd10_main))) warning("存在未匹配的MSK亚类：", paste(unique(msk$Sub_Category[is.na(msk$icd10_main)]), collapse = "; "))
  
  summary_all <- msk |> summarise(n_targets = n_distinct(target), n_pairs = n(),
                                  n_nominal = sum(pval < 0.05), n_bonf = sum(pval < bonf),
                                  n_positive = sum(pval < bonf & b > 0), n_negative = sum(pval < bonf & b < 0))
  summary_target <- msk |> group_by(metabolic_type, target) |>
    summarise(source = first(source), n_pairs = n(), n_nominal = sum(pval < 0.05),
              n_bonf = sum(pval < bonf), .groups = "drop")
  summary_category <- msk |> group_by(icd10_main, label) |>
    summarise(n_nominal = sum(pval < 0.05), n_bonf = sum(pval < bonf), .groups = "drop")
  
  msk_bubble <- msk |> filter(pval < bonf, !is.na(icd10_main)) |>
    group_by(target, label, icd10_main, metabolic_type) |>
    summarise(total = n(), proportion_positive = mean(b > 0), .groups = "drop")
  
  pc_bubble <- pc |> mutate(label = case_when(outcome == "CHD" ~ "CHD",
                                              outcome == "T2DM (FinnGen)" ~ "T2DM", 
                                              outcome == "Hypertension (FinnGen)" ~ "Hypertension", TRUE ~ NA_character_)) |>
    filter(!is.na(label), pval < 0.05) |>
    group_by(target, label) |> summarise(total = n(), proportion_positive = mean(b > 0), .groups = "drop") |>
    left_join(dict, by = "label") |> left_join(info, by = "target")
  
  bubble_data <- bind_rows(msk_bubble, pc_bubble) |>
    mutate(target = factor(target, levels = rev(targets)),
           label = factor(label, levels = cats),
           metabolic_type = factor(metabolic_type, levels = unique(types)),
           icd10_main = factor(icd10_main, levels = major_order))
  
  plot_grid <- tidyr::expand_grid(target = targets, label = cats) |>
    left_join(info, by = "target") |> left_join(dict, by = "label") |>
    mutate(target = factor(target, levels = rev(targets)),
           label = factor(label, levels = cats),
           metabolic_type = factor(metabolic_type, levels = unique(types)),
           icd10_main = factor(icd10_main, levels = major_order))
  
  p <- ggplot() +
    geom_blank(data = plot_grid, aes(x = label, y = target)) +
    geom_point(data = bubble_data, aes(x = label, y = target, size = total, fill = proportion_positive),
               shape = 21, color = "grey45", stroke = 0.3) +
    scale_size_area(max_size = 10, breaks = c(1,3,5), name = "Nominal\nsignificant pairs") +
    scale_fill_gradient2(low = "#0088A5", mid = "grey95", high = "#D32522", midpoint = 0.5,
                         limits = c(0,1), breaks = c(0,0.5,1),
                         labels = c("Negative","Mixed","Positive"), name = "Direction") +
    facet_grid(metabolic_type ~ icd10_main, scales = "free", space = "free") +
    labs(x = NULL, y = NULL) +
    theme_classic(base_family = "Times New Roman", base_size = 12) +
    theme(strip.background = element_rect(fill = "white", color = "black", linewidth = 0.6),
          strip.text.x = element_text(size = 14, color = "black"),
          strip.text.y = element_text(size = 14, color = "black"),
          axis.text.x = element_text(angle = 30, hjust = 1, color = "black", size = 12),
          axis.text.y = element_text(color = "black", size = 12),
          panel.spacing = grid::unit(0.12, "lines"), legend.position = "right")
  
  list(plot = p, bubble_data = bubble_data, summary_all = summary_all,
       summary_target = summary_target, summary_category = summary_category, msk_results = msk, control_results = pc)
}