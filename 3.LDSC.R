source("packages.R") 
library(ldscr)

## 数据UKB准备下载
if(T){
  ao1<-ao |>
    subset(grepl('34594039',pmid,ignore.case = TRUE)) |>
    select(id,sample_size)
  replication_source<-
    data.frame(
      traits = c('LDLC (UKB)','TG (UKB)','HDLC (UKB)','TC (UKB)',
                 'T2DM (UKB)',
                 "HbA1c (UKB)", "Glucose (UKB)", 
                 'DBP (UKB)', 'SBP (UKB)'),
      id= c('ebi-a-GCST90018961','ebi-a-GCST90018975','ebi-a-GCST90018956','ebi-a-GCST90018974',
            'ebi-a-GCST90018926',
            'ebi-a-GCST90018958','ebi-a-GCST90018955',
            'ebi-a-GCST90018952','ebi-a-GCST90018972')) 
  links <- c(
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018961/harmonised/GCST90018961.h.tsv.gz',  # LDLC (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018975/harmonised/GCST90018975.h.tsv.gz',  # TG (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018956/harmonised/GCST90018956.h.tsv.gz',  # HDLC (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018974/harmonised/GCST90018974.h.tsv.gz',  # TC (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018926/harmonised/GCST90018926.h.tsv.gz',  # T2DM (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018958/harmonised/GCST90018958.h.tsv.gz',  # HbA1c (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018955/harmonised/GCST90018955.h.tsv.gz',  # Glucose (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018952/harmonised/GCST90018952.h.tsv.gz',  # DBP (UKB)
    'http://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90018001-GCST90019000/GCST90018972/harmonised/GCST90018972.h.tsv.gz'   # SBP (UKB)
  ) 
  
  writeLines(links, "gwas_download_links_harmonised.txt") 
}


##>LDSC analysis
##> main analysis
if(T){
  # 1. 定义数据源
  cat("[1/7] 正在定义数据源...\n")
  source <- data.frame(
    traits = c('LDLC','TG','HDLC','TC',
               'T2DM',
               "HbA1c", "Glucose", 
               'DBP', 'SBP'),
    links = c(
      "D:/GWAS/GLCL2023/nonFinnish_only_LDL_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/GLCL2023/nonFinnish_only_logTG_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/GLCL2023/nonFinnish_only_HDL_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/GLCL2023/nonFinnish_only_TC_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/T2DM/eur_dm_clean.zip",
      "D:/GWAS/MAGIC/34059833-GCST90002244-EFO_0004541.h.tsv.gz",
      "D:/GWAS/MAGIC/34059833-GCST90002232-EFO_0004468.h.tsv.gz",
      "D:/GWAS/BP/GCST90310295.h.tsv.gz",
      "D:/GWAS/BP/GCST90310294.h.tsv.gz"
    ),
    type = c(rep("lipid", 4), rep("glucose", 3), rep("blood_pressure", 2))
  ) 
  cat(sprintf("[1/7] 数据源定义完成，共 %d 个代谢性状\n", nrow(source)))
  
  # 2. 加载骨科疾病数据
  cat("[2/7] 正在加载骨科疾病数据...\n")
  finngen <- read_tsv("D:/finngen_R12_M13/finngen_R12_manifest.tsv") %>%
    dplyr::filter(category == 'XIII Diseases of the musculoskeletal system and connective tissue (M13_)') %>%
    dplyr::mutate(samplesize = num_cases + num_controls)
  
  gwas_files <- list.files("D:/finngen_R12_M13/finngen_data", pattern = "\\.gz$", full.names = TRUE)
  cat(sprintf("[2/7] 找到 %d 个骨科疾病GWAS文件\n", length(gwas_files)))
  
  # 3. 定义数据处理函数
  cat("[3/7] 定义数据处理函数...\n")
  process_metabolic_data <- function(file_path, trait) {
    cat(sprintf("[3/7] 正在处理代谢性状: %s\n", trait))
    df <- fread(file_path)
    
    if (trait %in% c('LDLC','TG','HDLC','TC')) {
      df <- df %>%
        transmute(
          SNP = rsID,
          A1 = ALT,
          A2 = REF,
          Z = EFFECT_SIZE / SE,
          N = N
        )
    } else if (trait == 'T2DM') {
      df <- df %>%
        transmute(
          SNP = RefSNP_id,
          A1 = EffectAllele,
          A2 = NonEffectAllele,
          Z = Beta / SE,
          N = samplesize
        )
    } else if (trait %in% c("HbA1c", "Glucose")){
      n <- ifelse(trait == "HbA1c", 146806, 200622)
      df <- df %>%
        mutate(N = n) %>%
        transmute(
          SNP = hm_rsid,
          A1 = effect_allele,
          A2 = other_allele,
          Z = beta / standard_error,
          N = N
        )
    } else if (trait %in% c('DBP', 'SBP')){
      df <- df %>%
        transmute(
          SNP = rsid,
          A1 = effect_allele,
          A2 = other_allele,
          Z = beta / standard_error,
          N = n
        )
    }
    return(df)
  }
  
  process_ortho_data <- function(file_path, finngen_manifest) {
    trait_name <- gsub("finngen_R12_|\\.gz", "", basename(file_path))
    matched_row <- finngen_manifest %>%
      filter(grepl(trait_name, phenocode) | grepl(trait_name, phenotype))
    if (nrow(matched_row) == 0) {
      warning(sprintf("[!] 未找到匹配表型: %s\n", basename(file_path)))
      return(NULL)
    }
    
    df <- fread(file_path) %>%
      transmute(
        SNP = rsids,
        A1 = alt,
        A2 = ref,
        Z = beta / sebeta,
        N = matched_row$samplesize[1]
      )
    return(list(data = df, phenotype = matched_row$phenocode[1]))
  }
  
  # 4. 处理代谢性状数据
  cat("[4/7] 开始处理代谢性状数据...\n")
  metabolic_data_list <- list()
  for (i in 1:nrow(source)) {
    metabolic_trait <- source$traits[i]
    metabolic_data_list[[metabolic_trait]] <- process_metabolic_data(source$links[i], metabolic_trait)
    gc()
  } 
  cat(sprintf("[4/7] 代谢性状数据处理完成 [%d/%d]\n", nrow(source), nrow(source)))
  
  # 5. 处理骨科疾病数据并与所有代谢性状进行LDSC分析
  cat("[5/7] 开始处理骨科疾病数据...\n")
  result_list <- list()
  
  
  for (j in seq_along(gwas_files)) {
    # 处理当前骨科疾病
    ortho_data <- process_ortho_data(gwas_files[j], finngen)
    if (is.null(ortho_data)) {
      cat(sprintf("[5/7] 跳过无效骨科疾病文件 [%d/%d]\n", j, length(gwas_files)))
      next
    }
    cat(sprintf("[5/7] 处理骨科疾病 [%d/%d]: %s\n", j, length(gwas_files), ortho_data$phenotype))
    
    # 准备输入数据：所有代谢性状 + 当前骨科疾病
    all_traits_data <- c(
      metabolic_data_list,  # 所有代谢性状数据
      setNames(list(ortho_data$data), ortho_data$phenotype)  # 当前骨科疾病数据
    )
    
    # 一次性进行LDSC分析
    rg_res <- tryCatch({
      ldsc_rg(
        munged_sumstats = all_traits_data,
        ancestry = 'EUR'
      )
    }, error = function(e) {
      message(sprintf("  [!] LDSC分析错误 (%s): %s\n", 
                      ortho_data$phenotype, e$message))
      return(NULL)
    })
    
    result_list[[ortho_data$phenotype]] <- rg_res
    gc()  # 清理内存
  }
  
  cat(sprintf("[5/7] 骨科疾病数据处理完成 [%d/%d]\n", 
              length(result_list), length(gwas_files)))
  
  # 6. 保存结果
  cat("[6/7] 正在保存结果...\n")
  if (length(result_list) > 0) {
    saveRDS(result_list, "LDSC_results_combined_analysis.rds")
    cat(sprintf("[6/7] 结果已保存至: %s\n", "LDSC_results_combined_analysis.rds"))
    cat(sprintf("[7/7] 分析流程全部完成! 总耗时: %.1f 分钟\n", proc.time()[3]/60))
  }
}

result_list<-readRDS('LDSC_results_combined_analysis.rds') 
h2_all <- map_dfr(names(result_list), function(trait_name){
  result_list[[trait_name]]$h2 %>% 
    mutate(source_trait = trait_name) %>%  # 标记来源性状
    select(source_trait, everything())     # 保持原始列顺序
}) %>% 
  # 标准化列名（与您展示的格式完全一致）
  select(
    trait = trait,
    mean_chisq, lambda_gc, intercept, intercept_se,
    ratio, ratio_se, h2_observed, h2_observed_se, h2_Z, h2_p,
  ) |>
  distinct(trait,.keep_all = T)

rg_all <- map_dfr(names(result_list), function(trait_name){
  result_list[[trait_name]]$rg %>% 
    mutate(source_trait = trait_name) %>%     # 标记来源性状
    select(source_trait, everything())        # 保持原始列顺序
}) |>     # 保持原始列顺序
  dplyr::filter(source_trait==trait2) |>
  dplyr::select(-c(source_trait)) 

rg_all_meta<-rg_all
h2_all_meta<-h2_all

save(h2_all_meta,rg_all_meta,file='LDSC_meta.RData')

rg_all_sig<-rg_all |>
  dplyr::filter(rg_p<0.05) 

risk_factors <- c('LDLC','TG','TC', 'T2DM', "HbA1c", "Glucose", 'DBP', 'SBP')  
protective_factors <- c("HDLC")

result_sig <- rg_all |>
  dplyr::filter(rg_p<0.05) |>
  dplyr::mutate(
    expected_effect = case_when(
      trait1   %in% risk_factors & 
        rg_p < 0.05 & 
        rg > 0 ~ TRUE,
      trait1   %in% protective_factors & 
        rg_p < 0.05 & 
        rg < 0 ~ TRUE,
      TRUE ~ FALSE
    ))  
length(unique(rg_all$trait2)) #234

table(result_sig$trait1,result_sig$expected_effect)   
 
if(F){
  bubble_data <- rg_all %>%  
    mutate(
      rg_direction = case_when(
        rg_p >= 0.05 ~ "Non-significant",
        rg > 0 ~ "Positive effect",
        rg < 0 ~ "Negative effect"
      ),
      rg_direction = factor(rg_direction, 
                            levels = c("Positive effect", "Negative effect", "Non-significant"))
    ) |> na.omit() 
  
  facet_labels <- bubble_data %>%
    filter(rg_direction != "Non-significant") %>%
    count(trait1, rg_direction) %>%
    mutate(
      label = case_when(
        rg_direction == "Positive effect" ~ paste0(n, "(+)"),
        rg_direction == "Negative effect" ~ paste0(n, "(-)")
      )
    ) %>%
    group_by(trait1) %>%
    summarise(
      facet_label = paste(label, collapse = "\n"),
      .groups = "drop"
    )
  
  # 合并分面标签
  bubble_data <- bubble_data %>%
    left_join(facet_labels, by = "trait1") |>
    mutate( trait1 = factor(trait1, levels = c('LDLC','TG','HDLC','TC','T2DM',"HbA1c", "Glucose",'DBP','SBP'))) 
  
  # 分面气泡图（视觉上分面但无实际分割线）
  fig2.1<-ggplot(bubble_data, aes(x = 1, y = -log10(rg_p))) +  # x=1创建伪坐标
    geom_jitter(
      aes(size = abs(rg), color = rg_direction),
      width = 0.1, 
      height = 0.05,
      alpha = 0.7
    ) +
    geom_hline(
      yintercept = -log10(0.05), 
      linetype = "dashed", 
      color = "grey50",
      linewidth = 0.5
    ) +
    geom_text(
      aes(x = -Inf, y = Inf, label = facet_label),
      data = ~ distinct(., trait1, facet_label),
      hjust = -0.1,
      vjust = 1.2,
      size = 4.5,
      color = "black",
      family="Times New Roman"
    ) +
    scale_color_manual(
      name = "Effect direction",
      values = c(
        "Positive effect" = "#E41A1C", 
        "Negative effect" = "#4DAF4A",
        "Non-significant" = "grey70"
      ),
      drop = FALSE
    ) +
    scale_size_continuous(
      name = "Effect size (|rg|)",
      range = c(2, 6),
      breaks = c(0.2, 0.4, 0.6)
    ) +
    labs(
      x = NULL,
      y = "-log10(p-value)",
      title = "Genetic correlations with orthopedic disease outcomes"
    ) +
    facet_wrap(
      ~ trait1, 
      nrow = 1,
      strip.position = "bottom"
    ) +
    theme(
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.spacing = unit(0.5, "lines"),
      strip.background = element_blank(),
      strip.text = element_blank(),  # 隐藏原始分面标签
      panel.grid.major.x = element_blank()
    ) +
    my_theme
  fig2.1
}

save.image('3.LDSC.RData')
