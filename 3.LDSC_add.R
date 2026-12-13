source("packages.R") 
library(ldscr)


#>https://www.ebi.ac.uk/gwas/studies/GCST90475919   MVP 高血压
#>https://www.ebi.ac.uk/gwas/studies/GCST90475661   MVP 一型糖尿病
#>https://www.ebi.ac.uk/gwas/studies/GCST90475718   MVP 高血脂
#>https://www.ebi.ac.uk/gwas/studies/GCST90018925   UKB 一型糖尿病
 

if(T){
  # 1. 定义数据源
  cat("[1/7] 正在定义数据源...\n")  
  data(ao)
  source <- data.frame(
    traits = c('Hyperlipidemia',
               'T1DM',
               'T1DM (UKB)',
               'Hypertension'),
    links = c(
      "D:/GWAS/MVP/GCST90475718.h.tsv.gz",
      "D:/GWAS/MVP/GCST90475661.h.tsv.gz",
      "D:/GWAS/MRU_IEU/GCST90018925.h.tsv.gz",
      "D:/GWAS/MVP/GCST90475919.h.tsv.gz"
    ),
    type = c(rep("lipid", 1), rep("glucose", 2), rep("blood_pressure", 1))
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
  process_metabolic_data <- function(file_path, trait,samplesize) {
    cat(sprintf("[3/7] 正在处理代谢性状: %s\n", trait))
    df <- fread(file_path) 
    if (trait %in% c('T1DM (UKB)')) {
      df <- df %>%
        transmute(
          SNP = rsid,
          A1 = effect_allele,
          A2 = other_allele,
          Z = beta / standard_error,
          N = 457695 
        )
    } else if (trait %in% c('Hyperlipidemia',
                            'T1DM',
                            'Hypertension')) {
      df <- df %>%
        transmute(
          SNP = rsid,
          A1 = effect_allele,
          A2 = other_allele,
          Z =  log(odds_ratio) / ((log(ci_upper) - log(ci_lower)) / 3.92),
          N = n
        )
    } 
  }
  
  `process_ortho_data <- function(file_path, finngen_manifest) {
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
    metabolic_samplesize<- source$sample_size[i]
    metabolic_data_list[[metabolic_trait]] <- process_metabolic_data(source$links[i], metabolic_trait,metabolic_samplesize)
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

rg_all_add<-rg_all
h2_all_add<-h2_all

save(h2_all_add,rg_all_add,file='LDSC_add.RData')
