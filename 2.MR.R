source("packages.R") 
setwd("2.MR") 

##1.IVs 读取####
if(T){
  EUR_exp_discovery <- readRDS("EUR_exp_discovery.rds")
  EUR_exp_replication <- readRDS("EUR_exp_replication.rds")
  
  EUR_IVs <- bind_rows( 
    EUR_exp_discovery %>% mutate(chr.exposure = as.integer(chr.exposure)),
    EUR_exp_replication %>% mutate(chr.exposure = as.integer(chr.exposure))
  ) 
  table(EUR_IVs$exposure)  
}


##> 展示我们的discovery data 和replication data 是不同的部分，低覆盖率，然后保持有独立性
if(T){
  traits <- unique(gsub(" \\(UKB\\)", "", names(table(EUR_IVs$exposure)))) 
  trait_stats <- data.frame() 
  for (trait in traits) {
    trait_standard <- trait
    trait_ukb <- paste0(trait, " (UKB)")
    if (trait_ukb %in% EUR_IVs$exposure) {
      # 获取各自的SNP集合
      snps_standard <- unique(EUR_IVs$SNP[EUR_IVs$exposure == trait_standard])
      snps_ukb <- unique(EUR_IVs$SNP[EUR_IVs$exposure == trait_ukb])
      
      # 计算各种类型的SNP数量
      common_snps <- intersect(snps_standard, snps_ukb)
      only_standard <- setdiff(snps_standard, snps_ukb)
      only_ukb <- setdiff(snps_ukb, snps_standard)
      
      # 添加到数据框
      trait_stats <- rbind(trait_stats, 
                           data.frame(
                             trait = trait,
                             category = "Meta unique",
                             count = length(only_standard),
                             proportion = length(only_standard) / length(snps_standard)
                           ),
                           data.frame(
                             trait = trait,
                             category = "Ukb unique",
                             count = length(only_ukb),
                             proportion = length(only_ukb) / length(snps_ukb)
                           ),
                           data.frame(
                             trait = trait,
                             category = "Shared",
                             count = length(common_snps),
                             proportion = length(common_snps) / length(snps_standard)
                           ))
    }
  }
  trait_stats <- trait_stats |>
    mutate(category=factor(category,levels=c("Meta unique","Ukb unique", "Shared")))
  
  figS1<-ggplot(trait_stats, aes(x = trait, y = count, fill = category)) +
    geom_bar(stat = "identity", position = "dodge") +
    scale_fill_manual(values = c("Meta unique" = "#E74C3C", 
                                 "Ukb unique" = "#3498DB", 
                                 "Shared" = "#2ECC71")) +
    labs(title = "SNP Distribution between Meta and Ukb analysis GWAS",
         x = "Trait",
         y = "Count",
         fill = "SNP Category") +
    theme_minimal() +
    geom_text(aes(label = count), 
              position = position_dodge(width = 0.9),
              vjust = -0.5, size = 3, family="Times New Roman") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          plot.title = element_text(hjust = 0.5)) +my_theme +
    scale_x_discrete(limits=c('LDLC','TG','HDLC','TC',
                              'T2DM',
                              "HbA1c", "Glucose", 
                              'DBP', 'SBP')) +ylim(0,530)
  figS1
  
  trait_summary <- trait_stats %>%
    group_by(trait, category) %>%
    summarise(count = first(count),
              proportion = first(proportion),
              .groups = 'drop') |>
    as.data.frame()
  figS1 
}


##排除混杂因素
if(T){
  ##混杂因素 confounder 排除，采取
  library(FastTraitR) 
  confounder_keywords <- c('smoking', 'smoker', 
                           'body mass', 'BMI', 'obesity', 
                           'alcohol', 'drinking') 
  snppheno <- look_trait(EUR_IVs$SNP, pval = 1e-05)
  
  # 混杂排除函数
  confounder_filter <- function(exp_data, snp_pheno, keywords) {
    confounder_snps <- snp_pheno %>%
      filter(grepl(paste(keywords, collapse = "|"), trait, ignore.case = TRUE)) %>%
      pull(rsid) %>%
      unique()
    filtered_data <- exp_data %>%
      filter(!(SNP %in% confounder_snps))
    return(filtered_data)
  }  
  
  filtered_datasets <- confounder_filter(EUR_IVs, snppheno, confounder_keywords) 
  filtered_datasets <- split(filtered_datasets, filtered_datasets$exposure) 
  
  facet_data <- data.frame(
    trait = c(names(table(EUR_IVs$exposure)),
              names(sapply(filtered_datasets, function(x) nrow(x)))),
    count = c(table(EUR_IVs$exposure), 
              sapply(filtered_datasets, function(x) nrow(x))),
    status = rep(c("Before", "After"), each = length(unique(EUR_IVs$exposure)))
  )|>
    mutate(dataset_type = ifelse(grepl("UKB", trait), "Replication (UKB)", "Discovery"),
           base_trait = gsub(" \\(UKB\\)", "", trait),
           status=factor(status,levels=c("Before", "After"))) %>%
    filter(!is.na(dataset_type))  
  
  # 分面条形图
  figS2<-ggplot(facet_data, aes(x = base_trait, y = count, fill = status)) +
    geom_bar(stat = "identity", position = "dodge") +
    facet_wrap(~ dataset_type, scales = "free_y",ncol=1) +  # 分面展示
    scale_fill_manual(values = c("Before" = "#E74C3C", 
                                 "After" = "#3498DB")) +
    labs(title = "IVs Count Before/After Confounder Filtering",
         subtitle = "Stratified by Discovery and Replication (UKB) Datasets",
         x = "Trait",
         y = "Number of IVs",
         fill = "Filter Status") +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5),
      strip.text = element_text(face = "bold"),  # 分面标题加粗
      panel.spacing = unit(1, "lines")  # 增加分面间距
    ) +
    geom_text(aes(label = count), 
              position = position_dodge(width = 0.9),
              vjust = -0.5, size = 3, family="Times New Roman") + my_theme +
    scale_x_discrete(limits=c('LDLC','TG','HDLC','TC',
                              'T2DM',
                              "HbA1c", "Glucose", 
                              'DBP', 'SBP')) +ylim(0,600)
  
  figS2
  # 保存过滤后的数据
  filtered_EUR_IVs <- bind_rows(filtered_datasets) 
  ggsave('figS1.pdf',figS1,height = 3.5,width = 9) 
  ggsave('figS2.pdf',figS2,height = 6,width = 9) 
}



##2.MR finngen outcome读取####
#>阳性结果的读取，选取finngen R12、ukb的CAD 数据集
if(T){
  data(ao) 
  data("finngenR12")
  
  ##FINNGEN CHD
  out_pos1<-read_finngen_outcome(exp=filtered_EUR_IVs, 
                                 trait='CHD (FinnGen)',
                                 filepath="D:/GWAS/Finngen_R12/finngen_R12_I9_CHD.gz", 
                                 samplesize= 500348) 
  ##CARDIoGRAMplusC4D, ieu-a-7 meta
  #https://www.ebi.ac.uk/gwas/studies/GCST003116
  out_pos2<-fread("D:/GWAS/CARDIoGRAM/26343387-GCST003116-EFO_0000378-build37.f.tsv.gz")
  out_pos2<-out_pos2 |> 
    mutate(n=184305,
           phenotype='CHD') |> 
    as.data.frame() |>
    format_data(
      type = "outcome",
      snps = filtered_EUR_IVs$SNP,
      snp_col = "variant_id",
      effect_allele_col = "effect_allele", 
      other_allele_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      samplesize_col = "n",
      phenotype_col = "phenotype",
      eaf_col = "effect_allele_frequency",
      chr_col = 'chromosome',
      pos_col = 'base_pair_location'
    ) 
  out_pos <- bind_rows(out_pos1,out_pos2) 
  dat_pos <- harmonise_data(filtered_EUR_IVs,out_pos) 
  dat_pos <- subset(dat_pos,mr_keep==TRUE)  
  table(dat_pos$exposure,dat_pos$outcome)
  
  dat_pos_direction<-directionality_test(dat_pos) 
  dat_pos<-steiger_filtering(dat_pos) 
  dat_pos<-subset(dat_pos,steiger_dir==TRUE) 
  
  result_pos <- IVW_fix_random(dat_pos,other_method = c("mr_weighted_median", 
                                                'mr_grip',
                                                'mr_two_sample_ml',
                                                "mr_raps"),
                           plot = F, Random_only = F, my_theme=my_theme) 
  result_pos
  saveRDS(result_pos,'MR_traits_pos.rds')
  
  
  
  ##>血脂、血压都对CHD 两个数据来源的高度符合要求，IVs强度很高
  ##>血糖指标：T2DM，单独去探索，因为对CHD效果欠佳
  if(F){
    Gly_EUR_IVs_filtered<-filtered_EUR_IVs |>
      dplyr::filter(exposure %in% c('Glucose','Glucose (UKB)',
                                    'HbA1c','HbA1c (UKB)') )
    
    out_dm1<-fread("D:/GWAS/T2DM/eur_dm_clean.zip") |>
      mutate(N=samplesize,
             phenotype = 'T2DM') |>
      as.data.frame() %>%
      format_data(
        type = "outcome",
        snps = Gly_EUR_IVs_filtered$SNP,
        snp_col = "RefSNP_id",
        effect_allele_col = "EffectAllele", 
        other_allele_col = "NonEffectAllele",
        beta_col = "Beta",
        se_col = "SE",
        pval_col = "p_value",
        samplesize_col = "N",
        phenotype_col = "phenotype",
        eaf_col = "EAF",
        chr_col = 'Chromsome',
        pos_col = 'Position'
      ) 
    
    out_dm2<-read_finngen_outcome(exp=Gly_EUR_IVs_filtered, 
                                  trait='T2DM (FinnGen)',
                                  filepath="D:/GWAS/Finngen_R12/finngen_R12_T2D.gz", 
                                  samplesize= 403489) 
    
    out_dm <- bind_rows(out_dm1,out_dm2) 
    dat_dm <- harmonise_data(Gly_EUR_IVs_filtered,out_dm) 
    dat_dm <- subset(dat_dm,mr_keep==TRUE)  
    table(dat_dm$exposure,dat_dm$outcome)
    
    dat_dm_direction<-directionality_test(dat_dm) 
    dat_dm<-steiger_filtering(dat_dm) 
    dat_dm<-subset(dat_dm,steiger_dir==TRUE) 
    
    result_dm <- IVW_fix_random(dat_dm,other_method = c("mr_weighted_median", 
                                                          'mr_grip',
                                                          'mr_two_sample_ml',
                                                          "mr_raps"),
                                 plot = F, Random_only = F, my_theme=my_theme) 
    
  }
}

##>
if(F){
  
  table(filtered_EUR_IVs$exposure) 
  finngen <-  read_tsv("D:/finngen_R12_M13/finngen_R12_manifest.tsv") |>
    dplyr::filter(category=='XIII Diseases of the musculoskeletal system and connective tissue (M13_)') |>
    dplyr::mutate(samplesize=num_cases+num_controls) 
  
  gwas_files <- list.files("D:/finngen_R12_M13/finngen_data", pattern = "\\.gz$", full.names = TRUE) 
  result_list <- list()
  for (i in seq_along(gwas_files)) {
    file <- gwas_files[i]
    
    trait_name <- gsub("finngen_R12_|\\.gz", "", basename(file))
    matched_row <- finngen %>%
      filter(grepl(trait_name, phenocode) | grepl(trait_name, phenotype))
    df<-read_finngen_outcome(exp=filtered_EUR_IVs, 
                             trait=matched_row$phenocode[1],
                             filepath=file, 
                             samplesize=matched_row$samplesize[1]) 
    result_list[[trait_name]] <- df
    cat(sprintf("[%d/%d] Processed: %s | Cases: %d | Controls: %d\n", 
                i,length(gwas_files), 
                matched_row$phenocode[1], 
                matched_row$num_cases[1], 
                matched_row$num_controls[1]))
    gc()
  } 
  saveRDS(result_list,'out_finngen_eur.rds') 
}

if(T){
  ##进行MR analysis
  result_list<-readRDS('out_finngen_eur.rds')
  out_eur <- bind_rows(result_list)  
  dat<-harmonise_data(filtered_EUR_IVs,out_eur) 
  dat<-subset(dat,mr_keep==TRUE) 
  
  dat_direction<-directionality_test(dat) 
  dat<-steiger_filtering(dat) 
  dat<-subset(dat,steiger_dir==TRUE) 
  
  if (!dir.exists("EUR_IVW_sig0.05")) dir.create("EUR_IVW_sig0.05", recursive = TRUE) 
  setwd("EUR_IVW_sig0.05")
  
  result <- IVW_fix_random(dat,other_method = c("mr_weighted_median", 
                                                'mr_grip',
                                                'mr_two_sample_ml',
                                                "mr_raps"),
                           plot = T, Random_only = F, my_theme=my_theme) 
  
  result_sig<-result |>
    dplyr::filter(method %in% c('Inverse variance weighted'))
  test <- mr_test(dat)
  
  saveRDS(test,'EUR_MR_test1.rds')
  #presso <- MRpresso(dat) 
  #fore <- combine_results(result, NULL, presso)
  #resall <- combine_results(result, test, presso)  
}

if(F){
  result_sig<-result |>
    dplyr::filter(method=='Inverse variance weighted' & pval<0.05)  
  risk_factors <- c('LDLC','TG','TC', 'T2DM', "HbA1c", "Glucose", 'DBP', 'SBP')  
  protective_factors <- c("HDLC")
  risk_factors_ukb <- paste0(risk_factors, " (UKB)") 
  protective_factors_ukb <- paste0(protective_factors, " (UKB)")
  
  result_sig <- result |> 
    dplyr::filter(method=='Inverse variance weighted' & pval<0.05) |>
    dplyr::mutate(
      expected_effect = case_when(
        (exposure %in% risk_factors | exposure %in% risk_factors_ukb) & 
          method == "Inverse variance weighted" & 
          pval < 0.05 & 
          b > 0 ~ TRUE,
        (exposure %in% protective_factors | exposure %in% protective_factors_ukb) & 
          method == "Inverse variance weighted" & 
          pval < 0.05 & 
          b < 0 ~ TRUE,
        TRUE ~ FALSE
      )) 
  
  table(result_sig$exposure,result_sig$expected_effect)     
}

MR_result<-result
MR_result_pos<-result_pos

save(MR_result,MR_result_pos,file='MR_lipid.RData') 
save.image('2.MR.RData')  











