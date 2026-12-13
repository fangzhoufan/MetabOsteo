source("packages.R") 

##批量进行MR
if(F){
  drug <- bind_rows(
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet1') |> mutate(Type = 'Lipid-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet2') |> mutate(Type = 'Glucose-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet3') |> mutate(Type = 'Antihypertensive drugs')
  ) 
  
  load("MR_results_drug_pos.RData") 
  exp_eur_drug<-MR_drug_ivs_clump_LD0.2
  unique(exp_eur_drug$exposure) 
  table(exp_eur_drug$exposure)
  
  if(T){
    traits <- unique(drug$Target.genes) 
    trait_stats <- data.frame() 
    for (trait in traits) {
      trait_standard <- trait
      trait_ukb <- paste0(trait, " (UKB)")
      if (trait_standard %in% drug$Target.genes) { 
        # 获取各自的SNP集合
        snps_standard <- unique(exp_eur_drug$SNP[exp_eur_drug$exposure == trait_standard])
        snps_ukb <- unique(exp_eur_drug$SNP[exp_eur_drug$exposure == trait_ukb])
        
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
    
    
    drug$Target.genes
    trait_stats<- merge(trait_stats,drug, by.x='trait',by.y='Target.genes') |>
      select( trait,category ,count ,proportion,Type) |> 
      mutate(Type = factor(Type,levels=c('Lipid-lowering drugs',
                                         'Glucose-lowering drugs',
                                         'Antihypertensive drugs'))) |>
      mutate(category=factor(category,levels=c('Meta unique',
                                               'Ukb unique',
                                               'Shared'))) |>
      na.omit() |>
      mutate(trait = factor(trait,levels= c("HMGCR", "NPC1L1","PCSK9", "APOB",
                                            "PPARA"  ,   "ANGPTL3"  , "APOC3",'CETP',
                                            'SLC5A2','GLP1R','KCNJ11','ABCC8', 'PPARG',
                                            'CACNA1C ' , 'CACNA1D ' , 'CACNB2 ' , 'SLC12A1') ))
    trait_stats <- trait_stats |>
      dplyr::filter(!count==0) 
    
    
    figS1<- ggplot(trait_stats, aes(x = trait, y = count, fill = category)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("Meta unique" = "#E74C3C", 
                                   "Ukb unique" = "#3498DB", 
                                   "Shared" = "#2ECC71")) +
      labs(y = "SNP Numbers",x='',
           fill = "SNP Category") +
      theme_minimal() +
      geom_text(aes(label = count), 
                position = position_dodge(width = 0.9),
                vjust = -0.5, size = 3, family="Times New Roman") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            plot.title = element_text(hjust = 0.5)) + my_theme+ggplot_themes(text_size = 10)+ facet_grid(
        ~Type,scales = "free", space = "free"
      ) + theme(panel.grid.minor = element_blank(),
                strip.background = element_blank(),
                legend.position = 'top') + ylim(0,70) 
    
    figS1
    
    trait_summary <- trait_stats %>%
      group_by(trait, category) %>%
      summarise(count = first(count),
                proportion = first(proportion),
                .groups = 'drop') |>
      as.data.frame() 
    figS1
    
    ggsave('figure4B.pdf',figS1,height = 3.3,width = 7)  
    ggsave('figS2.pdf',figS1,height = 3.5,width = 9) 
  }
}


if(F){
  filtered_EUR_IVs<-exp_eur_drug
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

if(F){
  ##进行MR analysis
  load("MR_results_drug_pos.RData") 
  exp_eur_drug<-MR_drug_ivs_clump_LD0.2
  table(exp_eur_drug$exposure) 
  
  result_list<-readRDS('out_finngen_eur.rds')
  out_eur <- bind_rows(result_list)  
  dat<-harmonise_data(exp_eur_drug,out_eur) 
  dat<-subset(dat,mr_keep==TRUE) 
  
  saveRDS(dat,'dat_finngen_eur.rds') 
}



if(T){
  
  
  #dat_direction<-directionality_test(dat) 
  #dat<-steiger_filtering(dat) 
  #dat<-subset(dat,steiger_dir==TRUE) 
  dat<-readRDS('dat_finngen_eur.rds') 
  if (!dir.exists("EUR_IVW_sig0.05")) dir.create("EUR_IVW_sig0.05", recursive = TRUE) 
  setwd("EUR_IVW_sig0.05")
  
  finngen <-  read_tsv("D:/finngen_R12_M13/finngen_R12_manifest.tsv") |> 
    dplyr::filter(category=='XIII Diseases of the musculoskeletal system and connective tissue (M13_)') |>
    dplyr::mutate(samplesize=num_cases+num_controls) 
  
  dat1_1<-dat |>
    dplyr::filter(exposure=='CTEP') |>
    dplyr::filter(outcome %in% finngen$phenocode[1:80])  
  dat1_2<-dat |>
    dplyr::filter(exposure=='CTEP') |>
    dplyr::filter(outcome %in% finngen$phenocode[81:234]) 
  
  
  dat2<-dat |>
    dplyr::filter(!exposure=='CTEP') 
  
  result1_1 <- IVW_fix_random(dat1_1,other_method = c("mr_weighted_median", 
                                                'mr_grip',
                                                'mr_two_sample_ml',
                                                "mr_raps"),
                           plot = T, Random_only = F, my_theme=my_theme) 
  result1_2 <- IVW_fix_random(dat1_2,other_method = c("mr_weighted_median", 
                                                      'mr_grip',
                                                      'mr_two_sample_ml',
                                                      "mr_raps"),
                              plot = T, Random_only = F, my_theme=my_theme) 
  result1<-bind_rows(result1_1,result1_2)
  
  result2 <- IVW_fix_random(dat2,other_method = c("mr_weighted_median", 
                                                  'mr_grip',
                                                  'mr_two_sample_ml',
                                                  "mr_raps"),
                            plot = T, Random_only = F, my_theme=my_theme) 
  result<- bind_rows(result1,result2) 
  
  result_sig<-result |>
    dplyr::filter(method %in% c('Inverse variance weighted','Wald ratio'))
  test <- mr_test(dat) 
  names(table(result_sig$exposure))
  
  #presso <- MRpresso(dat) 
  #fore <- combine_results(result, NULL, presso)  
  #resall <- combine_results(result, test, presso) 
}

if(F){
  result_sig<-result |>
    dplyr::filter(method=='Inverse variance weighted' & pval<0.05)   
  risk_factors <- names(table(result_sig$exposure)) 
  result_sig <- result |> 
    dplyr::filter(method %in% c('Inverse variance weighted','Wald ratio')) |> 
    dplyr::mutate(
      expected_effect = case_when(
        (exposure %in% risk_factors ) & 
          pval < 0.05 & 
          b > 0 ~ 'risk',
        (exposure %in% risk_factors ) & 
          pval < 0.05 & 
          b < 0 ~ 'protect',
        TRUE ~ 'Neutral'
      )) 
  table(result_sig$exposure,result_sig$expected_effect)     
}

MR_drug_all<-result 
MR_drug_all_test<-test 

save(MR_drug_all,MR_drug_all_test,file='MR_results_drug.RData') 
save.image('4.Drug_MR2.RData')  






