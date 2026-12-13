source("C:/C for my work/codes for paper/202509 多组学ONFH/3.codes/part1.MR/packages.R") 
setwd("2.MR_add") 


##1.IVs 读取####
if(T){
  bfile_eur_hg37 <- "C:/C for my work/codes for paper/data/g1000/1kg.v3/EUR"  
  bfile_eas_hg37 <- "C:/C for my work/codes for paper/data/g1000/1kg.v3/EAS"
  plink_bin <- "plink.exe"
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
  
  EUR_IVs<-list()
  
  for (i in 1:nrow(source)) {
    metabolic_trait <- source$traits[i] 
    metabolic_links <- source$links[i] 
    metabolic_type  <- source$type[i] 
    if(metabolic_trait %in% c('Hyperlipidemia','T1DM','Hypertension')){
      metabolic_df <- fread(metabolic_links) |>
        mutate(
               phenotype = metabolic_trait,
               beta=log(odds_ratio),
               se=((log(ci_upper) - log(ci_lower)) / 3.92)) %>%
        dplyr::filter(p_value < 5e-8) %>%
        as.data.frame() %>%
        format_data(
          type = "exposure",
          snp_col = "rsid",
          effect_allele_col = "effect_allele", 
          other_allele_col = "other_allele",
          beta_col = "beta",
          se_col = "se",
          pval_col = "p_value",
          samplesize_col = "n",
          phenotype_col = "phenotype",
          eaf_col = "effect_allele_frequency",
          chr_col = 'chromosome',
          pos_col = 'base_pair_location'
        ) |>
        clump_data(bfile = bfile_eur_hg37, plink_bin = plink_bin,
                   clump_kb = 10000, clump_r2 = 0.001)
      EUR_IVs[[metabolic_type]][[metabolic_trait]]<- metabolic_df
      gc()
    }
  }
  
  data(ao)
  exp_t1dm<-extract_instruments('ebi-a-GCST90018925') |>
    dplyr::select(-data_source.exposure)
  exp_t1dm$exposure<-'T1DM (UKB)' 
  
  EUR_IVs<-bind_rows(
    bind_rows(bind_rows(EUR_IVs$lipid),
              bind_rows(EUR_IVs$glucose),
              bind_rows(EUR_IVs$blood_pressure))  %>% mutate(chr.exposure = as.integer(chr.exposure)) ,
    exp_t1dm%>% mutate(chr.exposure = as.integer(chr.exposure))
  )
  
  library(FastTraitR) 
  confounder_keywords <- c('smoking', 'smoker', 
                           'body mass', 'BMI', 'obesity', 
                           'alcohol', 'drinking') 
  snppheno <- look_trait(EUR_IVs$SNP, pval = 1e-05)
  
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
  filtered_EUR_IVs <- bind_rows(filtered_datasets) 
}


if(T){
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
  saveRDS(test,'EUR_MR_test2.rds')
  #presso <- MRpresso(dat) 
  #fore <- combine_results(result, NULL, presso)
  #resall <- combine_results(result, test, presso)  
}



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
saveRDS(result_pos,'MR_traits_pos_add.rds') 




table(EUR_IVs$exposure)
saveRDS(EUR_IVs,'EUR_IVs_add.rds')
saveRDS(MR_result,'MR_add_results.RDS') 

MR_result<-result
save(MR_result,file='MR_add_results.RData') 
save.image('2.MR_add.RData') 
