source("packages.R") 
setwd('4.Drug_MR') 

##>drug analysis
if(F){
  bfile_eur_hg37 <- "data/g1000/1kg.v3/EUR"  
  bfile_eas_hg37 <- "data/g1000/1kg.v3/EAS"
  plink_bin <- "plink.exe"
  
  drug <- bind_rows(
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet1') |> mutate(Type = 'Lipid-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet2') |> mutate(Type = 'Glucose-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet3') |> mutate(Type = 'Antihypertensive drugs')
  ) 
  
  gene<-readRDS("eqltgen_anno.rds")
  gene<-gene |>
    rename(Target.genes=GeneSymbol) |>
    right_join(drug,by='Target.genes') 
  
  
  # Define biomarker mapping to avoid repetition
  biomarker_mapping <- c(
    "LDLC" = "LDL-C",
    "TG" = "TG", 
    'HDLC' = "HDL-C",
    "HbA1c" = "HbA1c",
    "SBP" = "SBP",
    "LDLC (UKB)" = "LDL-C",
    "TG (UKB)" = "TG",
    'HDLC (UKB)' = "HDL-C",
    "HbA1c (UKB)" = "HbA1c", 
    "SBP (UKB)" = "SBP"
  ) 
  
  # Define GWAS data formats configuration
  gwas_config <- list(
    "LDLC" = list(
      chr_col = "CHROM",
      pos_col = "POS_b37",
      snp_col = "rsID",
      ea_col = "ALT",
      oa_col = "REF", 
      beta_col = "EFFECT_SIZE",
      se_col = "SE",
      pval_col = "pvalue_GC",
      eaf_col = "POOLED_ALT_AF"
    ),
    "TG" = list(
      chr_col = "CHROM",
      pos_col = "POS_b37", 
      snp_col = "rsID",
      ea_col = "ALT",
      oa_col = "REF",
      beta_col = "EFFECT_SIZE",
      se_col = "SE",
      pval_col = "pvalue_GC",
      eaf_col = "POOLED_ALT_AF"
    ),
    "HDLC" = list(
      chr_col = "CHROM",
      pos_col = "POS_b37", 
      snp_col = "rsID",
      ea_col = "ALT",
      oa_col = "REF",
      beta_col = "EFFECT_SIZE",
      se_col = "SE",
      pval_col = "pvalue_GC",
      eaf_col = "POOLED_ALT_AF"
    ),
    "HbA1c" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "hm_rsid",
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error", 
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    ),
    "SBP" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "rsid",
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value", 
      eaf_col = "effect_allele_frequency"
    ),
    "LDLC (UKB)" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location", 
      snp_col = "rsid",
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    ),
    "TG (UKB)" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "rsid", 
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    ),
    "HDLC (UKB)" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "rsid", 
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    ),
    "HbA1c (UKB)" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "rsid",
      ea_col = "effect_allele",
      oa_col = "other_allele", 
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    ),
    "SBP (UKB)" = list(
      chr_col = "chromosome",
      pos_col = "base_pair_location",
      snp_col = "rsid",
      ea_col = "effect_allele",
      oa_col = "other_allele",
      beta_col = "beta",
      se_col = "standard_error",
      pval_col = "p_value",
      eaf_col = "effect_allele_frequency"
    )
  )
  
  # Process drug targets
  drug_targets <- drug %>%
    mutate(
      clean_region = str_replace_all(`Gene.region.(GRCh37/hg19.by.Ensembl)`, " ", ""),
      chr = str_extract(clean_region, "^[0-9XY]+"),
      coords = str_extract(clean_region, "[0-9]+-[0-9]+")
    ) %>%
    separate(coords, into = c("gene_start", "gene_end"), sep = "-", convert = TRUE) %>%
    mutate(
      window_start = pmax(1, gene_start - 100000),
      window_end = gene_end + 100000,
      mr_region = paste0(chr, ":", window_start, "-", window_end),
      biomarker = case_when(
        Type == "Lipid-lowering drugs" & Target.genes %in% c("HMGCR", "PCSK9", "NPC1L1", "APOB") ~ "LDL-C",
        Type == "Lipid-lowering drugs" & Target.genes %in% c("PPARA", "ANGPTL3", "APOC3") ~ "TG",
        Type == "Lipid-lowering drugs" & Target.genes %in% c("CETP") ~ "HDL-C",
        Type == "Glucose-lowering drugs" ~ "HbA1c",
        Type == "Antihypertensive drugs" ~ "SBP",
        TRUE ~ "Other"
      )
    ) %>%
    select(Target.genes, Type, biomarker, chr, gene_start, gene_end, window_start, window_end, mr_region) 
  
  # Define source data
  source <- data.frame( 
    traits = c('LDLC', 'TG', 'HDLC','HbA1c', 'SBP',
               'LDLC (UKB)', 'TG (UKB)','HDLC (UKB)',
               'HbA1c (UKB)', 'SBP (UKB)'),
    links = c(
      "D:/GWAS/GLCL2023/nonFinnish_only_LDL_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/GLCL2023/nonFinnish_only_logTG_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/GLCL2023/nonFinnish_only_HDL_INV_EUR_HRC_1KGP3_others_ALL.meta.singlevar.results.gz",
      "D:/GWAS/MAGIC/34059833-GCST90002244-EFO_0004541.h.tsv.gz",
      "D:/GWAS/BP/GCST90310294.h.tsv.gz",
      
      "D:/GWAS/MRU_IEU/GCST90018961.h.tsv.gz",
      "D:/GWAS/MRU_IEU/GCST90018975.h.tsv.gz",
      "D:/GWAS/MRU_IEU/GCST90018956.h.tsv.gz",
      "D:/GWAS/MRU_IEU/GCST90018958.h.tsv.gz",
      "D:/GWAS/MRU_IEU/GCST90018972.h.tsv.gz"
    ),
    type = c(rep("Lipid-lowering drugs", 3), 
             rep('Glucose-lowering drugs', 1), 
             rep("Antihypertensive drugs", 1),
             rep("Lipid-lowering drugs", 3), 
             rep('Glucose-lowering drugs', 1), 
             rep("Antihypertensive drugs", 1))
  )  
  
  # Initialize list to store IVs
  EUR_drug_IVs <- list()
  
  # Helper function to filter GWAS data by regions
  filter_gwas_by_regions <- function(gwas_data, target_regions, config) {
    target_regions %>%
      mutate(
        chr = as.character(chr),
        window_start = as.numeric(window_start),
        window_end = as.numeric(window_end)
      ) %>%
      pmap_dfr(function(chr, window_start, window_end, Target.genes) {
        gwas_data %>% 
          mutate(!!sym(config$chr_col) := as.numeric(!!sym(config$chr_col))) %>%
          filter(!!sym(config$chr_col) == chr, 
                 between(!!sym(config$pos_col), window_start, window_end)) %>%
          mutate(Target_Gene = Target.genes)
      })
  }
  
  # Process each trait
  for (i in 1:nrow(source)) {
    metabolic_trait <- source$traits[i]
    metabolic_links <- source$links[i]
    metabolic_type <- source$type[i]
    config <- gwas_config[[metabolic_trait]]
    
    cat("Processing:", metabolic_trait, "\n")
    
    # Get target regions for this biomarker
    target_regions <- drug_targets %>% 
      filter(biomarker == biomarker_mapping[metabolic_trait]) %>%
      distinct(chr, window_start, window_end, .keep_all = TRUE) %>%
      select(chr, window_start, window_end, Target.genes) %>%
      mutate(chr = as.numeric(chr))
    
    if (nrow(target_regions) == 0) {
      cat("No target regions found for", metabolic_trait, "\n")
      next
    }
    
    # Read GWAS data
    gwas_data <- fread(metabolic_links)
    
    # Filter GWAS data by target regions
    gwas_filtered <- filter_gwas_by_regions(gwas_data, target_regions, config)
    
    if (nrow(gwas_filtered) == 0) {
      cat("No variants found in target regions for", metabolic_trait, "\n")
      next
    }
    
    # Prepare data for TwoSampleMR
    metabolic_df <- gwas_filtered %>%
      as.data.frame() %>%
      mutate(!!sym(config$pval_col) := as.numeric(!!sym(config$pval_col))) 
    
    
    if (nrow(metabolic_df) == 0) {
      cat("No significant variants found for", metabolic_trait, "\n")
      next
    }
    
    metabolic_formatted <- metabolic_df %>%
      mutate(
        # 添加元数据列
        metabolic_trait = metabolic_trait,
        metabolic_type = metabolic_type,
        # 标准化列名（可选，便于后续处理）
        CHR = !!sym(config$chr_col),
        POS = !!sym(config$pos_col),
        SNP = !!sym(config$snp_col),
        EA = !!sym(config$ea_col),
        OA = !!sym(config$oa_col),
        BETA = !!sym(config$beta_col),
        SE = !!sym(config$se_col),
        P = !!sym(config$pval_col),
        EAF = if(!is.null(config$eaf_col)) !!sym(config$eaf_col) else NA
      ) |>
      select(
        metabolic_trait, metabolic_type, Target_Gene,
        CHR, POS, SNP, EA, OA, BETA, SE, P, EAF
      )
    
    # Store results
    if (!metabolic_type %in% names(EUR_drug_IVs)) {
      EUR_drug_IVs[[metabolic_type]] <- list()
    }
    EUR_drug_IVs[[metabolic_type]][[metabolic_trait]] <- metabolic_formatted
    
    cat("Successfully processed", metabolic_trait, "-", nrow(metabolic_formatted), "variants\n")
    
    # Clean up
    rm(gwas_data, gwas_filtered, metabolic_df, metabolic_formatted)
    gc()
  } 
  
  exp_eur_drug<-bind_rows(EUR_drug_IVs$`Lipid-lowering drugs`$LDLC,
                          EUR_drug_IVs$`Lipid-lowering drugs`$TG,
                          EUR_drug_IVs$`Lipid-lowering drugs`$HDLC,
                          EUR_drug_IVs$`Lipid-lowering drugs`$`LDLC (UKB)`|>
                            mutate(Target_Gene=paste0(Target_Gene,' (UKB)')),
                          EUR_drug_IVs$`Lipid-lowering drugs`$`TG (UKB)`|>
                            mutate(Target_Gene=paste0(Target_Gene,' (UKB)')),
                          EUR_drug_IVs$`Lipid-lowering drugs`$`HDLC (UKB)` |>
                            mutate(Target_Gene=paste0(Target_Gene,' (UKB)')),
                     EUR_drug_IVs$`Glucose-lowering drugs`$HbA1c,
                     EUR_drug_IVs$`Glucose-lowering drugs`$`HbA1c (UKB)` |>
                       mutate(Target_Gene=paste0(Target_Gene,' (UKB)')),
                     EUR_drug_IVs$`Antihypertensive drugs`$SBP,
                     EUR_drug_IVs$`Antihypertensive drugs`$`SBP (UKB)`|>
                       mutate(Target_Gene=paste0(Target_Gene,' (UKB)')))
  
  exp_eur_drug_MR <- exp_eur_drug |>
    dplyr::filter(P<5e-8) |>
    format_data(
      type = "exposure", 
      phenotype_col = "Target_Gene", 
      snp_col = "SNP", 
      beta_col = "BETA", 
      se_col = "SE", 
      eaf_col = "EAF", 
      effect_allele_col = "EA", 
      other_allele_col = "OA", 
      pval_col = "P", 
      chr_col = "CHR", 
      pos_col = "POS"
  ) 
  
  table(exp_eur_drug_MR$exposure) 
  exp_eur_drug_MR_LD0.2 <-  clump_data(exp_eur_drug_MR,
                                       bfile = bfile_eur_hg37, plink_bin = plink_bin,
                                       clump_kb = 250, clump_r2 = 0.2)   
  table(exp_eur_drug_MR_LD0.2$exposure) 
  
  
  out_pos1<-read_finngen_outcome(exp=exp_eur_drug_MR_LD0.2, 
                                 trait='CHD (FinnGen)',
                                 filepath="D:/GWAS/Finngen_R12/finngen_R12_I9_CHD.gz", 
                                 samplesize= 500348)  
  
  out_pos2<-fread("D:/GWAS/CARDIoGRAM/26343387-GCST003116-EFO_0000378-build37.f.tsv.gz")   |> 
    mutate(n=184305,
           phenotype='CHD') |> 
    as.data.frame() |>
    format_data(
      type = "outcome",
      snps = exp_eur_drug_MR_LD0.2$SNP,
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
  
  ##T2DM
  out_pos3<-read_finngen_outcome(exp=exp_eur_drug_MR_LD0.2, 
                                 trait='T2DM (FinnGen)',
                                 filepath="D:/GWAS/Finngen_R12/finngen_R12_T2D.gz", 
                                 samplesize= 486367) 
  out_pos4<-fread("D:/GWAS/T2DM/eur_dm_clean.zip")   |> 
    mutate(phenotype='T2DM') |> 
    as.data.frame() |>
    format_data(
      type = "outcome",
      snps = exp_eur_drug_MR_LD0.2$SNP,
      snp_col = "RefSNP_id",
      effect_allele_col = "EffectAllele", 
      other_allele_col = "NonEffectAllele",
      beta_col = "Beta",
      se_col = "SE",
      pval_col = "p_value",
      samplesize_col = "samplesize",
      phenotype_col = "phenotype",
      eaf_col = "EAF",
      chr_col = 'Chromsome',
      pos_col = 'Position'
    ) 
  
  
  ##hypertension
  out_pos5<-read_finngen_outcome(exp=exp_eur_drug_MR_LD0.2, 
                                 trait='Hypertension (FinnGen)',
                                 filepath="D:/GWAS/Finngen_R12/finngen_R12_I9_HYPTENS.gz", 
                                 samplesize= 500264) 
  
  
  
  out_pos <- bind_rows(out_pos1,out_pos2,out_pos3,out_pos4,out_pos5) 
  dat_pos <- harmonise_data(exp_eur_drug_MR_LD0.2,out_pos) 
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
  result_pos_sig <- result_pos |>
    dplyr::filter(method %in% c('Inverse variance weighted','Wald ratio')) |>
    mutate(
      source = ifelse(grepl("\\(UKB\\)", exposure), "Ukb", "Meta"),
      exposure = gsub(" \\(UKB\\)", "", exposure)) |>
    left_join(drug |> dplyr::transmute(exposure=Target.genes,
                                       Type=Type,
                                       Drug.class=Drug.class),by='exposure') 
  
  
  test_pos <- mr_test(dat_pos) 
  saveRDS(exp_eur_drug,'exp_eur_drug.rds')  
  
  
}



##>
if(F){
  exp_eur_drug 
  exp_eur_drug_list <- exp_eur_drug %>%
    transmute(
      rsid = SNP,               # SNP ID
      chrom = CHR,              # 染色体号
      position = POS,           # 基因组位置
      A2 = OA,                  # 其他等位基因
      A1 = EA,                  # 效应等位基因
      pvalue = as.numeric(P),   # p值
      maf = EAF,                # 效应等位基因频率
      beta = BETA,              # 效应值
      se = SE,                  # 标准误
      metabolic_trait = metabolic_trait,
      metabolic_type = metabolic_type,
      Target_Gene = Target_Gene
    ) %>%
    na.omit()  
  
  gwas1<-fread("D:/GWAS/CARDIoGRAM/26343387-GCST003116-EFO_0000378-build37.f.tsv.gz",data.table = F)  |>
    transmute(
      rsid = variant_id,          # SNP ID
      chrom =chromosome,  # 添加chr前缀
      position = base_pair_location,      # 基因组位置
      A2 =other_allele,
      A1= effect_allele,
      pvalue = as.numeric(p_value),     # p值
      maf = effect_allele_frequency      ,     # 次要等位基因频率
      beta = beta,      # 效应值
      se = standard_error                  # 标准误
    ) |>
    na.omit() 
  
  source("Coloc_easy.R")
  a1<-run_coloc_batch(
    exp_eur_drug_list,
    gwas1, 
    genes = NULL,
    gene_col = "Target_Gene",
    type1 = 'quant',
    type2 = 'cc',
    100000,180000,
    n_cores = 1, 
    show_progress = TRUE,
    plot = T,
    plot_threshold = 0.5,
    coloc_population = "EUR",
    disease_name = "CHD",
    plot_dir = "coloc_fig"
  ) 
  
  
  gwas1 <- fread("D:/GWAS/Finngen_R12/finngen_R12_I9_CHD.gz",data.table = F)  |>
    transmute(
      rsid = rsids,          # SNP ID
      chrom =`#chrom`,  # 添加chr前缀
      position = pos,      # 基因组位置
      A2 =ref,
      A1= alt,
      pvalue = as.numeric(pval),     # p值
      maf = af_alt,     # 次要等位基因频率
      beta = beta,      # 效应值
      se = sebeta                  # 标准误
    ) |>
    na.omit() 
  a2<-run_coloc_batch(
    exp_eur_drug_list, 
    gwas1, 
    genes = NULL,
    gene_col = "Target_Gene",
    type1 = 'quant',
    type2 = 'cc',
    100000,500000,
    n_cores = 1, 
    show_progress = TRUE,
    plot = T,
    plot_threshold = 0.5,
    coloc_population = "EUR",
    disease_name = "CHD (FinnGen)",
    plot_dir = "coloc_fig"
  ) 
  
  
  ##T2DM
  gwas1 <- fread("D:/GWAS/Finngen_R12/finngen_R12_T2D.gz",data.table = F)  |>
    transmute(
      rsid = rsids,          # SNP ID
      chrom =`#chrom`,  # 添加chr前缀
      position = pos,      # 基因组位置
      A2 =ref,
      A1= alt,
      pvalue = as.numeric(pval),     # p值
      maf = af_alt,     # 次要等位基因频率
      beta = beta,      # 效应值
      se = sebeta                  # 标准误
    ) |>
    na.omit() 
  a3<-run_coloc_batch( 
    exp_eur_drug_list,
    gwas1, 
    genes = NULL,
    gene_col = "Target_Gene",
    type1 = 'quant',
    type2 = 'cc',
    100000,500000,
    n_cores = 1, 
    show_progress = TRUE,
    plot =T,
    plot_threshold = 0.5,
    coloc_population = "EUR",
    disease_name = "T2DM (FinnGen)",
    plot_dir = "coloc_fig"
  ) 
  
  gwas1 <- fread("D:/GWAS/T2DM/eur_dm_clean.zip",data.table = F)  |>
    transmute(
      rsid = RefSNP_id,          # SNP ID
      chrom =Chromsome,  # 添加chr前缀
      position = Position,      # 基因组位置
      A2 =NonEffectAllele,
      A1= EffectAllele,
      pvalue = as.numeric(p_value),     # p值
      maf = EAF,     # 次要等位基因频率
      beta = Beta,      # 效应值
      se = SE                  # 标准误
    ) |>
    na.omit()
  
  a4<-run_coloc_batch( 
    exp_eur_drug_list,
    gwas1, 
    genes = NULL,
    gene_col = "Target_Gene",
    type1 = 'quant',
    type2 = 'cc',
    100000,300000,
    n_cores = 1, 
    show_progress = TRUE,
    plot =T, 
    plot_threshold = 0.5,
    coloc_population = "EUR",
    disease_name = "T2DM",
    plot_dir = "coloc_fig"
  ) 
  
  
  
  ##hypertension
  gwas1 <- fread("D:/GWAS/Finngen_R12/finngen_R12_I9_HYPTENS.gz",data.table = F)  |>
    transmute(
      rsid = rsids,          # SNP ID
      chrom =`#chrom`,  # 添加chr前缀
      position = pos,      # 基因组位置
      A2 =ref,
      A1= alt,
      pvalue = as.numeric(pval),     # p值
      maf = af_alt,     # 次要等位基因频率
      beta = beta,      # 效应值
      se = sebeta                  # 标准误
    ) |>
    na.omit() 
  a5<-run_coloc_batch(
    exp_eur_drug_list,
    gwas1, 
    genes = NULL,
    gene_col = "Target_Gene",
    type1 = 'quant',
    type2 = 'cc',
    100000,500000,
    n_cores = 1, 
    show_progress = TRUE,
    plot = T,
    plot_threshold = 0.5,
    coloc_population = "EUR",
    disease_name = "Hypertension",
    plot_dir = "coloc_fig"
  )  
  
  MR_drug_coloc <- list(
    a1,
    a2,a3,a4,a5
  )
  names(MR_drug_coloc) <- c('CHD','CHD (FinnGen)',
                            "T2DM (FinnGen)", 'T2DM',
                            'Hypertension')  
}

MR_drug_ivs_ori<-exp_eur_drug
MR_drug_ivs_clump_LD0.2<-exp_eur_drug_MR_LD0.2
MR_drug_pos<-result_pos 
MR_drug_pos_test<-test_pos
MR_drug_pos_coloc <- MR_drug_coloc

save(MR_drug_pos,MR_drug_pos_test,
     MR_drug_ivs_ori,MR_drug_ivs_clump_LD0.2,MR_drug_pos_coloc,
     file='MR_results_drug_pos.RData') 

save.image('4.Drug_MR.RData') 
