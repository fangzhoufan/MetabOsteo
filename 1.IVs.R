#>GLGC lipid GWAS 数据来源 https://www.ebi.ac.uk/gwas/publications/34887591
#>MAGIC HbA1c Glucose 数据来源：https://www.ebi.ac.uk/gwas/publications/34059833
#>ICP 数据来源：https://www.ebi.ac.uk/gwas/publications/38689001

#>replication :UKB 的数据
if(F){
  data(ao) 
  ao1<-ao |>
    subset(grepl('34594039',pmid,ignore.case = TRUE)) 
  replication_source<-
    data.frame(
      traits = c('LDLC (UKB)','TG (UKB)','HDLC (UKB)','TC (UKB)',
                 'T2DM (UKB)',
                 "HbA1c (UKB)", "Glucose (UKB)", 
                 'DBP (UKB)', 'SBP (UKB)'),
      id= c('ebi-a-GCST90018961','ebi-a-GCST90018975','ebi-a-GCST90018956','ebi-a-GCST90018974',
            'ebi-a-GCST90018926',
            'ebi-a-GCST90018958','ebi-a-GCST90018955',
            'ebi-a-GCST90018952','ebi-a-GCST90018972')
    ) 
  
  exp_rep_eur<-extract_instruments(replication_source$id)
  table(exp_rep_eur$exposure) 
  exp_rep_eur<-exp_rep_eur |>
    dplyr::rename(id=id.exposure) |>
    merge(replication_source,by='id') |> 
    dplyr::select(-exposure) |>
    dplyr::rename(
      id.exposure=id,
      exposure=traits)

  
}

if(F){
  bfile_eur_hg37 <- "data/g1000/1kg.v3/EUR"  
  bfile_eas_hg37 <- "data/g1000/1kg.v3/EAS"
  plink_bin <- "plink.exe"
  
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
  
  EUR_IVs<-list() 
  for (i in 1:nrow(source)) {
    metabolic_trait <- source$traits[i] 
    metabolic_links <- source$links[i] 
    metabolic_type  <- source$type[i]
    
    ##> lipids
    if(metabolic_trait %in% c('LDLC','TG','HDLC','TC')){
      metabolic_df <- fread(metabolic_links) |>
        mutate(pvalue_GC = as.numeric(pvalue_GC),
               phenotype = metabolic_trait) %>%
        dplyr::filter(pvalue_GC < 5e-8) %>%
        as.data.frame() %>%
        format_data(
          type = "exposure",
          snp_col = "rsID",
          effect_allele_col = "ALT", 
          other_allele_col = "REF",
          beta_col = "EFFECT_SIZE",
          se_col = "SE",
          pval_col = "pvalue_GC",
          samplesize_col = "N",
          phenotype_col = "phenotype",
          eaf_col = "POOLED_ALT_AF",
          chr_col = 'CHROM',
          pos_col = 'POS_b37'
        ) |>
        clump_data(bfile = bfile_eur_hg37, plink_bin = plink_bin,
                   clump_kb = 10000, clump_r2 = 0.001)
      EUR_IVs[[metabolic_type]][[metabolic_trait]]<- metabolic_df
      gc()
    }
    
    if(metabolic_trait %in% c('T2DM')){
      metabolic_df <- fread(metabolic_links) |>
        mutate(N=samplesize,
               phenotype = metabolic_trait) |>
        dplyr::filter(p_value < 5e-8) %>%
        as.data.frame() %>%
        format_data(
          type = "exposure",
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
        ) |>
        clump_data(bfile = bfile_eur_hg37, plink_bin = plink_bin,
                   clump_kb = 10000, clump_r2 = 0.001)
      EUR_IVs[[metabolic_type]][[metabolic_trait]]<- metabolic_df
      gc()
    }
    
    if(metabolic_trait %in% c("HbA1c", "Glucose")){
      if(metabolic_trait=='HbA1c'){
        n<-146806
      }else{
        n<-200622
      }
      metabolic_df <- fread(metabolic_links) |>
        mutate(p_value = as.numeric(p_value),
               phenotype = metabolic_trait,
               n=n) %>%
        dplyr::filter(p_value < 5e-8) %>%
        as.data.frame() %>%
        format_data(
          type = "exposure",
          snp_col = "hm_rsid",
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
        ) |> 
        clump_data(bfile = bfile_eur_hg37, plink_bin = plink_bin,
                   clump_kb = 10000, clump_r2 = 0.001)
      EUR_IVs[[metabolic_type]][[metabolic_trait]]<- metabolic_df
      gc()
    }
    
    if(metabolic_trait %in% c('DBP', 'SBP')){
      metabolic_df <- fread(metabolic_links) |>
        mutate(p_value = as.numeric(p_value),
               phenotype = metabolic_trait) %>%
        dplyr::filter(p_value < 5e-8) %>%
        as.data.frame() %>%
        format_data(
          type = "exposure",
          snp_col = "rsid",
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
        ) |> 
        clump_data(bfile = bfile_eur_hg37, plink_bin = plink_bin,
                   clump_kb = 10000, clump_r2 = 0.001)
      EUR_IVs[[metabolic_type]][[metabolic_trait]]<- metabolic_df
      gc()
    }
  } 
  
  exp_eur<-bind_rows(bind_rows(EUR_IVs$lipid),
                     bind_rows(EUR_IVs$glucose),
                     bind_rows(EUR_IVs$blood_pressure))  
  table(exp_eur$exposure) 
  
  saveRDS(exp_eur,'EUR_exp_discovery.rds') 
  saveRDS(exp_rep_eur,'EUR_exp_replication.rds')
}








