source("packages.R") 
library(ldscr)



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

metabolic_data_list <- list() 
for (i in 1:nrow(source)) {
  metabolic_trait <- source$traits[i]
  metabolic_data_list[[metabolic_trait]] <- process_metabolic_data(source$links[i], metabolic_trait)
  gc()
} 

df1<-fread("D:/GWAS/Finngen_R12/finngen_R12_I9_CHD.gz")
df1 <- df1 %>%
  transmute(
    SNP = rsids,
    A1 = alt,
    A2 = ref,
    Z = beta / sebeta,
    N = 500348
  ) 
df2<-fread("D:/GWAS/CARDIoGRAM/26343387-GCST003116-EFO_0000378-build37.f.tsv.gz")
df2 <- df2 %>%
  transmute(
    SNP = variant_id ,
    A1 = effect_allele,
    A2 = other_allele,
    Z = beta / standard_error,
    N = 184305
  ) 

all_traits_data <- c(
  metabolic_data_list,
  setNames(list(df2),'CHD'),
  setNames(list(df1),'CHD (finngen)')
) 

rg_res <- 
  ldsc_rg(
    munged_sumstats =  all_traits_data,
    ancestry = 'EUR'
  ) 

save(rg_res,file='rg_res1.Rdata') 

##
ao1<-ao |>
  subset(grepl('34594039',pmid,ignore.case = TRUE)) |>
  select(id,sample_size)
source <- data.frame(
  traits = c('LDLC (UKB)','TG (UKB)','HDLC (UKB)','TC (UKB)',
             'T2DM (UKB)',
             "HbA1c (UKB)", "Glucose (UKB)", 
             'DBP (UKB)', 'SBP (UKB)'),
  id= c('ebi-a-GCST90018961','ebi-a-GCST90018975','ebi-a-GCST90018956','ebi-a-GCST90018974',
        'ebi-a-GCST90018926',
        'ebi-a-GCST90018958','ebi-a-GCST90018955',
        'ebi-a-GCST90018952','ebi-a-GCST90018972'),
  links = c(
    "D:/GWAS/MRU_IEU/GCST90018961.h.tsv.gz",  # LDLC (UKB)
    'D:/GWAS/MRU_IEU/GCST90018975.h.tsv.gz',  # TG (UKB)
    'D:/GWAS/MRU_IEU/GCST90018956.h.tsv.gz',  # HDLC (UKB)
    'D:/GWAS/MRU_IEU/GCST90018974.h.tsv.gz',  # TC (UKB)
    'D:/GWAS/MRU_IEU/GCST90018926.h.tsv.gz',  # T2DM (UKB)
    'D:/GWAS/MRU_IEU/GCST90018958.h.tsv.gz',  # HbA1c (UKB)
    'D:/GWAS/MRU_IEU/GCST90018955.h.tsv.gz',  # Glucose (UKB)
    'D:/GWAS/MRU_IEU/GCST90018952.h.tsv.gz',  # DBP (UKB)
    'D:/GWAS/MRU_IEU/GCST90018972.h.tsv.gz'   # SBP (UKB)
  ),
  type = c(rep("lipid", 4), rep("glucose", 3), rep("blood_pressure", 2))
) |> merge(ao1,by='id') 

process_metabolic_data <- function(file_path, trait,samplesize) {
  cat(sprintf("[3/7] 正在处理代谢性状: %s\n", trait))
  samplesize_metabolic<-samplesize
  df <- fread(file_path) |>
    mutate(N=samplesize_metabolic)
  df <- df %>%
    transmute(
      SNP = rsid,
      A1 = effect_allele,
      A2 = other_allele,
      Z = beta / standard_error,
      N = N
    )
  
  return(df)
}


for (i in 1:nrow(source)) {
  metabolic_trait <- source$traits[i]
  metabolic_samplesize<- source$sample_size[i]
  metabolic_data_list[[metabolic_trait]] <- process_metabolic_data(source$links[i], metabolic_trait,metabolic_samplesize)
  gc()
}  

all_traits_data <- c(
  metabolic_data_list,
  setNames(list(df2),'CHD'),
  setNames(list(df1),'CHD (finngen)')
) 

rg_res <- 
  ldsc_rg(
    munged_sumstats =  all_traits_data,
    ancestry = 'EUR'
  )  

save(rg_res,file='rg_res2.Rdata') 




