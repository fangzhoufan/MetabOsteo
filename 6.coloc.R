source("packages.R") 
source("Coloc_easy.R")
source("run_coloc.R")

if(T){
  load("MR_results_drug_pos.RData") 
  drug <- bind_rows(
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet1') |> mutate(Type = 'Lipid-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet2') |> mutate(Type = 'Glucose-lowering drugs'),
    read.xlsx("drug_targets.xlsx",
              sheet = 'Sheet3') |> mutate(Type = 'Antihypertensive drugs')
  ) 
  
  finngen <-  read_tsv("D:/finngen_R12_M13/finngen_R12_manifest.tsv") |> 
    dplyr::filter(category=='XIII Diseases of the musculoskeletal system and connective tissue (M13_)') |>
    dplyr::mutate(samplesize=num_cases+num_controls) 
  
  drug_imp<-unique(MR_drug_ivs_clump_LD0.2$exposure) 
  MR_drug_ivs_ori_imp<-MR_drug_ivs_ori|>
    dplyr::filter(Target_Gene %in% drug_imp) |>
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
  table(MR_drug_ivs_ori_imp$Target_Gene)
  
  ##Coloc analysis
  Coloc_list<-list()
  
  gwas_files <- list.files("D:/finngen_R12_M13/finngen_data", pattern = "\\.gz$", full.names = TRUE) 
  result_list <- list()
  for (i in seq_along(gwas_files)) {
    file <- gwas_files[i] 
    trait_name <- gsub("finngen_R12_|\\.gz", "", basename(file))
    matched_row <- finngen %>%
      filter(grepl(trait_name, phenocode) | grepl(trait_name, phenotype))
    
    gwas<-fread(file,data.table = F)  |>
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
    
    df<- run_coloc_batch(
      MR_drug_ivs_ori_imp,
      gwas, 
      genes = NULL,
      gene_col = "Target_Gene",
      type1 = 'quant',
      type2 = 'cc',
      100000,matched_row$samplesize[1],
      n_cores = 1, 
      show_progress = TRUE,
      plot = T,
      plot_threshold = 0.5,
      coloc_population = "EUR",
      disease_name = matched_row$phenocode[1],
      plot_dir = "coloc_fig"
    ) 
    
    Coloc_list[[trait_name]] <- df
    cat(sprintf("[%d/%d] Processed: %s \n", 
                i,length(gwas_files), 
                matched_row$phenocode[1])) 
    gc()
  
  } 
  save(Coloc_list,file='Coloc_list.rds') 
}  
  











