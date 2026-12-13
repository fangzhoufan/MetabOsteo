


df<-fread("D:/GWAS/MRU_IEU/GCST90018950.h.tsv.gz")
head(df)

target_genes_list <- list(
  "NR3C1" = list(chr = 5, start = 142657496, end = 142814619), # 糖皮质激素受体
  "PTGS1" = list(chr = 9, start = 122370530, end = 122395705), # COX-1
  "PTGS2" = list(chr = 1, start = 186640944, end = 186649244)  # COX-2
)

window_kb <- 100 * 1000 # 100kb 转换为 bp

extracted_snps_list <- list()

# 循环提取每个基因的数据
for (gene_name in names(target_genes_list)) {
  info <- target_genes_list[[gene_name]]
  region_start <- info$start - window_kb
  region_end   <- info$end   + window_kb
  temp_data <- df %>%
    filter(chromosome == info$chr & 
             base_pair_location >= region_start & 
             base_pair_location <= region_end) %>%
    mutate(Target_Gene = gene_name) 
  extracted_snps_list[[gene_name]] <- temp_data
}

# 合并所有基因的数据
exp_raw_data <- bind_rows(extracted_snps_list)


pval_threshold <- 5e-8 

# 1. 格式化数据 (Mapping your specific column names)
exp_eur_drug <- format_data(
  as.data.frame(exp_raw_data),
  type = "exposure",
  # 关键：这里要对应您 head(df) 里的列名
  snp_col = "rsid",                    
  beta_col = "beta",
  se_col = "standard_error",
  eaf_col = "effect_allele_frequency",
  effect_allele_col = "effect_allele",
  other_allele_col = "other_allele",
  pval_col = "p_value",
  chr_col = "chromosome",
  pos_col = "base_pair_location",
  phenotype_col = "Target_Gene" # 这一列是我们刚才加上去的
) 

# 2. 过滤 P 值 (放在 format 之后处理比较方便)
exp_eur_drug_filtered <- exp_eur_drug %>%
  filter(pval.exposure < pval_threshold)


