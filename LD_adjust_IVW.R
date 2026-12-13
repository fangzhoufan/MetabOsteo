LD_adjust_IVW <- function(exposure_data, dat, bfile, plink_bin, model = "random") {
  library(dplyr)
  library(purrr)
  library(tibble)
  
  req_exp <- c("id.exposure", "exposure", "SNP")
  req_dat <- c("id.exposure", "id.outcome", "outcome", "SNP", "mr_keep",
               "beta.exposure", "se.exposure", "beta.outcome", "se.outcome", "effect_allele.exposure", "other_allele.exposure")
  stopifnot(all(req_exp %in% names(exposure_data)), all(req_dat %in% names(dat)))
  
  exposure_data <- exposure_data |> mutate(id.exposure = as.character(id.exposure))
  dat <- dat |> mutate(id.exposure = as.character(id.exposure), id.outcome = as.character(id.outcome))
  out_info <- dat |> distinct(id.outcome, .keep_all = TRUE) |> select(id.outcome, outcome)
  dat_split <- split(dat, dat$id.exposure)
  exp_split <- split(exposure_data, exposure_data$id.exposure)
  
  map_dfr(names(exp_split), function(eid) {
    e <- exp_split[[eid]]
    d <- dat_split[[eid]]
    if (is.null(d)) d <- dat[0, ]
    d_split <- split(d, d$id.outcome)
    snps <- unique(as.character(na.omit(e$SNP)))
    
    message("Processing: ", e$exposure[1]) # 每个暴露只计算一次LD矩阵
    ld <- if (length(snps) >= 2) tryCatch(
      ieugwasr::ld_matrix(snps, with_alleles = TRUE, bfile = bfile, plink_bin = plink_bin),
      error = function(err) err
    ) else NULL
    
    map_dfr(seq_len(nrow(out_info)), function(i) {
      oid <- out_info$id.outcome[i]
      h <- d_split[[oid]]
      if (is.null(h)) h <- dat[0, ]
      
      res <- tibble(
        exposure = as.character(e$exposure[1]), outcome = as.character(out_info$outcome[i]),
        id.exposure = eid, id.outcome = oid, method = "LD-adjusted IVW",
        nsnp = n_distinct(h$SNP, na.rm = TRUE), nsnp_used = NA_integer_,
        b = NA_real_, se = NA_real_, pval = NA_real_,
        status = "Failed", error = NA_character_
      )
      
      tryCatch({
        h <- h |> filter(mr_keep %in% TRUE, is.finite(beta.exposure), is.finite(se.exposure),
                         is.finite(beta.outcome), is.finite(se.outcome),
                         beta.exposure != 0, se.exposure > 0, se.outcome > 0) |>
          distinct(SNP, .keep_all = TRUE)
        
        if (nrow(h) < 2) stop("Fewer than 2 usable SNPs")
        if (inherits(ld, "error")) stop(conditionMessage(ld))
        if (is.null(ld) || !is.matrix(ld) || is.null(rownames(ld))) stop("LD matrix unavailable")
        
        ld_snps <- sub("_.*$", "", rownames(ld))
        if (anyDuplicated(ld_snps)) stop("Duplicate SNP IDs in LD matrix")
        idx <- which(ld_snps %in% h$SNP)
        if (length(idx) < 2) stop("Fewer than 2 SNPs in LD reference")
        
        a <- TwoSampleMR::harmonise_ld_dat(h, ld[idx, idx, drop = FALSE]) # 提取子矩阵并对齐等位基因
        if (is.null(a)) stop("LD harmonisation failed")
        h2 <- a$x; R <- a$ld
        res$nsnp_used <- nrow(h2)
        if (nrow(h2) < 2) stop("Fewer than 2 SNPs after LD harmonisation")
        if (!identical(as.character(h2$SNP), rownames(R)) || !identical(rownames(R), colnames(R))) stop("SNP order mismatch")
        if (any(!is.finite(R)) || !isSymmetric(R, tol = 1e-8) || rcond(R) < 1e-8) stop("Unstable LD matrix")
        
        input <- MendelianRandomization::mr_input(
          bx = h2$beta.exposure, bxse = h2$se.exposure,
          by = h2$beta.outcome, byse = h2$se.outcome,
          correlation = R, snps = h2$SNP
        )
        fit <- MendelianRandomization::mr_ivw(input, model = model, correl = TRUE) # 相关工具变量IVW
        if (!all(is.finite(c(fit@Estimate, fit@StdError, fit@Pvalue)))) stop("Non-finite MR estimates")
        
        res$nsnp_used <- as.integer(fit@SNPs)
        res$b <- as.numeric(fit@Estimate)
        res$se <- as.numeric(fit@StdError)
        res$pval <- as.numeric(fit@Pvalue)
        res$status <- "OK"
        res
      }, error = function(err) {
        res$error <- conditionMessage(err)
        res
      })
    })
  })
}
