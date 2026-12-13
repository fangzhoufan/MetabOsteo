library(dplyr)
library(stringr)
library(forestploter)
library(grid)

plot_mr_forest3_EAS <- function(data,xlim=NULL,col_widths=c(1.8,4.2,3.5,4,2)) {
  fmt_ci <- function(b,se,label) ifelse(is.na(b)|is.na(se),"",sprintf("%s: %.2f (%.2f–%.2f)",label,b,b-1.96*se,b+1.96*se))
  fmt_p <- function(x) ifelse(is.na(x),"",ifelse(x<0.001,"<0.001",ifelse(x<0.01,"<0.01",sprintf("%.3f",x))))
  cat_order <- c("Arthropathies (M00-M25)","Systemic connective tissue disorders (M30-M36)","Dorsopathies (M40-M54)","Soft tissue disorders (M60-M79)","Osteopathies and chondropathies (M80-M94)")
  
  d <- data %>%
    mutate(Major_Category=trimws(Major_Category),.row=row_number(),is_group=FALSE)
  
  group_rows <- d %>%
    distinct(Major_Category) %>%
    mutate(is_group=TRUE)
  
  d <- bind_rows(d,group_rows) %>%
    mutate(Major_Category=factor(Major_Category,levels=unique(c(cat_order,as.character(Major_Category))))) %>%
    arrange(Major_Category,desc(is_group),.row) %>%
    mutate(
      Category_label=str_remove(as.character(Major_Category),"\\s*\\([^)]*\\)$"),
      Exposure=if_else(is_group,"",target),
      Outcome=if_else(is_group,Category_label,str_wrap(coalesce(na_if(phenotype,""),outcome),width=28)),
      LCL_1=b-1.96*se,UCL_1=b+1.96*se,
      LCL_2=b_ld-1.96*se_ld,UCL_2=b_ld+1.96*se_ld,
      LCL_3=b_001-1.96*se_001,UCL_3=b_001+1.96*se_001,
      Beta_text=if_else(is_group,"",paste(fmt_ci(b,se,"IVW"),fmt_ci(b_ld,se_ld,"LD-adj"),fmt_ci(b_001,se_001,"LD 0.01"),sep="\n")),
      P_text=if_else(is_group,"",paste(fmt_p(p),fmt_p(p_ld),fmt_p(p_001),sep="\n"))
    )
  
  plot_table <- d %>%
    transmute(Exposure,Outcome,`MR estimates`=strrep(" ",28),`β (95% CI)`=Beta_text,`P value`=P_text)
  
  if (is.null(xlim)) {
    values <- c(d$LCL_1,d$UCL_1,d$LCL_2,d$UCL_2,d$LCL_3,d$UCL_3,0)
    xlim <- range(pretty(range(values,na.rm=TRUE),n=5))
  }
  ticks_at <- pretty(xlim,n=5)
  ticks_at <- ticks_at[ticks_at>=xlim[1]&ticks_at<=xlim[2]]
  
  tm <- forestploter::forest_theme(
    base_size=11,
    base_family="Times New Roman",
    ci_pch=c(15,16,17),
    ci_col=c("#D32522","#658D36","#0088A5"),
    ci_fill=c("#D32522","#658D36","#0088A5"),
    ci_lwd=3,
    ci_Theight=0,
    refline_gp=grid::gpar(lwd=1,col="black"),
    legend_name="MR method",
    legend_value=c("Conventional IVW","LD-adjusted IVW","LD r² < 0.01"),
    legend_position="top",
    core=list(fg_params=list(hjust=0.5,x=0.5),bg_params=list(fill="white")),
    colhead=list(fg_params=list(fontface="bold",hjust=0.5,x=0.5))
  )
  
  p <- forestploter::forest(
    data=plot_table,
    est=list(d$b,d$b_ld,d$b_001),
    lower=list(d$LCL_1,d$LCL_2,d$LCL_3),
    upper=list(d$UCL_1,d$UCL_2,d$UCL_3),
    ci_column=3,
    sizes=0.6,
    nudge_y=0.4,
    ref_line=0,
    x_trans="none",
    xlim=xlim,
    ticks_at=ticks_at,
    xlab="Beta (95% CI)",
    theme=tm
  )
  
  group_idx <- which(d$is_group)
  p <- forestploter::edit_plot(p,row=group_idx,col=2,which="text",gp=grid::gpar(fontface="bold",col="black"))
  p <- forestploter::edit_plot(p,row=group_idx,which="background",gp=grid::gpar(fill="grey98"))
  
  p <- forestploter::add_border(p,part="header",row=c(0,1),where="bottom",gp=grid::gpar(lwd=1.2))
  
  for (i in seq_len(nrow(d))) {
    p <- forestploter::add_border(p,part="body",row=i,where="bottom",gp=grid::gpar(lwd=0.5,col="grey85"))
  }
  
  p$widths[2:6] <- grid::unit(col_widths,"cm")
  return(p)
}
