plot_mr_forest_EAS <- function(data,col_widths=c(1.8,4.2,3.5,4,2)) {
  fmt_p <- function(x) case_when(is.na(x)~"NA",x<0.001~"<0.001",x<0.01~"<0.01",TRUE~sprintf("%.3f",x))
  
  d <- data %>%
    mutate(
      Exposure=trait,
      Outcome=case_when(outcome=="M13_ARTHROSIS_KNEE"~"Knee arthrosis",TRUE~gsub("_"," ",outcome)),
      Outcome=stringr::str_wrap(Outcome,width=20),
      OR_Meta=exp(b_meta),LCL_Meta=exp(b_meta-1.96*se_meta),UCL_Meta=exp(b_meta+1.96*se_meta),
      OR_UKB=exp(b_ukb),LCL_UKB=exp(b_ukb-1.96*se_ukb),UCL_UKB=exp(b_ukb+1.96*se_ukb),
      OR_text=sprintf("Meta: %.2f (%.2f–%.2f)\nUKB:  %.2f (%.2f–%.2f)",OR_Meta,LCL_Meta,UCL_Meta,OR_UKB,LCL_UKB,UCL_UKB),
      P_text=paste(fmt_p(p_meta),fmt_p(p_ukb),sep="\n")
    )
  
  plot_table <- d %>%
    transmute(Exposure,Outcome,`MR estimates`="                         ",`OR (95% CI)`=OR_text,`P value`=P_text)
  
  tm <- forestploter::forest_theme(
    base_size=11,
    base_family="Times New Roman",
    ci_pch=c(15,16),
    ci_col=c("#D32522","#0088A5"),
    ci_fill=c("#D32522","#0088A5"),
    ci_lwd=3,
    ci_Theight=0,
    refline_gp=grid::gpar(lwd=1,col="black"),
    legend_name="IVW source",
    legend_value=c("Meta IVW","UKB IVW"),
    legend_position="top",
    core=list(fg_params=list(hjust=0.5,x=0.5),bg_params=list(fill="white")),
    colhead=list(fg_params=list(fontface="bold",hjust=0.5,x=0.5))
  )
  
  p <- forestploter::forest(
    data=plot_table,
    est=list(d$OR_Meta,d$OR_UKB),
    lower=list(d$LCL_Meta,d$LCL_UKB),
    upper=list(d$UCL_Meta,d$UCL_UKB),
    ci_column=3,
    sizes=0.6,
    nudge_y=0.4,
    ref_line=1,
    x_trans="log",
    xlim=c(min(0.8,d$LCL_Meta,d$LCL_UKB,na.rm=TRUE)*0.95,max(3.3,d$UCL_Meta,d$UCL_UKB,na.rm=TRUE)*1.05),
    ticks_at=c(0.8,1,1.5,2,3),
    xlab="Odds ratio (95% CI)",
    theme=tm
  )
  
  p <- forestploter::add_border(p,part="header",row=c(0,1),where="bottom",gp=grid::gpar(lwd=1.2))
  
  for (i in seq_len(nrow(d))) {
    p <- forestploter::add_border(p,part="body",row=i,where="bottom",gp=grid::gpar(lwd=0.5,col="grey85"))
  }
  
  p$widths[2:6] <- grid::unit(col_widths,"cm")
  return(p)
}
