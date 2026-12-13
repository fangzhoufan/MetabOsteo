source("packages.R") 

###figure3A####
if(F){
  data1<-read.csv('GBD/IHME-GBD_2021_DATA-70a638d4-1.csv') 
  head(data1,4) 
  table(data1$measure_name,data1$rei_name)
  risk_levels <- c(
    "All quantified risks",
    "Metabolic risks",
    "Behavioral risks",
    "Environmental/\noccupational risks"
  )
  
  risk_cols <- c(
    "All quantified risks" = fig1_palette[1],
    "Metabolic risks" = fig1_palette[2],
    "Behavioral risks" = fig1_palette[3],
    "Environmental/\noccupational risks" = fig1_palette[4]
  )
  
  plot_data <- data1 %>%
    filter(str_detect(measure_name, "DALYs")) %>%
    mutate(
      rei_name = case_when(
        rei_name == "All risk factors" ~ "All quantified risks",
        rei_name == "Environmental/occupational risks" ~ "Environmental/\noccupational risks",
        TRUE ~ rei_name
      ),
      rei_name = factor(rei_name, levels = risk_levels),
      measure_short = "AS-DALY PAF"
    ) %>%
    filter(!is.na(rei_name)) %>%
    select(year, measure_short, rei_name, val, upper, lower)
  
  # 统一PAF单位
  if (max(plot_data$val, na.rm = TRUE) > 1) {
    plot_data <- plot_data %>%
      mutate(across(c(val, upper, lower), ~ .x / 100))
  }
  
  figure3A <- ggplot(plot_data,
                     aes(x = year, y = val, color = rei_name, group = rei_name)) +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(size = 1.5, na.rm = TRUE) +
    facet_wrap(~ measure_short, nrow = 1) +
    scale_color_manual(values = risk_cols, limits = risk_levels, drop = FALSE) +
    scale_x_continuous(
      breaks = seq(1990, 2021, 10),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_continuous(
      labels = percent_format(accuracy = 0.1),
      expand = expansion(mult = c(0.05, 0.12))
    ) +
    labs(x = "Year", y = "PAF", color = "Risk Factors") +
    theme_classic() + my_theme +
    theme(legend.position = "right")
  
  figure3A
  
  
}

###figure3B####
if(F){
  data2<-read.csv('GBD/IHME-GBD_2021_DATA-445b0b52-1.csv') 
  head(data2)
  plot_b_data <- data2 %>%
    filter(
      str_detect(measure_name, "DALYs"),
      metric_name == "Rate",
      age_name == "Age-standardized",
      sex_name == "Both",
      location_name == "Global",
      cause_name == "Musculoskeletal disorders"
    ) %>%
    mutate(
      rei_name = case_when(
        rei_name == "All risk factors" ~ "All quantified risks",
        rei_name == "Environmental/occupational risks" ~
          "Environmental/\noccupational risks",
        TRUE ~ rei_name
      ),
      rei_name = factor(rei_name, levels = risk_levels),
      measure_short = "ASDALYR"
    ) %>%
    filter(!is.na(rei_name)) %>%
    select(year, measure_short, rei_name, val, upper, lower)
  
  figure3B <- ggplot(
    plot_b_data,
    aes(x = year, y = val, color = rei_name, group = rei_name)
  ) +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(size = 1.5, na.rm = TRUE) +
    facet_wrap(~ measure_short, nrow = 1) +
    scale_color_manual(
      values = risk_cols,
      limits = risk_levels,
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = seq(1990, 2021, 10),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_continuous(
      labels = scales::comma,
      expand = expansion(mult = c(0.05, 0.12))
    ) +
    labs(
      x = "Year",
      y = "DALY rate (per 100,000)",
      color = "Risk Factors"
    ) +
    theme_classic() + my_theme +
    theme(legend.position = "right")
  
  figure3B
}

###figure3C####
if(F){
  data3<-read.csv('GBD/IHME-GBD_2021_DATA-03834274-1.csv') 
  head(data3)
  plot_c_data <- data3 %>%
    filter(
      str_detect(measure_name, "DALYs"),
      metric_name == "Number",
      age_name == "All ages",
      sex_name == "Both",
      location_name == "Global",
      cause_name == "Musculoskeletal disorders"
    ) %>%
    mutate(
      rei_name = case_when(
        rei_name == "All risk factors" ~ "All quantified risks",
        rei_name == "Environmental/occupational risks" ~
          "Environmental/\noccupational risks",
        TRUE ~ rei_name
      ),
      rei_name = factor(rei_name, levels = risk_levels),
      measure_short = "DALY counts",
      across(c(val, upper, lower), ~ .x / 1e6)
    ) %>%
    filter(!is.na(rei_name)) %>%
    select(year, measure_short, rei_name, val, upper, lower)
  
  figure3C <- ggplot(
    plot_c_data,
    aes(x = year, y = val, color = rei_name, group = rei_name)
  ) +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_point(size = 1.5, na.rm = TRUE) +
    facet_wrap(~ measure_short, nrow = 1) +
    scale_color_manual(
      values = risk_cols,
      limits = risk_levels,
      drop = FALSE
    ) +
    scale_x_continuous(
      breaks = seq(1990, 2021, 10),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_continuous(
      labels = scales::number_format(accuracy = 0.1),
      expand = expansion(mult = c(0.05, 0.12))
    ) +
    labs(
      x = "Year",
      y = "DALYs (millions)",
      color = "Risk Factors"
    ) +
    theme_classic() + my_theme +
    theme(legend.position = "right")
  
  figure3C
  
}

if(F){
  data1 <- read.csv("GBD/IHME-GBD_2021_DATA-70a638d4-1.csv")
  data2 <- read.csv("GBD/IHME-GBD_2021_DATA-445b0b52-1.csv")
  data3 <- read.csv("GBD/IHME-GBD_2021_DATA-03834274-1.csv")
  
  risk_levels <- c("All quantified risks","Metabolic risks","Behavioral risks","Environmental/occupational risks")
  
  get_gbd <- function(data,metric,age,scale=1) {
    data %>%
      filter(str_detect(measure_name,"DALYs"),metric_name==metric,age_name==age,sex_name=="Both",location_name=="Global",cause_name=="Musculoskeletal disorders",year %in% c(1990,2021)) %>%
      mutate(rei_name=recode(rei_name,"All risk factors"="All quantified risks"),across(c(val,lower,upper),~.x*scale)) %>%
      filter(rei_name %in% risk_levels) %>%
      select(rei_name,year,val,lower,upper)
  }
  paf_data <- get_gbd(data1,"Percent","Age-standardized")
  paf_scale <- if(max(paf_data$val,na.rm=TRUE)<=1) 100 else 1
  paf_data <- paf_data %>%
    mutate(across(c(val,lower,upper),~.x*paf_scale))
  
  rate_data <- get_gbd(data2,"Rate","Age-standardized")
  count_data <- get_gbd(data3,"Number","All ages",1e-6)
  make_change <- function(data,indicator) {
    data %>%
      pivot_wider(names_from=year,values_from=c(val,lower,upper)) %>%
      transmute(
        Risk=rei_name,Indicator=indicator,
        `1990`=sprintf("%.2f (%.2f–%.2f)",val_1990,lower_1990,upper_1990),
        `2021`=sprintf("%.2f (%.2f–%.2f)",val_2021,lower_2021,upper_2021),
        `Absolute change`=round(val_2021-val_1990,2),
        `Relative change (%)`=round(100*(val_2021-val_1990)/val_1990,1)
      )
  }
  
  Table_Sx <- bind_rows(
    make_change(paf_data,"PAF (%)"),
    make_change(rate_data,"ASDALYR (per 100,000)"),
    make_change(count_data,"Attributable DALYs (millions)")
  ) %>%
    mutate(Risk=factor(Risk,levels=risk_levels),Indicator=factor(Indicator,levels=c("PAF (%)","ASDALYR (per 100,000)","Attributable DALYs (millions)"))) %>%
    arrange(Risk,Indicator)
  
  write.xlsx(Table_Sx,"Table_S2_Risk_Attributable_Burden.xlsx")
}


###figure3D####
if(F){
  data4<-read.csv('GBD/IHME-GBD_2021_DATA-1f6527a5-1.csv') 
  head(data4)
  table(data4$measure_name,data4$cause_name)
  
  plot_c_data <- data4 %>%
    filter(
      str_detect(measure_name, "DALYs"),
      rei_name == "Metabolic risks",
      metric_name == "Percent",
      sex_name == "Both",
      age_name == "Age-standardized",
      location_name == "Global"
    ) %>%
    mutate(
      measure_short = "AS-DALY PAF",
      cause_label = case_when(
        cause_name == "Musculoskeletal disorders" ~ "All MSK disorders",
        cause_name == "Osteoarthritis hip" ~ "Hip OA",
        cause_name == "Osteoarthritis knee" ~ "Knee OA",
        TRUE ~ cause_name
      )
    ) %>%
    group_by(cause_label) %>%
    arrange(year, .by_group = TRUE) %>%
    mutate(
      change_pp = (val - val[year == 1990][1]) * 100,
      change_2021 = change_pp[year == 2021][1]
    ) %>%
    ungroup() %>%
    mutate(cause_label = fct_reorder(cause_label, change_2021, .desc = TRUE))
  
  figure3D <- ggplot(
    plot_c_data,
    aes(x = year, y = change_pp, color = cause_label, group = cause_label)
  ) +
    geom_hline(yintercept = 0, linetype = "dashed",
               linewidth = 0.35, color = "grey45") +
    geom_line(linewidth = 0.85, alpha = 0.95) +
    geom_point(size = 1.5, alpha = 0.95) +
    facet_wrap(~ measure_short, nrow = 1) +
    scale_color_manual(
      values = rep(fig1_palette,
                   length.out = nlevels(plot_c_data$cause_label))
    ) +
    scale_x_continuous(
      breaks = seq(1990, 2021, 10),
      expand = expansion(mult = c(0.02, 0.03))
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, " pp"),
      expand = expansion(mult = c(0.08, 0.12))
    ) +
    labs(
      x = "Year",
      y = "Change in metabolic PAF",
      color = "MSK levels"
    ) +
    my_theme +
    theme(legend.position = "right")
  
  figure3D
  
  
  
}

###figure3E####
if(F){
  # 读取数据
  data5.1 <- read.csv("GBD2/Disease/IHME-GBD_2021_DATA-6ce8fbef-1.csv")
  data5.2 <- read.csv("GBD2/Disease/IHME-GBD_2021_DATA-6b55c55f-1.csv")
  
  # 年龄分组
  age_levels <-  c("<5", "5-9", "10-14", "15-19", 
                   "20-24", "25-29", "30-34", "35-39", 
                   "40-44", "45-49", "50-54", "55-59", 
                   "60-64", "65-69", "70-74", "75-79", 
                   "80-84", "85-89", "90-94", "95+")
  
  # 整理数据
  plot5 <- data5.1 %>%
    select(age_name, sex_name, val_bar = val) %>%
    left_join(
      data5.2 %>% select(age_name, sex_name, val_line = val),
      by = c("age_name", "sex_name")
    ) %>%
    mutate(
      age_name = factor(str_remove(age_name, " years"), levels = age_levels),
      sign = if_else(sex_name == "Male", -1, 1),
      bar = val_bar * sign,
      line = val_line * sign
    ) %>%
    filter(!is.na(age_name))
  
  # 双轴缩放
  coeff <- max(abs(plot5$bar), na.rm = TRUE) /
    max(abs(plot5$line), na.rm = TRUE)
  
  # 绘图
  figure3E <- ggplot(plot5, aes(x = age_name)) +
    geom_col(aes(y = bar, fill = sex_name), width = 0.8, alpha = 0.64) +
    geom_line(aes(y = line * coeff, color = sex_name, group = sex_name),
              linewidth = 0.8) +
    geom_point(aes(y = line * coeff, color = sex_name),
               size = 1.5, fill = "white", shape = 21, stroke = 1.5) +
    scale_fill_manual(values = c("Female" = "#D32522", "Male" = "#0088A5")) +
    scale_color_manual(values = c("Female" = "#D32522", "Male" = "#0088A5")) +
    scale_y_continuous(
      breaks = scales::pretty_breaks(n = 6),
      labels = function(x) scales::percent(abs(x), accuracy = 0.01),
      sec.axis = sec_axis(
        ~ . / coeff,
        name = "Metabolic PAF",
        breaks = scales::pretty_breaks(n = 6),
        labels = function(x) scales::percent(abs(x), accuracy = 1)
      )
    ) +
    labs(
      x = "Age (years)",
      y = "DALYs Percentage",
      fill = "MSK DALYs",
      color = "Metabolic PAF"
    ) +
    theme_classic() + my_theme +
    theme(
      legend.position = "right",
      axis.title.x.top = element_text(face = "bold", margin = margin(b = 10)),
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
      panel.grid.major.x = element_line(color = "grey90", linetype = "dashed")
    )
  
  figure3E
  
}

###figure3F####
if(F){
  dir <- "GBD2/Disease"
  
  data6.1 <- read.csv(file.path(dir, "IHME-GBD_2021_DATA-881db156-1.csv"))
  data6.2 <- read.csv(file.path(dir, "IHME-GBD_2021_DATA-977ae963-1.csv"))
  data6.3 <- read.xlsx('GBD/IHME_GBD_SDI_2021_SDI_QUINTILES_Y2024M05D16.xlsx')
  
  # 合并数据并计算相关性
  plot6 <- data6.1 %>%
    select(location_name, rei_name, val_sev = val) %>%
    inner_join(
      data6.2 %>% select(location_name, cause_name, val_daly = val),
      by = "location_name"
    )
  
  cor_data <- plot6 %>%
    group_by(rei_name, cause_name) %>%
    summarise(
      correlation = cor(val_sev, val_daly, use = "complete.obs"),
      p_value = cor.test(val_sev, val_daly)$p.value,
      .groups = "drop"
    ) %>%
    mutate(
      stars = case_when(
        p_value < 0.001 ~ "***",
        p_value < 0.01  ~ "**",
        p_value < 0.05  ~ "*",
        TRUE ~ ""
      ),
      label = if_else(
        abs(correlation) >= 0.45,
        paste0(sprintf("%.2f", correlation), "\n", stars), ""
      ),
      text_color = if_else(abs(correlation) > 0.45, "white", "black")
    )
  
  fmt_p <- function(x) ifelse(is.na(x),NA_character_,ifelse(x<0.001,formatC(x,format="e",digits=2),sprintf("%.3f",x)))
  
  Table_cor_Sx <- cor_data %>%
    mutate(FDR=p.adjust(p_value,method="BH")) %>%
    transmute(
      `Metabolic risk`=rei_name,
      `MSK outcome`=cause_name,
      `Pearson r`=sprintf("%.3f",correlation),
      `P value`=fmt_p(p_value),
      `FDR-adjusted P`=fmt_p(FDR)
    ) %>%
    arrange(`Metabolic risk`,`MSK outcome`)
  write.xlsx(Table_cor_Sx,"Table_S7_Country_Correlations.xlsx",row.names=FALSE)
  
  # 坐标轴顺序
  risk_order <- c(
    "Metabolic risks", "High fasting plasma glucose",
    "High LDL cholesterol", "High systolic blood pressure",
    "High body-mass index",'Low bone mineral density','Kidney dysfunction'
  )
  
  cause_order <- c(
    "Musculoskeletal disorders", "Osteoarthritis",
    "Rheumatoid arthritis", "Gout",
    "Low back pain", "Other musculoskeletal disorders"
  )
  
  # 绘制相关性热图
  figure3F <- ggplot(
    cor_data,
    aes(x = rei_name, y = cause_name, fill = correlation)
  ) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(
      aes(label = label, color = text_color),
      size = 4.5, lineheight = 0.8,
      family = "Times New Roman"
    ) +
    scale_fill_gradient2(
      low = "#0088A5", mid = "#F7F7F7", high = "#D32522",
      midpoint = 0, limits = c(-1, 1), name = "Pearson R"
    ) +
    scale_color_identity() +
    scale_x_discrete(limits = rev(risk_order)) +
    scale_y_discrete(limits = cause_order) +
    coord_flip() +
    labs(
      title = "Country-level correlations between SEV and MSK ASDALYR",
      x = NULL, y = NULL
    ) +
    my_theme +
    theme(
      axis.text.x = element_text(
        angle = 30, hjust = 1, vjust = 1, color = "black"
      ),
      axis.text.y = element_text(color = "black")
    )
  
  figure3F
  
  
  sdi_data <- data6.3 %>%
    transmute(
      location_id = Location.ID,
      SDI = `2021.SDI.Index.Value`,
      SDI_group = cut(
        SDI,
        breaks = c(-Inf, 0.4658, 0.6188, 0.7120, 0.8103, Inf),
        labels = c("Low", "Low-middle", "Middle", "High-middle", "High"),
        right = FALSE
      )
    )
  
  # 2. 提取High LDL cholesterol与总体MSK
  plot7 <- data6.1 %>%
    filter(year == 2021, rei_name == "High LDL cholesterol") %>%
    select(location_id, location_name, SEV = val) %>%
    inner_join(
      data6.2 %>%
        filter(year == 2021, cause_name == "Musculoskeletal disorders") %>%
        select(location_id, ASDALYR = val),
      by = "location_id"
    ) %>%
    left_join(sdi_data, by = "location_id") %>%
    filter(complete.cases(SEV, ASDALYR, SDI_group))
  
  # 3. Pearson相关性
  cor_result <- cor.test(plot7$SEV, plot7$ASDALYR)
  p_label <- if (cor_result$p.value < 0.001) "P < 0.001" else sprintf("P = %.3f", cor_result$p.value)
  
  # 4. 绘制散点图
  figure3G <- ggplot(plot7, aes(x = SEV, y = ASDALYR)) +
    geom_point(aes(color = SDI_group), size = 2.6, alpha = 0.8) +
    geom_smooth(
      aes(group = 1), method = "lm", formula = y ~ x,
      se = TRUE, color = "black", fill = "grey75",
      linewidth = 0.8, alpha = 0.25
    ) +
    scale_color_manual(values = c(
      "Low" = "#0088A5",
      "Low-middle" = "#64B5A5",
      "Middle" = "#E3AD52",
      "High-middle" = "#9467BD",
      "High" = "#D32522"
    )) +
    ggrepel::geom_label_repel(
      data = plot7 %>%
        filter(location_name == "United States of America"),
      aes(label = location_name),
      nudge_x = -8,
      nudge_y = 150,
      size = 3.5,
      color = "black",
      fill = "white",
      family = "Times New Roman",
      box.padding = 0.4,
      point.padding = 0.3,
      min.segment.length = 0,
      segment.color = "black",
      segment.size = 0.5,
      segment.alpha = 0.8,
      max.overlaps = Inf,
      show.legend = FALSE
    ) +
    labs(
      subtitle = sprintf(
        "Pearson r = %.2f, %s, n = %d",
        unname(cor_result$estimate), p_label, nrow(plot7)
      ),
      x = "High LDL cholesterol SEV",
      y = "MSK ASDALYR (per 100,000)",
      color = "SDI group"
    ) +
    theme_classic() + my_theme +
    guides(color = guide_legend(nrow = 2, byrow = TRUE)) +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal"
    )
  
  figure3G
}



layout='
  123
  '
figure3ABC<-figure3A+theme(legend.position = 'none')+
  figure3B+theme(legend.position = 'none')+
  figure3C

ggsave( "figure3ABC.pdf",figure3ABC,width = 12,height = 3.6)
ggsave( "figure3D.pdf",figure3D,width = 5,height = 3.6)
ggsave( "figure3E.pdf",figure3E,width = 7,height = 3.6)
ggsave( "figure3F.pdf",figure3F,width = 7.3,height = 5) 
ggsave( "figure3G.pdf",figure3G,width = 4.7,height = 5) 
