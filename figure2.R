source("packages.R") 

###figure2A
if(F){
  data1<-read.csv('GBD/Disease/IHME-GBD_2021_DATA-f6213081-1.csv') 
  plot_data <- data1 %>%
    dplyr::filter(cause_name=='Musculoskeletal disorders') |>
    # 1. 筛选+重命名 (select可以直接改名)
    select(measure = measure_name, location = location_name, metric = metric_name, 
           sex = sex_name, age = age_name, year, val) %>% 
    # 2. 过滤行 (逻辑合并)
    filter(age == "Age-standardized", 
           metric == "Rate", 
           sex == "Both",
           location %in% c("Global", "High SDI", "High-middle SDI", 
                           "Middle SDI", "Low-middle SDI", "Low SDI")) %>%
    # 3. 变量重构与因子排序 (核心简化点)
    mutate(
      # 生成分面标签 (利用 case_when 映射)
      facet_label = case_when(
        measure == "Prevalence" ~ "ASPR per 100,000",
        measure == "Incidence" ~ "ASIR per 100,000",
        measure == "Deaths"     ~ "ASDR per 100,000",
        str_detect(measure, "DALYs") ~ "ASDALYR per 100,000", # 模糊匹配更简洁
        TRUE ~ measure
      ),
      
      # 在 mutate 内部直接锁定因子顺序 (避免外部赋值)
      Location = factor(location, levels = c("Global", "High SDI", "High-middle SDI", 
                                             "Middle SDI", "Low-middle SDI", "Low SDI")),
      facet_label = factor(facet_label, levels = c("ASPR per 100,000", "ASIR per 100,000", 
                                                   "ASDR per 100,000", "ASDALYR per 100,000"))
    ) 
  
  ###figrue2A####
  figure2A<-ggplot(plot_data, aes(x = year, y = val, color = Location)) +
    geom_line(linewidth = 0.8) +  # 新版ggplot2推荐用linewidth代替size
    geom_point(size = 1.5) +
    scale_color_manual(values = fig1_palette[1:6]) +
    facet_wrap(~facet_label, scales = "free_y", ncol = 4) +
    my_theme+
    theme(
      strip.text.x = element_text(size = 13, color = "black"), 
      strip.background = element_rect(colour = "black", fill = "white"),
      axis.title = element_blank(),
      axis.text = element_text(color = "black"),
      legend.text = element_text(size = 11, family = "Times New Roman"),
      legend.title = element_text(size = 11, family = "Times New Roman"),
      legend.position = "top",
      panel.grid.minor = element_blank()
    ) +
    guides(color = guide_legend(nrow = 1, byrow = TRUE))  +
    labs(x='',y='')
  figure2A 
}


###figrue2B####
if(F){
  ##
  data2<-read.csv('GBD/Disease/IHME-GBD_2021_DATA-826ab001-1.csv') 
  length(table(data2$location_name)) #
  length(table(data2$year)) #1990-2021
  
  target_locations <- c( 
    'Global', 
    'Low SDI', 'Low-middle SDI', 'Middle SDI', 'High-middle SDI', 'High SDI',
    'Andean Latin America', 'Australasia', 'Caribbean', 'Central Asia',
    'Central Europe', 'Central Latin America', 'Central Sub-Saharan Africa',
    'East Asia', 'Eastern Europe', 'Eastern Sub-Saharan Africa',
    'High-income Asia Pacific', 'High-income North America',
    'North Africa and Middle East', 'Oceania', 'South Asia',
    'Southeast Asia', 'Southern Latin America', 'Southern Sub-Saharan Africa',
    'Tropical Latin America', 'Western Europe', 'Western Sub-Saharan Africa'
  )
  measures <- c("Prevalence", "Incidence", "Deaths", "DALYs") 
  
  source('get_gbd_table_row.R')
  
  Table1 <- purrr::map_dfr(measures, function(m) {
    get_gbd_table_row(
      data = data2, 
      measure_target = m, 
      start_year = 1990, 
      end_year = 2021, 
      location_list = target_locations
    )
  })
  # 重命名列名以符合论文 Table 1 格式
  colnames(Table1) <- c("Measure", "Location", 
                        "Number (1990)", "Number (2021)", 
                        "ASR (1990)", "ASR (2021)", 
                        "EAPC (1990-2021)")
  ###Table1####
  write.xlsx(Table1, file = "Table1.xlsx", row.names = FALSE) 
  
  
  ###figure2B####
  data3<-read.csv('GBD/Disease/IHME-GBD_2021_DATA-66d78e3a-1.csv') 
  unique(data3$location_name)
  data3<- data3|>
    mutate(
      measure_name = case_when(
        measure_name == "Prevalence" ~ "ASPR per 100,000",
        measure_name == "Incidence" ~ "ASIR per 100,000",
        measure_name == "Deaths"     ~ "ASDR per 100,000",
        str_detect(measure_name, "DALYs") ~ "ASDALYR per 100,000",
        TRUE ~ measure_name
      )) 
  source('plot_gbd_map.R')
  figureS2.1<-generate_final_gbd_map(data3, target_measure = "ASPR per 100,000") 
  figureS2.2<-generate_final_gbd_map(data3, target_measure = "ASIR per 100,000") 
  figureS2.3<-generate_final_gbd_map(data3, target_measure = "ASDR per 100,000") 
  figureS2.4<-generate_final_gbd_map(data3, target_measure = "ASDALYR per 100,000") 
  figureS2<-(figureS2.2)/(figureS2.3|figureS2.4) 
  
  ggsave("figure2B.pdf", figureS2, 
         width = 20, height = 12, limitsize = FALSE) 
  

  
  
  data4<-read.csv('GBD/IHME-GBD_2021_DATA-4feffe53-1.csv') 
  unique(data4$location_name)
  data4<-data4|>
    mutate(
      measure_name = case_when(
        measure_name == "Prevalence" ~ "ASPR per 100,000",
        measure_name == "Incidence"  ~ "ASIR per 100,000",
        measure_name == "Deaths"     ~ "ASDR per 100,000",
        str_detect(measure_name, "DALYs") ~ "ASDALYR per 100,000",
        TRUE ~ measure_name
      )
    )
  
  source('plot_gbd_eapc_map.R')
  figure2C<-plot_gbd_eapc_map(
    data = data4,
    target_measure = "ASPR per 100,000",
    start_year = 1990,
    end_year = 2021
  )
  
  layout <- "
1
1
2
2
2
2
2
3
3
3
3
3
"
  figure2<-figure2A+figureS2.1+figure2C+plot_layout(design = layout)
  figure2
  ggsave(
    filename = "Figure2.pdf",
    plot = figure2,
    width = 10,
    height = 13,
    units = "in",
    device = cairo_pdf
  )
}





