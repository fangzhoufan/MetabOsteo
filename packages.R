if(T){ 
  library(patchwork)
  library(dplyr) ###加载R包
  library(purrr) ###加载R包，应用map_dfr函数
  library(MRZhou)
  library(tidyverse)
  library(ggsci)
  library(openxlsx)
  library(sf)
  library(maps)
  library(patchwork)
  library(scales)
  library(ggpubr)  # 用于自动添加 R 值和 P 值
  library(ggrepel) # 如果需要标记国家，这个包很好用
  my_theme<-theme_classic() + 
    theme(
      text = element_text(family = "Times New Roman",size=12),
      strip.text.x = element_text(size = 14, family = "Times New Roman",color = 'black'),
      strip.background.x = element_rect(
        color="black",size=0.8
      ),
      axis.text.y = element_text(size = 12, family = "Times New Roman",color = 'black'),
      axis.text.x = element_text(size = 12, family = "Times New Roman",color = 'black'),
    )
  fig1_palette <- c(
    "#D32522",
    "#658D36",
    "#0088A5",
    "#765691",
    "#C87C7C",
    "#EAA07D",
    "#E3CA13"
  )
} 


