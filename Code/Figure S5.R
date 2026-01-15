#Figure S5
library(tidyverse)
library(reshape2)
library(data.table)
library(metafor)
library(metagear)
library(GGally)

d1 <- readxl::read_xlsx('.../soc.xlsx',sheet = 1)
d1 <- as.data.table(d1)

d2<-d1
CV_soc_t_bar <- mean(d2$soc_t_sd[!is.na(d2$soc_t_sd)] / d2$soc_t_mean[!is.na(d2$soc_t_sd)])
d2$soc_t_sd[is.na(d2$soc_t_sd)] <- d2$soc_t_mean[is.na(d2$soc_t_sd)] * 1.25 * CV_soc_t_bar

CV_soc_c_bar <- mean(d2$soc_c_sd[!is.na(d2$soc_c_sd)] / d2$soc_c_mean[!is.na(d2$soc_c_sd)])
d2$soc_c_sd[is.na(d2$soc_c_sd)] <- d2$soc_c_mean[is.na(d2$soc_c_sd)] * 1.25 * CV_soc_c_bar

d2 <- as.data.table(d2)
setnames(d2,gsub('\\/','_',gsub(' |\\(|\\)','',colnames(d2))))
setnames(d2,tolower(colnames(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose,na.rm=TRUE)]

d2[crop_type=='maize', crop_type := 1]
d2[crop_type=='wheat', crop_type := 2]
d2[crop_type=='rice', crop_type := 3]

d2$crop_type <- as.numeric(d2$crop_type)
d2[management=='NT', management := 7]
d2[management=='RT', management := 8]
d2[management=='RES', management := 9]
d2[management=='CC', management := 10]
d2[management=='ROT', management := 11]
d2[management=='RI', management := 12]

d2$management <- as.numeric(d2$management)

es_soc <- escalc(measure = "ROM", data = d2, 
                 m1i = soc_t_mean, sd1i = soc_t_sd, n1i = repetition,
                 m2i = soc_c_mean, sd2i = soc_c_sd, n2i = repetition)

d02 <- as.data.table(es_soc)

d3 <- d02[,c("mat","map", "clay", "soc", "ph", "n_dose", "crop_type")] 

for(col in names(d3)) {
  if(is.numeric(d3[[col]])) {
    d3[[col]][is.na(d3[[col]])] <- median(d3[[col]], na.rm = TRUE)
  }
}

df=scale(d3[,1:7],center=TRUE,scale=TRUE)

names(d3)<-c("MAT","MAP", "Clay", "SOC", "pH", "N rate", "Crop type")

ggpairs(d3, lower = list(continuous = wrap("cor", size = 8,color="#499BC0")),
        upper = list(continuous = wrap("smooth", size =1.2,color="#FDD786")))+
  theme_bw(base_line_size = 1.05,base_rect_size = 1.05)+
  theme(panel.grid.major=element_blank(),panel.grid.minor=element_blank())+
  theme(axis.text=element_text(colour='black',size=18, face="bold"), strip.text = element_text(color="black", size = 18, face="bold"))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))

ggsave(file = ".../Figure_S5.png",width = 410,height = 297, units = "mm")

