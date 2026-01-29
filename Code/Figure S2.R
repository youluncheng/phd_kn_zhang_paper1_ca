#Figure S4

library(data.table); library(gridExtra); library(cowplot)

d1 <- readxl::read_xlsx('.../soc.xlsx',sheet = 1)
d1 <- as.data.table(d1)

p1 <- ggplot(data = d1, aes(x=mat))+
  geom_histogram(binwidth=1,fill="#bccbe8", 
                 color="#1d73b6", alpha=0.5)+
  theme_bw()+labs(x= "MAT (°C)", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))

p2 <- ggplot(data = d1, aes(x=map))+
  geom_histogram(binwidth=70,fill="#c6dfb8", 
                 color="#24a645", alpha=0.5)+
  theme_bw()+ labs(x= "MAP (mm)", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5)) 

p3 <- ggplot(data = d1, aes(x=clay))+
  geom_histogram(binwidth=1.5,fill="#fcd5b4", 
                 color="#f27830", alpha=0.5)+
  theme_bw()+ labs(x= "Clay (%)", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5)) 

p4 <- ggplot(data = d1, aes(x=soc))+
  geom_histogram(binwidth=2.5,fill="#d7cae4", 
                 color="#8768a6", alpha=0.5)+
  theme_bw()+ labs(x= "SOC (g/kg)", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5)) 

p5 <- ggplot(data = d1, aes(x=ph))+
  geom_histogram(binwidth=0.13,fill="#e8e7bb", 
                 color="#bdbf32", alpha=0.5)+
  theme_bw()+ labs(x= "pH", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5)) 

p6 <- ggplot(data = d1, aes(x=n_dose))+
  geom_histogram(binwidth=25,fill="#d5ebf0", 
                 color="#6dc2d2", alpha=0.5)+
  xlim(0, 900)+
  theme_bw()+ labs(x= "N rate (kg/ha)", y= "Count")+ theme(axis.title= element_text(size=22, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5))+ theme(axis.text = element_text(size=20, family="sans", color="black", face= "bold", vjust=0.5, hjust=0.5)) 

plot_grid(p1, p2, p3, p4, p5, p6, ncol=2, nrow=3, labels= c("a", "b", "c", "d", "e", "f"), label_size=28, label_fontfamily = "sans", label_fontface = "bold", label_colour = "black", label_x = -0.01, label_y = 1.02)

ggsave(file = ".../Figure_S4.png",width = 410,height = 297, units = "mm", dpi=300)


