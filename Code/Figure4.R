library(circlize)
library(RColorBrewer)
library(reshape2)

rm(list = ls())

management <- c("NT","RT","RES","CC","ROT","COMP")

soc  <- c(0.109964052,0.144966424,0.042469757,0.03484247,0.052751404,0.255857902)
co2  <- c(0.403238178,0.531591875,0.1557366,0.127767339,0.193439399,0.938230928)
eua  <- c(39.63494328,52.80180559,12.7223825,9.44770127,32.75474991,93.62508986)
scc_l <- c(49.53444056,65.85238612,16.54571604,12.58438944,37.50368716,116.6586591)
scc_m <- c(77.76111304,103.0638174,27.44727808,21.52810318,51.04444513,182.3348241)
scc_h <- c(138.2468398,182.8025986,50.80776815,40.69320403,80.06035505,323.0694633)

df <- data.frame(management,SOC = soc,CO2 = co2,EUA = eua,SCC_L = scc_l,SCC_M = scc_m,SCC_H = scc_h)

df_long <- melt(df, id.vars = "management", variable.name = "variable", value.name = "value")

sector_colors <- c("#fde0c5","#e0f5c0","#d0d2ff","#ffe9a8","#cde7f7","#f7cdd1")
names(sector_colors) <- c("SOC","CO2","EUA","SCC_L","SCC_M","SCC_H")

group_colors <- brewer.pal(6, "Set2")
names(group_colors) <- management

new_sector_names <- c("SOC" = "Increase in Soil Organic Carbon Stock","CO2" = "Offset CO2 Emissions", "EUA" = "European Union Allowance",
                      "SCC_L" = "Social Cost of Carbon (Low)","SCC_M" = "Social Cost of Carbon (Medium)","SCC_H" = "Social Cost of Carbon (High)")


sector_units <- c( "SOC" = "Gt/yr","CO2" = "Gt/yr","EUA" = "USD billion/yr","SCC_L" = "USD billion/yr", 
                   "SCC_M" = "USD billion/yr","SCC_H" = "USD billion/yr")

png("F4.png", width=3000, height=3000, res=300, bg="white")

circos.clear()
circos.par(start.degree = 90, gap.degree = 5,
           track.margin = c(0,0.02), cell.padding = c(0,0,0,0))
circos.initialize(factors = df_long$variable, xlim = c(0,1))

circos.track(factors = df_long$variable, ylim = c(0,1), track.height = 0.05,
             bg.col = sector_colors, bg.border = "black",
             panel.fun = function(x,y){
               circos.text(
                 CELL_META$xcenter,
                 0.5,
                 new_sector_names[CELL_META$sector.index],
                 facing="bending.inside",
                 cex=1.2, font=2, adj=c(0.5,0.5))
             })

circos.trackPlotRegion(factors = df_long$variable, ylim = c(0,1), track.height = 0.55,
                       bg.col = adjustcolor(sector_colors, alpha.f=0.3), bg.border = "black",
                       panel.fun = function(x,y){
                         sector_data <- df_long[df_long$variable==CELL_META$sector.index,]
                         n_bars <- nrow(sector_data)

                         max_value <- max(sector_data$value)
                         y_scale <- 1.2
                         sector_data$y_norm <- sector_data$value / (max_value*y_scale)

                         if(CELL_META$sector.index == "SOC"){
                           at <- c(0, 0.1, 0.2) 
                         } else if(CELL_META$sector.index == "SCC_L"){
                           at <- pretty(c(0, max_value), n=3)
                           at <- at[at < 150]
                         } else if(CELL_META$sector.index == "SCC_H"){
                           at <- pretty(c(0, max_value), n=3)
                           at <- at[at != 400]
                         } else {
                           at <- pretty(c(0, max_value), n=3)}

                         for(a in at){
                           circos.lines(CELL_META$xlim, rep(a/(max_value*y_scale),2), lty=3, col="grey60", lwd=0.8)

                           x_text <- CELL_META$xlim[1] - 0.01
                           circos.text(x_text, a/(max_value*y_scale),
                                       labels=round(a,2),
                                       facing="inside",  #
                                       adj=c(1,0.5),
                                       cex=0.6, col="grey40")  }
                         
                         bar_width <- 0.6/n_bars
                         gap_width <- 0.4/n_bars
                         for(i in 1:n_bars){
                           x_left <- (i-1)*(bar_width+gap_width)+gap_width/2
                           x_right <- x_left+bar_width
                           circos.rect(x_left,0, x_right, sector_data$y_norm[i],
                                       col=group_colors[sector_data$management[i]],
                                       border="white", lwd=1.2)

                           circos.text((x_left+x_right)/2, sector_data$y_norm[i]+0.03,
                                       labels=round(sector_data$value[i],2),
                                       cex=0.7, facing="inside")}

                         circos.text(0.5, 0.95, sector_units[CELL_META$sector.index],
                                     facing="inside", cex=1, font=3, col="black", adj=c(0.5,0.5))})


legend("topright", legend=management, fill=group_colors, bty="n", cex=0.9, title="Management")
title("F4", cex.main=1.5, font.main=2)
dev.off()


png("F4-1.png", width=3000, height=3000, res=300, bg="white")

circos.clear()
circos.par(start.degree = 90, gap.degree = 5,
           track.margin = c(0,0.02), cell.padding = c(0,0,0,0))
circos.initialize(factors = df_long$variable, xlim = c(0,1))

circos.track(factors = df_long$variable, ylim = c(0,1), track.height = 0.05,
             bg.col = sector_colors, bg.border = "black",
             panel.fun = function(x,y){
               circos.text(
                 CELL_META$xcenter,
                 0.5,
                 new_sector_names[CELL_META$sector.index],
                 facing="bending.inside",
                 cex=1.2, font=2, adj=c(0.5,0.5))})

circos.trackPlotRegion(factors = df_long$variable, ylim = c(0,1), track.height = 0.55,
                       bg.col = adjustcolor(sector_colors, alpha.f=0.3), bg.border = "black",
                       panel.fun = function(x,y){
                         sector_data <- df_long[df_long$variable==CELL_META$sector.index,]
                         n_bars <- nrow(sector_data)
                         max_value <- max(sector_data$value)
                         y_scale <- 1.2
                         sector_data$y_norm <- sector_data$value / (max_value*y_scale)
                         
                         if(CELL_META$sector.index == "SOC"){
                           at <- c(0, 0.1, 0.2)
                         } else if(CELL_META$sector.index == "SCC_L"){
                           at <- pretty(c(0, max_value), n=3)
                           at <- at[at < 150]
                         } else if(CELL_META$sector.index == "SCC_H"){
                           at <- pretty(c(0, max_value), n=3)
                           at <- at[at != 400]
                         } else {
                           at <- pretty(c(0, max_value), n=3)}
                         
                         for(a in at){
                           circos.lines(CELL_META$xlim, rep(a/(max_value*y_scale),2), lty=3, col="grey60", lwd=0.8)
                           x_text <- CELL_META$xlim[1] - 0.01
                           circos.text(x_text, a/(max_value*y_scale),
                                       labels=round(a,2),
                                       facing="inside",
                                       adj=c(1,0.5), cex=0.6, col="grey40")}
                         
                         bar_width <- 0.6/n_bars
                         gap_width <- 0.4/n_bars
                         for(i in 1:n_bars){
                           x_left <- (i-1)*(bar_width+gap_width)+gap_width/2
                           x_right <- x_left+bar_width
                           circos.rect(x_left,0, x_right, sector_data$y_norm[i],
                                       col=group_colors[sector_data$management[i]],
                                       border="white", lwd=1.2)
                           
                           circos.text((x_left+x_right)/2, sector_data$y_norm[i]+0.03,
                                       labels=round(sector_data$value[i],2),
                                       cex=0.7, facing="inside")}
                         
                         circos.text(0.5, 0.95, sector_units[CELL_META$sector.index],
                                     facing="inside", cex=1, font=3, col="black")})

title("", cex.main=1.5, font.main=2)
dev.off()

png("F4-2.png", width=1200, height=800, res=300, bg = "transparent")
par(mar=c(3,3,3,3), xpd = TRUE)
plot.new()
legend("center",
       legend = management,fill = group_colors,cex = 1.5,bty = "n",  bg = NA,  title = "Management")
dev.off()



