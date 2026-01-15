library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(terra)
library(ggpubr)

world <- ne_countries(scale = "medium", returnclass = "sf")

plot_template <- function(data, title, breaks = NULL, labels = NULL, limits, colors, mean_value, 
                          legend_title = "SOC change (t/ha)", legend_pos = c(0.12, 0.35)) {
  
  p <- ggplot(data = world) +
    geom_sf(color = "black", fill = "gray92") +
    geom_tile(data = data, aes(x = x, y = y, fill = Calculated_Change)) +
    scale_fill_gradientn(colors = colors,
                         name = legend_title,limits = limits,na.value = NA) +
    theme_void() +
    theme(legend.position = "bottom",
          text = element_text(size = 10, color = "black", family = "Arial"),
          legend.background = element_rect(fill = NA, color = NA),
          panel.border = element_blank(),
          plot.title = element_text(hjust = 0.5, size = 10, color = "black", family = "Arial", face = "bold", margin = ggplot2::margin(b = 5)),
          legend.title = element_text(size = 10, color = "black", family = "Arial", face = "bold"),
          legend.text = element_text(size = 8, color = "black", family = "Arial"),
          legend.key.width = grid::unit(1.5, "cm"),
          legend.key.height = grid::unit(0.3, "cm")) +  
    labs(x = NULL, y = NULL) +
    ggtitle(title) +
    coord_sf(crs = 4326, expand = FALSE)
  return(p)}

color_palette <- colorRampPalette(c("#4f90e6","#7fd1f2","#fff380","#fdb777","#e35235","#d73321"))(200)

replace_extremes_with_mean <- function(data, lower_bound, upper_bound) {
  mean_val <- mean(data$Calculated_Change, na.rm = TRUE)
  data$Calculated_Change <- ifelse(data$Calculated_Change < lower_bound | data$Calculated_Change > upper_bound, mean_val, data$Calculated_Change)
  return(data)}

#NT 
r10 <- terra::rast('../nt_improvement.tif')
r10.p <- as.data.frame(r10, xy = TRUE)
r10.p <- replace_extremes_with_mean(r10.p, lower_bound = -5, upper_bound = 15)
r10.p.mean1 <- paste0(round(mean(r10.p$Calculated_Change), digits = 1), 't/ha')  
p10 <- plot_template(r10.p, "No tillage (NT)",
                     limits = c(-12, 30),
                     colors = color_palette,
                     mean_value = r10.p.mean1)

#RT
r11 <- terra::rast('../rt_improvement.tif')
r11.p <- as.data.frame(r11, xy = TRUE)
r11.p <- replace_extremes_with_mean(r11.p, lower_bound = -5, upper_bound = 15)
r11.p.mean1 <- paste0(round(mean(r11.p$Calculated_Change), digits = 1), 't/ha') 
p11 <- plot_template(r11.p, "Reduced tillage (RT)",
                     limits = c(-12, 30),
                     colors = color_palette,
                     mean_value = r11.p.mean1)

#RES
r12 <- terra::rast('../res_improvement.tif')
r12.p <- as.data.frame(r12, xy = TRUE)
r12.p <- replace_extremes_with_mean(r12.p, lower_bound = -12, upper_bound = 30)
r12.p.mean1 <- paste0(round(mean(r12.p$Calculated_Change), digits = 1), 't/ha') 
p12 <- plot_template(r12.p, "Residue retention (RES)",
                     limits = c(-12, 30),
                     colors = color_palette,
                     mean_value = r12.p.mean1)

#CC
r13 <- terra::rast('../cc_improvement.tif')
r13.p <- as.data.frame(r13, xy = TRUE)
r13.p <- replace_extremes_with_mean(r13.p, lower_bound = -10, upper_bound = 25)
r13.p.mean1 <- paste0(round(mean(r13.p$Calculated_Change, digits = 1), 1), 't/ha')
p13 <- plot_template(r13.p, "Cover cropping (CC)",
                     limits = c(-12, 30),
                     colors = color_palette,
                     mean_value = r13.p.mean1)

#ROT 
r14 <- terra::rast('../rot_improvement.tif')
r14.p <- as.data.frame(r14, xy = TRUE)
r14.p <- replace_extremes_with_mean(r14.p, lower_bound = -4, upper_bound = 6)
r14.p.mean1 <- paste0(round(mean(r14.p$Calculated_Change, digits = 1), 1), 't/ha')
p14 <- plot_template(r14.p, "Crop rotation (ROT)",
                     limits = c(-12, 30),
                     colors = color_palette,
                     mean_value = r14.p.mean1)

#Combined optimal management practices
r4 <- terra::rast('../combined_improvement.tif')
r4.p <- as.data.frame(r4, xy = TRUE)
r4.p <- replace_extremes_with_mean(r4.p, lower_bound = -10, upper_bound = 30)
r4.p.mean1 <- paste0(round(mean(r4.p$Calculated_Change, digits = 1), 1), 't/ha')
p4 <- plot_template(r4.p, "Combined optimal management practices",
                    limits = c(-12, 30),
                    colors = color_palette,
                    mean_value = r4.p.mean1)

p10 <- p10 + theme(plot.margin = margin(l = 10, r = 10))
p11 <- p11 + theme(plot.margin = margin(l = 10, r = 10))
p12 <- p12 + theme(plot.margin = margin(l = 10, r = 10))
p13 <- p13 + theme(plot.margin = margin(l = 10, r = 10))
p14 <- p14 + theme(plot.margin = margin(l = 10, r = 10))
p4 <- p4 + theme(plot.margin = margin(l = 10, r = 10))

p_S10 <- suppressWarnings(
  ggarrange(p10, p11, p12, p13, p14, p4, ncol = 2, nrow = 3,
            labels = c("(a)", "(b)", "(c)", "(d)", "(e)", "(f)"),
            font.label = list(size = 10, color = "black", family = "Arial", face = "bold"),
            common.legend = TRUE,legend = "bottom"))

ggsave(p_S10,file = "../Figure_S10.png",width = 179,height = 155,units = "mm",dpi = 300)

#Figure S9
library(ggplot2)
library(ggpubr)

plot_density <- function(data, title) {
  
  mean_val <- mean(data$Calculated_Change, na.rm = TRUE)
  
  d <- density(data$Calculated_Change, na.rm = TRUE)
  max_y_pct <- max(d$y, na.rm = TRUE) * 100
  text_y <- max_y_pct * 1.3
  
  ggplot(data, aes(x = Calculated_Change)) +
    geom_density(aes(y = after_stat(density * 100)),
                 fill = "#f9877d", alpha = 0.6, color = "black") +
    geom_vline(xintercept = mean_val, 
               linetype = "dashed", color = "#0070C0", linewidth = 0.8) +
    annotate("text", x = mean_val, y = text_y,
             label = paste0("Mean = ", round(mean_val, 1), " t/ha"),
             color = "#0070C0", size = 3, family = "Arial", fontface = "bold", hjust = -0.1) +
    labs(title = title,
         x = "SOC change (t/ha)",  
         y = "Density (%)") +
    theme_minimal(base_size = 7) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"),
          axis.title.y = element_text(size = 7, color = "black", family = "Arial", face = "bold"),
          plot.margin = ggplot2::margin(t = 10, r = 10, b = 10, l = 10)) +
    coord_cartesian(ylim = c(0, max_y_pct * 1.5), expand = FALSE)}

p10_d <- plot_density(r10.p, "No tillage (NT)")
p11_d <- plot_density(r11.p, "Reduced tillage (RT)")
p12_d <- plot_density(r12.p, "Residue retention (RES)")
p13_d <- plot_density(r13.p, "Cover cropping (CC)")
p14_d <- plot_density(r14.p, "Crop rotation (ROT)")
p4_d  <- plot_density(r4.p,  "Combined optimal management practices")

p_density_all <- suppressWarnings(
  ggarrange(p10_d, p11_d, p12_d, p13_d, p14_d, p4_d,
            labels = c("(a)", "(b)", "(c)", "(d)", "(e)", "(f)"),
            font.label = list(size = 10, color = "black", family = "Arial", face = "bold"),ncol = 1, nrow = 6))

ggsave(".../Figure_S9.png", p_density_all, width = 100, height = 169, units = "mm")