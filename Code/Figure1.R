library(tidyverse)
library(data.table)
library(sf)
library(ggplot2)

site <- readxl::read_xlsx('.../soc.xlsx', sheet = 1) %>%
  as.data.table() %>%
  .[, crop_type := recode(crop_type, 'rice' = 'Rice', 'wheat' = 'Wheat', 'maize' = 'Maize')] %>%
  .[, desc := recode(management, 'RES' = 'Residue retention', 'ROT' = 'Crop rotation', 
                     'RT' = 'Reduced tillage', 'NT' = 'No tillage', 
                     'CC' = 'Crop cover', 'RI' = 'Row Intercropping')] %>%
  rename("Crop type" = crop_type) %>%
  mutate(`Crop type` = factor(`Crop type`, levels = c('Rice', 'Wheat', 'Maize')))

world <- map_data("world") %>%
  subset(region != "Antarctica")

fill_colors <- c(
  "Residue retention" = "#EA8379", "Crop rotation" = "#7DAEE0", 
  "Reduced tillage" = "#B395BD", "No tillage" = "#299D8F", 
  "Crop cover" = "#E9C46A", "Row Intercropping" = "#bac8d3")

shape_values <- c("Rice" = 21, "Wheat" = 24, "Maize" = 22)

create_map <- function(xlim, ylim, region_name, show_legend = FALSE) {
  ggplot() +
    geom_polygon(
      data = world,
      aes(x = long, y = lat, group = group),
      color = "gray60", fill = "#efe9d3", linewidth = 0.1) +
    geom_hline(yintercept = seq(-60, 60, by = 30), color = "gray50", linewidth = 0.3, linetype = "dotted") +
    geom_vline(xintercept = seq(-120, 120, by = 60), color = "gray50", linewidth = 0.3, linetype = "dotted") +
    geom_point(
      data = site,
      aes(x = long, y = lat, fill = desc, shape = `Crop type`),
      color = "black", size = 2.5, stroke = 0.3, show.legend = show_legend) +
    scale_fill_manual(values = fill_colors, name = "Management") +
    scale_shape_manual(values = shape_values, name = "Crop type") +
    scale_x_continuous(
      name = "Longitude", breaks = seq(-180, 180, by = 60), labels = function(x) paste0(x, "°"), position = "bottom") +
    scale_y_continuous(
      name = "Latitude", breaks = seq(-60, 60, by = 30), labels = function(x) paste0(x, "°"), position = "left") +
    coord_fixed(ratio = 1, xlim = xlim, ylim = ylim) +
    geom_rect(aes(xmin = xlim[1], xmax = xlim[2], ymin = ylim[1], ymax = ylim[2]), 
              fill = NA, linewidth = 0.5, linetype = "dashed") +
    theme_bw() +
    theme(
      panel.background = element_rect(fill = "aliceblue"),
      panel.grid.major = element_line(color = "#f8efd3", linewidth = 0.2),
      axis.title = element_text(size = 12),
      axis.text = element_text(size = 10, color = "black"),
      legend.position = "right", legend.box = "vertical",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 10),
      legend.spacing.y = unit(0.8, "cm"),
      legend.background = element_blank(),
      legend.key = element_blank()) +
    ggtitle(region_name)}

ggplot() +
  geom_polygon(
    data = world,
    aes(x = long, y = lat, group = group),
    color = "gray60", fill = "#efe9d3", linewidth = 0.1) +
  geom_hline(yintercept = seq(-60, 60, by = 30), color = "gray50", linewidth = 0.3, linetype = "dotted") +
  geom_vline(xintercept = seq(-120, 120, by = 60), color = "gray50", linewidth = 0.3, linetype = "dotted") +
  geom_point(
    data = site,
    aes(x = long, y = lat, fill = desc, shape = `Crop type`),
    color = "black", size = 1.5, stroke = 0.3) +
  scale_fill_manual(values = fill_colors, name = "Management") +
  scale_shape_manual(values = shape_values, name = "Crop type") +
  scale_x_continuous(
    name = "Longitude", breaks = seq(-180, 180, by = 60), labels = function(x) paste0(x, "°"), position = "bottom") +
  scale_y_continuous(
    name = "Latitude", breaks = seq(-60, 60, by = 30), labels = function(x) paste0(x, "°"), position = "left") +
  coord_fixed(ratio = 1) +
  theme_bw() +
  theme(
    panel.background = element_rect(fill = "aliceblue"),
    panel.grid.major = element_line(color = "#f8efd3", linewidth = 0.2),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10, color = "black"),
    legend.position = "right", legend.box = "vertical",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10),
    legend.spacing.y = unit(0.8, "cm"),
    legend.background = element_blank(),
    legend.key = element_blank())

ggsave("world_map_with_legend.png", width = 10, height = 7, dpi = 300, bg = "white")

create_map(c(70, 130), c(15, 55), "China", show_legend = TRUE) %>%
  ggsave("china_zoom_with_legend.png", width = 8, height = 6, dpi = 300, bg = "white")

create_map(c(-85, -25), c(-40, 0), "South America", show_legend = TRUE) %>%
  ggsave("south_america_zoom_with_legend.png", width = 8, height = 6, dpi = 300, bg = "white")

create_map(c(-125, -65), c(15, 55), "North America", show_legend = TRUE) %>%
  ggsave("north_america_zoom_with_legend.png", width = 8, height = 6, dpi = 300, bg = "white")

create_map(c(-5, 25), c(35, 55), "Europe", show_legend = TRUE) %>%
  ggsave("europe_zoom_with_legend.png", width = 8, height = 6, dpi = 300, bg = "white")


