library(data.table)
library(tidyverse)
library(ggplot2)
library(cowplot)
library(stringr)
library(readxl)
library(randomForest)

unified_theme <- theme_bw() +
  theme(
    strip.text = element_text(size = 8, color = "black", family = "Arial", face = "bold"),
    axis.text.y = element_text(size = 8, color = "black", family = "Arial"),
    axis.text.x = element_text(size = 8, color = "black", family = "Arial"),
    axis.title = element_text(size = 9, color = "black", family = "Arial", face = "bold"),
    legend.title = element_text(size = 9, color = "black", family = "Arial", face = "bold"),
    legend.text = element_text(size = 8, color = "black", family = "Arial"),
    legend.position = "bottom",
    plot.margin = ggplot2::margin(5, 5, 5, 5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank())

add_group_lines <- function(p, labels) {
  
  groups <- list(
    g1 = c("All"),
    g2 = c("No tillage", "Reduced tillage", "Residue retention",
           "Crop cover", "Crop rotation", "Row Intercropping"),
    g3 = c("<3","3-5","5-10",">10"),
    g4 = c("D1","D2","D3","D4","D5","D6","D7"),
    g5 = c("Non","LM","SM","Mi","SC"))
  
  y_breaks <- c()
  for (g in groups) {
    idx <- which(labels %in% g)
    if (length(idx) > 0) {
      y_breaks <- c(y_breaks, max(idx) + 0.5)}}
  
  y_breaks <- y_breaks[y_breaks < length(labels)]
  
  for (y in y_breaks) {
    p <- p + geom_hline(yintercept = y, linetype = "dashed", color = "grey60")}
  return(p)}

path <- ".../"
files <- list.files(path, pattern = "\\.csv$", full.names = TRUE)

all_data <- rbindlist(lapply(files, function(f) {
  d <- fread(f)
  d$file <- tools::file_path_sans_ext(basename(f))
  return(d)
}), fill = TRUE)

all_data[, n := as.integer(str_extract(label, "(?<=n=)\\d+"))]

all_data[, signif := fifelse(
  pval < 0.05 & mean > 0,  "Positive (P<0.05)",
  fifelse(pval >= 0.05 & mean > 0, "Positive (P≥0.05)",
  fifelse(pval < 0.05 & mean <= 0, "Negative (P<0.05)",
  fifelse(pval >= 0.05 & mean <= 0, "Negative (P≥0.05)", NA_character_))))]

all_data[, stars := fifelse(
  pval < 0.001, "***",
  fifelse(pval < 0.01, "**",
  fifelse(pval < 0.05, "*", "")))]

all_data[, facet_group := fifelse(file == "yield", "Yield",
                                  fifelse(file == "soc", "SOC",
                                  fifelse(file == "poc", "POC",
                                  fifelse(file == "maoc", "MAOC", NA_character_))))]

all_data <- all_data[!is.na(facet_group)]
all_data$facet_group <- factor(all_data$facet_group,
                               levels = c("Yield", "SOC", "POC", "MAOC"))

color_values <- c("Positive (P<0.05)"  = "#AB3A29","Positive (P≥0.05)"  = "#D07F2C","Negative (P<0.05)"  = "#4F6D8F","Negative (P≥0.05)"  = "#13679E")

common_order <- c("All", "No tillage", "Reduced tillage", "Residue retention","Crop cover", "Crop rotation", "Row Intercropping",
                  "<3","3-5","5-10",">10", "D1","D2","D3","D4","D5","D6","D7","Non","LM","SM","Mi","SC")

match_clean <- function(lbls, order_vec) {
  sapply(lbls, function(lbl) {
    matched <- order_vec[sapply(order_vec, function(k) grepl(k, lbl, fixed = TRUE))]
    if (length(matched) > 0) matched[1] else lbl
  }, USE.NAMES = FALSE)}

label_mapping <- c("No tillage" = "NT","Reduced tillage" = "RT","Residue retention" = "RES",
                   "Crop cover" = "CC","Crop rotation" = "ROT", "Row Intercropping" = "RI")

# Yield
yield_order <- c("All", "No tillage", "Reduced tillage", "Residue retention",
                 "Crop cover", "Crop rotation", "Row Intercropping", "<3", "3-5")

yield_data <- all_data[facet_group == "Yield"]
yield_data[, clean_label := match_clean(label, yield_order)]
yield_data <- yield_data[clean_label %in% yield_order]

present_yield_levels <- rev(intersect(yield_order, unique(yield_data$clean_label)))
yield_data[, full_label := factor(clean_label, levels = present_yield_levels)]

p_yield <- ggplot(yield_data,
                  aes(x = mean, y = full_label, color = signif)) +
  geom_point(size = 1.5) +
  geom_errorbarh(aes(xmin = ci.lb, xmax = ci.ub), height = 0.2, linewidth = 0.8) +
  geom_text(aes(x = ci.lb, label = paste0("(", n, ")")), size = 2, hjust = 1.1) +
  geom_text(aes(x = ci.ub, label = stars), size = 4, hjust = -0.3,vjust = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~facet_group, scales = "free_y") +
  scale_color_manual(values = color_values) +
  xlab("Change of Yield (%)") + ylab("") +
  xlim(-20, 20) +
  unified_theme +
  theme(legend.position = "none") +
  scale_y_discrete(labels = function(x) sapply(x, function(lbl) ifelse(lbl %in% names(label_mapping), label_mapping[lbl], lbl)))

labels_yield <- levels(yield_data$full_label)
p_yield <- add_group_lines(p_yield, labels_yield)

# SOC
soc_data <- all_data[facet_group == "SOC"]
soc_data[, clean_label := match_clean(label, common_order)]
present_soc_levels <- rev(intersect(common_order, unique(soc_data$clean_label)))
soc_data[, clean_label := factor(clean_label, levels = present_soc_levels)]

p_soc <- ggplot(soc_data, aes(x = mean, y = clean_label, color = signif)) +
  geom_point(size = 1.5) +
  geom_errorbarh(aes(xmin = ci.lb, xmax = ci.ub), height = 0.2, linewidth = 0.8) +
  geom_text(aes(x = ci.lb, label = paste0("(", n, ")")), size = 2, hjust = 1.1) +
  geom_text(aes(x = ci.ub, label = stars), size = 4, hjust = -0.3,vjust = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~facet_group, scales = "free_y", ncol = 1) +
  scale_color_manual(values = color_values) +
  xlab("Change of SOC (%)") + ylab("") +
  xlim(-65, 30) +  
  unified_theme +
  theme(legend.position = "none") +
  scale_y_discrete(labels = function(x) sapply(x, function(lbl) ifelse(lbl %in% names(label_mapping), label_mapping[lbl], lbl)))
labels_soc <- levels(soc_data$clean_label)
p_soc <- add_group_lines(p_soc, labels_soc)

# POC
poc_data <- all_data[facet_group == "POC"]
poc_data[, clean_label := match_clean(label, common_order)]
present_poc_levels <- rev(intersect(common_order, unique(poc_data$clean_label)))
poc_data[, clean_label := factor(clean_label, levels = present_poc_levels)]

p_poc <- ggplot(poc_data,
                aes(x = mean, y = clean_label, color = signif)) +
  geom_point(size = 1.5) +
  geom_errorbarh(aes(xmin = ci.lb, xmax = ci.ub), height = 0.2, linewidth = 0.8) +
  geom_text(aes(x = ci.lb, label = paste0("(", n, ")")), size = 2, hjust = 1.1) +
  geom_text(aes(x = ci.ub, label = stars), size = 4, hjust = -0.3,vjust = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~facet_group, scales = "free_y", ncol = 1) +
  scale_color_manual(values = color_values) +
  xlim(-30, 130) +
  ylab("") +
  unified_theme +
  theme(legend.position = "none", axis.title.x = element_blank()) +
  scale_y_discrete(labels = function(x) sapply(x, function(lbl) ifelse(lbl %in% names(label_mapping), label_mapping[lbl], lbl)))

labels_poc <- levels(poc_data$clean_label)
p_poc <- add_group_lines(p_poc, labels_poc)

# MAOC
maoc_data <- all_data[facet_group == "MAOC"]
maoc_data[, clean_label := match_clean(label, common_order)]
present_maoc_levels <- rev(intersect(common_order, unique(maoc_data$clean_label)))
maoc_data[, clean_label := factor(clean_label, levels = present_maoc_levels)]

p_maoc <- ggplot(maoc_data,
                 aes(x = mean, y = clean_label, color = signif)) +
  geom_point(size = 1.5) +
  geom_errorbarh(aes(xmin = ci.lb, xmax = ci.ub), height = 0.2, linewidth = 0.8) +
  geom_text(aes(x = ci.lb, label = paste0("(", n, ")")), size = 2, hjust = 1.1) +
  geom_text(aes(x = ci.ub, label = stars), size = 4, hjust = -0.3,vjust = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  facet_wrap(~facet_group, scales = "free_y", ncol = 1) +
  scale_color_manual(values = color_values) +
  xlim(-25, 30) +
  xlab("Change of SOC Component (%)") + ylab("") +
  unified_theme +
  theme(legend.position = "none") +
  scale_y_discrete(labels = function(x) sapply(x, function(lbl) ifelse(lbl %in% names(label_mapping), label_mapping[lbl], lbl)))

labels_maoc <- levels(maoc_data$clean_label)
p_maoc <- add_group_lines(p_maoc, labels_maoc)

p_poc_maoc <- plot_grid( p_poc, p_maoc, ncol = 1,labels = c("(c)", "(d)"),label_size = 10,label_fontface = "bold",label_x = 0.02,label_y = 0.98)

p_yield_soc <- plot_grid( p_yield, p_soc, ncol = 1, rel_heights = c(1, 2),
  labels = c("(a)", "(b)"),label_size = 10,label_fontface = "bold",label_x = 0.02,label_y = 0.98)

legend_plot <- ggplot(all_data, aes(x = mean, y = label, color = signif)) +
  geom_point() +
  scale_color_manual(values = color_values) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 8, face = "bold"),
    legend.text = element_text(size = 8))

legend <- cowplot::get_legend(legend_plot)
final_plot_F2_1 <- plot_grid(plot_grid(p_yield_soc, p_poc_maoc, ncol = 2, rel_widths = c(2, 2)),legend,ncol = 1,rel_heights = c(12, 1))

#Random Forest
data_path <- ".../soc.xlsx"
sheet_name <- 1
control_soc_col <- "soc_c_mean"
treatment_group_col <- "management"
treatment_soc_col <- "soc_t_mean"

selected_indicators <- c("mat", "map", "bd", "tn", "soc", "ph", "clay", "crop_type", "n_dose")
indicator_labels <- c(mat = "MAT",map = "MAP",bd  = "BD",tn  = "TN",soc = "SOC", ph  = "pH", clay = "Clay",crop_type = "Crop",n_dose = "N")
data <- read_excel(data_path, sheet = sheet_name)

analyze_treatment <- function(target_treatment) {
  rom_only_data <- data %>%
    filter(.data[[treatment_group_col]] == target_treatment) %>%
    filter(
      !is.na(.data[[control_soc_col]]),
      !is.na(.data[[treatment_soc_col]]),
      .data[[control_soc_col]] > 0,
      .data[[treatment_soc_col]] > 0) %>%
    mutate(
      rom = .data[[treatment_soc_col]] / .data[[control_soc_col]],
      treatment = .data[[treatment_group_col]]) %>%
    select(id, treatment, all_of(control_soc_col), all_of(treatment_soc_col), rom)
  
  if (nrow(rom_only_data) < 3) return(NULL)
  
  data_with_id <- data %>%
    filter(.data[[treatment_group_col]] == target_treatment) %>%
    select(id, all_of(selected_indicators))
  
  use_indicators <- intersect(selected_indicators, colnames(data_with_id))
  
  rom_indicator_data <- rom_only_data %>%
    left_join(data_with_id, by = "id") %>%
    select(-id)
  
  indicator_medians <- rom_indicator_data %>%
    summarise(across(all_of(use_indicators), ~median(., na.rm = TRUE)))
  
  rom_data_imputed <- rom_indicator_data %>%
    mutate(across(all_of(use_indicators),
                  ~ifelse(is.na(.), indicator_medians[[cur_column()]], .)))
  
  final_n <- nrow(rom_data_imputed)
  if (final_n < 3) return(NULL)
  
  if (final_n >= 10) {
    rf_model <- randomForest(
      x = rom_data_imputed %>% select(all_of(use_indicators)),
      y = rom_data_imputed$rom,
      importance = TRUE,
      ntree = 500)
    imp <- as.data.frame(importance(rf_model))
    imp$indicator <- rownames(imp)
    imp <- imp %>%
      mutate(importance_value = if ("IncNodePurity" %in% colnames(imp)) IncNodePurity else MeanDecreaseGini)
  } else {
    imp <- rom_data_imputed %>%
      select(all_of(use_indicators), rom) %>%
      cor(use = "complete.obs") %>%
      as.data.frame() %>%
      select(rom) %>%
      mutate(indicator = rownames(.), importance_value = abs(rom))}
  
  p_test <- lapply(use_indicators, function(ind) {
    model <- lm(rom ~ ., data = rom_data_imputed[, c("rom", ind), drop = FALSE])
    pval <- summary(model)$coefficients[2, 4]
    data.frame(indicator = ind, p_value = pval)
  }) %>% bind_rows() %>%
    mutate(significance = case_when(
      p_value <= 0.001 ~ "***",p_value <= 0.01  ~ "**", p_value <= 0.05  ~ "*",TRUE ~ ""))
  
  imp <- imp %>%
    left_join(p_test, by = "indicator") %>%
    mutate(
      indicator_label = indicator_labels[indicator],
      importance_scaled = importance_value / max(importance_value),
      treatment = target_treatment)
  return(imp)}

treatments <- c("NT", "RT", "RES", "CC", "ROT", "RI")
importance_all <- lapply(treatments, analyze_treatment) %>% bind_rows()

color_values <- c( RT  = "#C0392B", ROT = "#D98862", RI  = "#F2D88A", RES = "#5f5f5f", NT  = "#7FB3D5", CC  = "#2E5E8C")

importance_all$facet_group <- "Variable Importance"

final_plot_F2_2 <- suppressWarnings(
  ggplot(importance_all,
         aes(x = importance_scaled,
             y = reorder(indicator_label, importance_scaled),
             fill = treatment)) +
    geom_bar(stat = "identity", position = "dodge", width = 0.7) +
    geom_text(aes(label = significance),
              position = position_dodge(width = 0.7),
              hjust = -0.2, vjust = 0.8, size = 4, fontface = "bold") +
    scale_fill_manual(values = color_values) +
    scale_x_continuous(expand = c(0, 0), limits = c(0, 1.2)) +
    labs(x = "Scaled Importance", y = "") +
    facet_wrap(~facet_group, scales = "free_y") +
    unified_theme +
    theme(
      strip.text = element_text(size = 8, face = "bold")) +
    guides(fill = guide_legend(
      title = "Treatment",
      title.theme = element_text(size = 7, face = "bold"),
      label.theme = element_text(size = 7),
      keyheight = unit(0.3, "cm"),
      keywidth  = unit(0.3, "cm"))))
final_plot_F2_2_labeled <- plot_grid(
  final_plot_F2_2,labels = "(e)",label_size = 10,label_fontface = "bold",label_x = 0.02,label_y = 0.98)

combined_plot <- suppressWarnings(
  plot_grid(final_plot_F2_1, final_plot_F2_2_labeled,ncol = 2,rel_widths = c(2,1) ))

ggsave(".../F2.png",plot = combined_plot,width = 179, height = 169, units = "mm", dpi = 300, bg = "white")
