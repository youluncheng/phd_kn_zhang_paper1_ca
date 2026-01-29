library(ggplot2)
library(patchwork)
library(data.table)

plot_lnrr <- function(file_path, title_label) {
  df <- fread(file_path)
  df <- df[!is.na(yi)]
  
  mean_lnrr <- mean(df$yi, na.rm = TRUE)
  se_lnrr <- sd(df$yi, na.rm = TRUE) / sqrt(nrow(df))
  ci_lower <- mean_lnrr - 1.96 * se_lnrr
  ci_upper <- mean_lnrr + 1.96 * se_lnrr
  
  ggplot(df, aes(x = yi)) +
    geom_histogram(aes(y = ..density..), bins = 30,
                   fill = "gray80", color = "white") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "black", linewidth = 1) +
    annotate("rect", xmin = ci_lower, xmax = ci_upper, ymin = 0, ymax = Inf,
             alpha = 0.2, fill = "orange") +
    geom_vline(xintercept = mean_lnrr, color = "orange", linewidth = 1.2) +
    geom_density(color = "orange", linewidth = 1) +
    labs(title = title_label,
         x = "lnRR", y = "Number of observations") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold", hjust = 0))}

dir_path <- ".../yi/"

order_list <- c(
  "yield", "soc", "doc", "roc", "poc", "mbc", "maoc",
  "lfoc", "hfoc", "f_lfoc", "o_lfoc", "loc", "nloc", "h_loc", "m_loc", "l_loc",
  "soc_vl", "soc_l", "soc_ll", "soc_nl", "ts_soc", "tl_soc", "ioc", "hsc", "hu_soc",
  "ha_soc", "fa_soc", "fhac", "chac", "wsoc", "hwc", "cwc", "ahc", "ndoc", "wbsoc",
  "kmno4oc", "cpoc", "fpoc", "npoc", "opoc", "poxc", "sbc", "wfsc")

all_files <- list.files(dir_path, pattern = "_yi_vi\\.csv$", full.names = TRUE)
file_base <- gsub("_yi_vi\\.csv$", "", basename(all_files))

plots <- list()
for (i in seq_along(order_list)) {
  name <- order_list[i]
  match_idx <- which(file_base == name)
  
  if (length(match_idx) == 1) {
    file_path <- all_files[match_idx]
    #title_label <- paste0("(", letters[i], ") ", toupper(name))
    title_label <- toupper(name)
    plots[[length(plots) + 1]] <- plot_lnrr(file_path, title_label)} 

p_all <- wrap_plots(plots, ncol = 5)

ggsave(paste0(dir_path, "lnrr_histogram_all_ordered.png"),
       p_all, width = 18, height = ceiling(length(plots)/5) * 3.5, dpi = 300)

library(data.table)

merged_df <- rbindlist(lapply(seq_along(order_list), function(i) {
  name <- order_list[i]
  match_idx <- which(file_base == name)
  
  if (length(match_idx) == 1) {
    file_path <- all_files[match_idx]
    df <- fread(file_path)
    df <- df[!is.na(yi)]

    df[, variable := name]
    return(df)
  } else {
    return(NULL)
  }
}), fill = TRUE)

output_path <- file.path(dir_path, "merged_all_yi_tables_with_metadata.csv")
fwrite(merged_df, output_path)
