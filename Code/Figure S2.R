library(data.table)
library(readxl)
library(metafor)
library(magick)

make_funnel_plot <- function(var_prefix, sheet_path, output_dir) {

  d1 <- read_xlsx(sheet_path, sheet = 1)
  d1 <- as.data.table(d1)

  t_mean <- paste0(var_prefix, "_t_mean")
  c_mean <- paste0(var_prefix, "_c_mean")
  t_sd   <- paste0(var_prefix, "_t_sd")
  c_sd   <- paste0(var_prefix, "_c_sd")

  d2 <- d1[!is.na(get(t_mean)) & !is.na(get(c_mean))]

  CVt <- mean(d2[[t_sd]] / d2[[t_mean]], na.rm = TRUE)
  d2[is.na(get(t_sd)), (t_sd) := get(t_mean) * 1.25 * CVt]
  
  CVc <- mean(d2[[c_sd]] / d2[[c_mean]], na.rm = TRUE)
  d2[is.na(get(c_sd)), (c_sd) := get(c_mean) * 1.25 * CVc]

  d02 <- escalc(
    measure = "ROM",
    m1i = get(t_mean), sd1i = get(t_sd), n1i = repetition,
    m2i = get(c_mean), sd2i = get(c_sd), n2i = repetition,
    data = d2
  )
  d02 <- as.data.table(d02)

  fit_all <- rma(yi, vi, data = d02, method = "REML")
 
  egger_res <- regtest(fit_all, model = "lm")
  fsn_res <- fsn(fit_all$yi, fit_all$vi)

  temp_img <- tempfile(fileext = ".png")
  png(temp_img, width = 2000, height = 2100, res = 300)
  
  par(family = "Times New Roman", col = "black", mar = c(5, 5, 4, 2))

  x_min <- min(d02$yi, na.rm = TRUE)
  x_max <- max(d02$yi, na.rm = TRUE)
  x_pad <- 0.05 * (x_max - x_min)
  x_lim <- c(x_min - x_pad, x_max + x_pad)
  
  y_min <- 0
  y_max <- max(sqrt(d02$vi), na.rm = TRUE)
  y_pad <- 0.05 * (y_max - y_min)
  y_lim <- c(y_min, y_max + y_pad)
  
  x_at <- seq(x_lim[1], x_lim[2], length.out = 5)
  y_at <- seq(y_lim[1], y_lim[2], length.out = 5)
  
  funnel(
    fit_all,
    xlab = "Log Ratio of Means",
    ylab = "Standard Error",
    main = paste0("Funnel Plot-", toupper(var_prefix)),
    cex.main = 2.4, font.main = 2,
    cex.lab = 2.2, font.lab = 1,
    col = "black", pch = 16,
    shade = FALSE, legend = FALSE,
    xlim = x_lim, ylim = y_lim,
    xaxt = "n", yaxt = "n"
  )

  axis(1, at = x_at, labels = round(x_at, 2), cex.axis = 1.8, font = 1)
  axis(2, at = y_at, labels = round(y_at, 2), cex.axis = 1.8, font = 1)

  usr <- par("usr")
  x_left <- usr[1] + 0.02 * (usr[2] - usr[1])
  y_bottom <- usr[3] + 0.05 * (usr[4] - usr[3])
  line_height <- 0.07 * (usr[4] - usr[3])
  
  text(x_left, y_bottom + 2*line_height,
       labels = paste("Egger's test: p =", signif(egger_res$pval, 4)),
       cex = 1.5, adj = 0, font = 2)
  
  text(x_left, y_bottom + line_height,
       labels = "Rosenberg's fail-safe number:",
       cex = 1.5, adj = 0, font = 2)
  
  text(x_left, y_bottom,
       labels = paste0(
         "N=", fsn_res$fsn,
         "   P < ", ifelse(fsn_res$pval < 0.0001, "0.0001", signif(fsn_res$pval, 4))
       ),
       cex = 1.5, adj = 0, font = 2)
  
  box(lwd = 1.5, col = "black")
  dev.off()

  canvas <- image_read(temp_img)
  output_path <- file.path(output_dir, paste0(var_prefix, ".png"))
  image_write(canvas, path = output_path, format = "png")
  file.remove(temp_img)
}

sheet_path <- ".../soc.xlsx"
output_dir <- ".../publication bias"

vars <- c("yield", "soc", "doc", "roc", "poc", "mbc", "maoc", "lfoc", "hfoc", "f_lfoc", "o_lfoc", "loc", "nloc", "h_loc", "m_loc", "l_loc","soc_l", "ts_soc", "tl_soc", "ioc", "hsc",
          "hu_soc", "ha_soc", "fa_soc", "fhac", "chac", "wsoc", "hwc","ndoc", "wbsoc", "kmno4oc", "cpoc", "fpoc",  "opoc",  "sbc", "wfsc")


library(magick)
output_dir <- ".../publication bias"
output_file <- file.path(output_dir, "funnel_all_6x6.png")

vars <- c(
  "yield", "soc", "doc", "roc", "poc", "mbc", "maoc",
  "lfoc", "hfoc", "f_lfoc", "o_lfoc", "loc", "nloc", "h_loc", "m_loc", "l_loc",
  "soc_l", "ts_soc", "tl_soc", "ioc", "hsc",
  "hu_soc", "ha_soc", "fa_soc", "fhac", "chac", "wsoc", "hwc",
  "ndoc", "wbsoc", "kmno4oc", "cpoc", "fpoc", "opoc", "sbc", "wfsc")

img_files <- file.path(output_dir, paste0(vars, ".png"))
img_list <- lapply(img_files, function(f) {
  if (file.exists(f)) {
    image_read(f)
  } else {
    image_blank(width = 2000, height = 2100, color = "white")
  }
})

n_col <- 6
rows <- split(seq_along(img_list), ceiling(seq_along(img_list) / n_col))

row_imgs <- lapply(rows, function(idx) {
  image_append(image_join(img_list[idx]), stack = FALSE)
})

final_img <- image_append(image_join(row_imgs), stack = TRUE)

image_write(final_img, path = output_file, format = "png")


