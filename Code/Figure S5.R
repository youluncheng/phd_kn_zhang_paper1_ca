library(data.table)
library(readxl)
library(metafor)
library(magick)

make_funnel_plot <- function(var_prefix, title_text, sheet_path, sheet = 1) {

  d <- as.data.table(read_xlsx(sheet_path, sheet = sheet))

  t_mean <- paste0(var_prefix, "_t_mean")
  c_mean <- paste0(var_prefix, "_c_mean")
  t_sd   <- paste0(var_prefix, "_t_sd")
  c_sd   <- paste0(var_prefix, "_c_sd")

  d <- d[!is.na(get(t_mean)) & !is.na(get(c_mean))]
  if (nrow(d) < 5) stop(var_prefix, ": k < 5")

  CVt <- mean(d[[t_sd]] / d[[t_mean]], na.rm = TRUE)
  CVc <- mean(d[[c_sd]] / d[[c_mean]], na.rm = TRUE)
  
  d[is.na(get(t_sd)), (t_sd) := get(t_mean) * 1.25 * CVt]
  d[is.na(get(c_sd)), (c_sd) := get(c_mean) * 1.25 * CVc]

  d_es <- escalc(
    measure = "ROM",
    m1i = get(t_mean), sd1i = get(t_sd), n1i = repetition,
    m2i = get(c_mean), sd2i = get(c_sd), n2i = repetition,
    data = d)

  fit <- rma(yi, vi, data = d_es, method = "REML")
  egger <- regtest(fit, model = "lm")
  fsn_v <- fsn(fit$yi, fit$vi)
  tmp <- tempfile(fileext = ".png")
  png(tmp, width = 2000, height = 2100, res = 300)
  par(family = "Times New Roman", mar = c(5, 5, 4, 2))
  
  funnel(
    fit,
    xlab = "Log Ratio of Means",
    ylab = "Standard Error",
    main = title_text,
    cex.main = 2.4, font.main = 2,
    cex.lab = 2.2,
    pch = 16, col = "black")

  usr <- par("usr")
  x <- usr[1] + 0.02 * diff(usr[1:2])
  y <- usr[3] + 0.05 * diff(usr[3:4])
  lh <- 0.07 * diff(usr[3:4])
  
  text(x, y + 2 * lh,
       paste("Egger's test: p =", signif(egger$pval, 4)),
       adj = 0, cex = 1.5, font = 2)
  
  text(x, y + lh,
       "Rosenberg's fail-safe number:",
       adj = 0, cex = 1.5, font = 2)
  
  text(x, y,
       paste0("N=", fsn_v$fsn),
       adj = 0, cex = 1.5, font = 2)

  img <- image_read(tmp)
  file.remove(tmp)
  img}

sheet_path <- ".../soc.xlsx"
output_dir <- ".../publication bias"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

img_soc <- make_funnel_plot(
  var_prefix = "soc",
  title_text = "Funnel Plot SOC",
  sheet_path = sheet_path)

img_yield <- make_funnel_plot(
  var_prefix = "yield",
  title_text = "Funnel Plot Yield",
  sheet_path = sheet_path)

img_soc <- image_annotate(
  img_soc, "(a)",
  location = "+40+60",
  size = 80, weight = 700, font = "Times New Roman")

img_yield <- image_annotate(
  img_yield, "(b)",
  location = "+40+60",
  size = 80, weight = 700, font = "Times New Roman")

final_img <- image_append(
  image_join(list(img_soc, img_yield)),
  stack = FALSE)

image_write(final_img,
  path = file.path(output_dir, "funnel_SOC_Yield.png"),format = "png")

