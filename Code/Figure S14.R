require(data.table);require(ggplot2)
require(viridis);library(nlme);library(MuMIn)
require(patchwork)
require(DALEX);require(ingredients);require(auditor);require(MASS)

source('.../plot_funs.R')
d1 <- fread('.../soc.csv')

for(col in c('ph','clay','soc')){d1[is.na(get(col)), (col) := median(d1[[col]], na.rm = TRUE)]}
cols <- c('mat','map','ph','soc','tn','bd','clay','n_dose')
my.summary = function(x) list(mean = mean(x), sd = sd(x))
db.sum <- d1[, unlist(lapply(.SD, my.summary)), .SDcols = cols]

# standardize numeric columns
d1[, c(cols) := lapply(.SD, scale), .SDcols = cols]

# convert categorial ones to factor
colsc <- c('crop_type','management','soil_layers','aggregate_sizes')
d1[,c(colsc) := lapply(.SD,factor),.SDcols = colsc]

# remove extreme high values for precipitation
d1 <- d1[map <= 4]

# ---- make a model ----
m1 <- lme(yi ~ ph + I(ph^2) + I(n_dose^2) + crop_type + n_dose + clay + soc + mat + map - 1,
          random = ~ 1 | management,
          weights = varFunc(~ log(vi + 0.0001)),
          data = d1, na.action = na.omit)

# ---- STEP 1 - model analysis ----

# what is summary of the model? And select the model coefficients
summary(m1)

# get model statistics for the paper
anova(m1); r.squaredGLMM(m1); AIC(m1)

# get coefficients (for table in manuscript)
m1.coef <- data.table(parm = rownames(t(coefficients(m1)[1,])),
                      value = t(coefficients(m1)[1,]))
setnames(m1.coef, c('parm','value'))
m1.coef[grepl('crop_type',parm), parameter := 'crop type']
m1.coef[grepl('ph',parm), parameter := 'soil pH']
m1.coef[grepl('n_dose',parm), parameter := 'N dose']
m1.coef[grepl('clay',parm), parameter := 'clay content']
m1.coef[grepl('soc',parm), parameter := 'soil organic carbon']
m1.coef[grepl('mat',parm), parameter := 'temperature']
m1.coef[grepl('map',parm), parameter := 'precipitation']
m1.coef[grepl('bd',parm), parameter := 'soil bulk density']
m1.coef[grepl('tn',parm), parameter := 'soil total nitrogen']
m1.coef[,cat := gsub('crop_type|management','',parm)]
m1.coef[,model := 'logSOC']
m1.coef <- m1.coef[,.(model,parameter,cat,coefficient = value)]

# ---- STEP 2 - Variable Importance Plot ----
cols.lm <- c('ph','n_dose','clay','soc','mat','map','crop_type','management')

# make explainer
explainer.soc.lm <- explain(model = m1,
                            data = as.data.frame(d1[, .SD, .SDcols = c(cols.lm, 'yi')]),
                            y = d1[, yi], label = "")

# make a Variance Importance Plot (VIP) on training sets
imp.soc.lm <- ingredients::feature_importance(explainer.soc.lm, loss_function = loss_root_mean_square, type = "difference")

# plot the figure with an own plot function (so that you can change colors etc per figure)
plot(imp.soc.lm)# this gives you the default
p1 <- ggplot_vip(imp.soc.lm, vexclude='yi', ftitle=c('soc'))
ggsave(plot=p1, filename='.../figure_vip_soc.png', width = 13, height = 8, dpi = 600)


# ---- STEP 3 - ALE Plot ----
set.seed(152)
ale.soc.fertcat <- ingredients::accumulated_dependency(explainer.soc.lm, 'management')
p1 <- ggplot_ale(ale.soc.fertcat, ftitle='soc', pncol=1)
ggsave(plot=p1,
       filename='.../figure_ale_fertcat_soc.png',
       width = 30, height = 15, dpi = 600)

# make ALE for numeric variables
ale.soc.clay <- ingredients::accumulated_dependency(explainer.soc.lm, 'clay')
ale.soc.temp <- ingredients::accumulated_dependency(explainer.soc.lm, 'map')
ale.soc.ph <- ingredients::accumulated_dependency(explainer.soc.lm, 'ph')
ale.soc.ndose <- ingredients::accumulated_dependency(explainer.soc.lm, 'n_dose')
p1 <- ggplot_ale(ale.soc.clay, ale.soc.temp, ale.soc.ph, ale.soc.ndose,
                 ftitle=rep(c('soc'),4), pncol=1)
ggsave(plot=p1, filename='.../figure_ale_numeric_soc.png', width = 20, height = 20, dpi = 440)

# ---- STEP 4 - Residual and histogram plots ----
res.lm.soc <- auditor::model_residual(explainer.soc.lm)
plot.soc.res <- ggplot_hist(res.lm.soc) + ggtitle(expression(paste("Residual plot for log-EF SOC")))
plot.soc.mp <- ggplot_onetoone(res.lm.soc) + ggtitle(expression(paste("Residual plot for log-EF SOC")))
p5 <- list(plot.soc.res, plot.soc.mp)
p6 <- patchwork::wrap_plots(p5, ncol=2, axis_titles = 'collect')
ggsave(plot=p6, filename='.../figure_residual_soc.png', width = 25, height = 17, dpi = 600)
ggsave(plot=p6, filename='.../figure_residual_soc.png', width = 25, height = 13, dpi = 600)

# ---- STEP 5 - Combine all plots into one figure (a,b,c,d) ----
p_vip     <- ggplot_vip(imp.soc.lm, vexclude='yi', ftitle=c('soc'))
p_ale_cat <- ggplot_ale(ale.soc.fertcat, ftitle='soc', pncol=1)
p_ale_num <- ggplot_ale(ale.soc.clay, ale.soc.temp, ale.soc.ph, ale.soc.ndose,
                        ftitle=rep(c('soc'),4), pncol=1)
p_res     <- p6  

p_all <- (p_vip | p_ale_cat) / (p_ale_num | p_res) +
  patchwork::plot_annotation(
    tag_levels = list(c("(a)", "(b)", "(c)", "(d)", "(e)", "(f)"))
  ) &
  theme(plot.tag = element_text(size = 22, face = "bold"))

ggsave(plot = p_all,
       filename = ".../Figure_S14.png",
       width = 30, height = 22, dpi = 300)

