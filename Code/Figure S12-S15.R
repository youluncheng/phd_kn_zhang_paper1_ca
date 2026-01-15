
ggplot_hist <- function(...) {
  
  obj <- list(...)
  out <- list()
  for(i in 1:length(obj)){
    
    out[[i]] <- data.table(label = levels(obj[[i]]$`_label_`),
                           residual = obj[[i]]$`_residuals_`)
    
  }
  out <- rbindlist(out)
  out <- out[order(label)]

  if(length(obj) > 1){ 
    
    p <- ggplot(out,aes(x=residual,y=..density..,fill=label)) + 
      geom_histogram(position='identity',fill = '#482173')  +
      geom_density(aes(x=residual,y=..density..),fill = '#482173')+
      facet_wrap(~label,scales = "free_y")
    
  } else {
    
    p <- ggplot(out,aes(x=residual,y=..density..,fill=label)) + 
      geom_histogram(position='identity',fill = '#482173')  +
      geom_density(aes(x=residual,y=..density..),fill = '#482173')  
    
  }
  
  p <- p + theme_bw() + theme(legend.position = 'none',
                              axis.text = element_text(size = 20),
                              axis.title = element_text(size=20),
                              plot.title = element_text(size=22)) 
  
  
  return(p)
}

ggplot_onetoone <- function(...) {
  
  obj <- list(...)

  out <- list()

  for(i in 1:length(obj)){
    
    out[[i]] <- data.table(label = levels(obj[[i]]$`_label_`),
                           obs = obj[[i]]$`_y_`,
                           pred = obj[[i]]$`_y_hat_`)
    
  }
  out <- rbindlist(out)
  out <- out[order(label)]
  out[,label := gsub('_lm','_glm',label)]

  if(length(obj) > 1){ 
    
    p <- ggplot(out,aes(x=obs,y=pred,col='#482173')) + 
      geom_point(fill = '#482173',col='#482173')  + geom_abline(intercept = 0,slope = 1,lty=2)+ 
      facet_wrap(~label)
    
  } else {
    
    p <- ggplot(out,aes(x=obs,y=pred,col='#482173')) + 
      geom_point(fill = '#482173',col='#482173')  + geom_abline(intercept = 0,slope = 1,lty=2)
    
  }
  
  p <- p + theme_bw() + theme(legend.position = 'none',
                              axis.text = element_text(size = 20),
                              axis.title = element_text(size=20),
                              plot.title = element_text(size=22)) + 
    ylab('Predicted SOC') + 
    xlab('Observed SOC')
  
  return(p)
}

ggplot_ale2 <- function(...,type='numeric'){
  
  obj <- list(...)

  out <- list()

  for(i in 1:length(obj)){
    
    out[[i]] <- data.table(parm = unique(obj[[i]]$`_vname_`),
                           label = unique(obj[[i]]$`_label_`),
                           y = obj[[i]]$`_yhat_`,
                           x = obj[[i]]$`_x_`)
    
  }
  out <- rbindlist(out)
  out <- out[order(label)]

  out[,parm:= gsub('ln_','',parm)]

  xaxmax <- min(3,max(out$x))
  xaxmin <- max(-3,min(out$x))

  if(length(obj) > 1){ 
    
    p <- ggplot(out,aes(x=x,y=y,col=parm)) + 
      geom_point()  + geom_smooth()+
      facet_wrap(~label,scales='free')
    
  } else {
    
    p <- ggplot(out,aes(x=x,y=y,col=parm)) + 
      geom_point()  + geom_smooth()
    
  }
  
  p <- p + theme_bw() + theme(legend.position = 'bottom') + 
    ylab('Change in average predicted SOC') + 
    xlab('Change in explanatory variable (scaled to unit variance)') +
    xlim(xaxmin,xaxmax) +
    theme(axis.text.x = element_text(size = 10),
          axis.text.y = element_text(size = 10),
          axis.title = element_text(size=10))
  
  return(p)
}


ggplot_ale <- function(...,ftitle = NULL,pncol = NULL,tsc = 1){
  
  obj <- list(...)

  out = out.cat = out.num = pout.cat = pout.num = list()
  count.cat = count.num = 0

  for(i in 1:length(obj)){

    pt = list()

    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='mat'] <- 'temperature'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='map'] <- 'precipitation'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='bd'] <- 'soil bulk density'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='clay'] <- 'clay content'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='ph'] <- 'soil pH'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='soc'] <- 'SOC'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='tn'] <- 'soil total nitrogen'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='crop_type'] <- 'crop type'
    obj[[i]]$`_vname_`[obj[[i]]$`_vname_`=='n_dose'] <- 'N dose'
    
    if(is.null(ftitle)){
      pt[[i]] <- paste0('Impact of ',unique(obj[[i]]$`_vname_`),"on EF")
      
    } else {
      
      fname <- paste0("impact of ",unique(obj[[i]]$`_vname_`)," ")

      if(ftitle[i]=='soc') pt[[i]] <- substitute(paste(a,"on SOC"),list(a=fname))
    }
    
    if(class(obj[[i]]$`_x_`)=='factor'){
      
      count.cat <- count.cat + 1
      out <- data.table(parm = unique(obj[[i]]$`_vname_`),
                        label = unique(obj[[i]]$`_label_`),
                        y = obj[[i]]$`_yhat_`,
                        x = obj[[i]]$`_x_`,
                        pname = ftitle[i])
      
      p <- ggplot(out,aes(x = x,y = y,color=parm,fill=parm)) + 
        geom_bar(stat='identity',show.legend = FALSE)  +
        facet_wrap(~label,scales='free')
      
      p <- p + theme_bw() + 
        scale_color_viridis_d(name ='driver')+
        scale_fill_viridis_d(name ='driver')+
        ylab(expression(delta*"EF")) + 
        xlab('') +
        theme(axis.text.x = element_text(size = 20),
              axis.text.y = element_text(size = 20),
              axis.title = element_text(size=20),
              plot.title = element_text(size=22),
              strip.background = element_blank(),
              strip.text = element_blank()) +
        ggtitle(label=pt[[i]])
      
      pout.cat[[count.cat]] <- p
      
    } else {
      
      out.num[[i]] <- data.table(parm = unique(obj[[i]]$`_vname_`),
                                 label = unique(obj[[i]]$`_label_`),
                                 y = obj[[i]]$`_yhat_`,
                                 x = obj[[i]]$`_x_`,
                                 pname = ftitle[i])
      
    }
  }
  
  if(length(out.num)>0){

    out <- rbindlist(out.num)

    glevel <- c('soc')
    glevel <- glevel[glevel %in% unique(out$pname)]
    out[,pname := factor(pname,levels = glevel)]

    out2 <- split(out,out$pname)
    
    count.num <- 0
    
    xaxmax <- min(3,max(out$x))
    xaxmin <- max(-3,min(out$x))
    
    for(j in 1:length(out2)){
      
      count.num <- count.num + 1
      
      out3 <- out2[[j]]

      opn <- out3$pname[1]
      if(length(unique(out3$parm))==1){
        fname <- paste0("Impact of ",unique(out3$parm)," ")
      } else {
        fname <- paste0("Impact of site properties ")
      }

      if(opn=='soc') pt <- substitute(paste(a,"on SOC"),list(a=fname))
      
      if(j==1){
        p <- ggplot(out3,aes(x=x,y=y,color=parm,group=parm)) + 
          geom_point(show.legend = TRUE)+ geom_smooth(show.legend = FALSE) 
      } else {
        p <- ggplot(out3,aes(x=x,y=y,color=parm,group=parm)) + 
          geom_point(show.legend = FALSE)  + geom_smooth(show.legend = FALSE)
      }
      
      
      p <- p + theme_bw() + 
        theme(legend.position ='inside',
              legend.position.inside = c(0.2,0.8)) + 
        scale_color_manual(name = 'driver',
                           values = c('soil pH'='red3','N dose'='black','clay content'='green3',
                                      'precipitation'='skyblue','SOC'='gray75','temperature'='orange'))+
        ylab(expression(delta*"soc")) + 
        xlab('Change in variable') +
        xlim(xaxmin,xaxmax) +
        theme(axis.text.x = element_text(size = 20*tsc),
              axis.text.y = element_text(size = 20*tsc),
              axis.title = element_text(size=20*tsc),
              plot.title = element_text(size=22*tsc),
              legend.text = element_text(size=20*tsc),
              legend.title = element_text(size=20*tsc),
              strip.background = element_blank(),
              strip.text = element_blank()
        ) +
        ggtitle(pt) 
      
      if (j==1 & length(unique(out3$parm))>6){p <- p + guides(colour=guide_legend(ncol=2))}
      
      pout.num[[count.num]] <- p
      rm(p)
    }
  }
  
  
  ptout <- as.list(c(pout.cat,pout.num))
  
  if(is.null(pncol)){pncol =  min(length(ptout),4)} else {pncol = pncol}
  p <- patchwork::wrap_plots(ptout, ncol=pncol,axis_titles = 'collect')  
  
  
  return(p)
}


ggplot_pdp <- function(obj, x) {
  
  
  out <- as.data.table(obj$agr_profiles)
  out[,label]
  p <- 
    as_tibble() %>%
    mutate(`_label_` = stringr::str_remove(`_label_`, "^[^_]*_")) %>%
    ggplot(aes(`_x_`, `_yhat_`)) +
    geom_line(data = as_tibble(obj$cp_profiles),
              aes(x = {{ x }}, group = `_ids_`),
              size = 0.5, alpha = 0.05, color = "gray50")
  
  num_colors <- n_distinct(obj$agr_profiles$`_label_`)
  
  if (num_colors > 1) {
    p <- p + geom_line(aes(color = `_label_`), size = 1.2, alpha = 0.8)
  } else {
    p <- p + geom_line(color = "midnightblue", size = 1.2, alpha = 0.8)
  }
  
  p
}

ggplot_vip <- function(...,vexclude = NULL,ftitle = NULL,plotrow = 1){
  
  obj <- list(...)
  
  out <- list()

  for(i in 1:length(obj)){
    
    obj2 <- obj[[i]]
    
    if(!is.null(vexclude)){
      obj2 <- obj2[!obj2$variable %in% c(vexclude),]
    } 
    

    if(is.null(ftitle)){
      pt = pst = list()
      pst[[i]] <- 'created for meta-regression model predicting soc'
      pt[[i]] <- 'Feature importance plot'
    } else {
      pt = pst = list()
      if(ftitle[i]=='soc') pst[[i]] <- expression(paste("created for meta-regression model for SOC"))
      if(ftitle[i]=='soc') pt[[i]] <- expression(paste("Feature importance for SOC"))}

    obj2[obj2$variable=='mat','variable'] <- 'temperature'
    obj2[obj2$variable=='map','variable'] <- 'precipitation'
    obj2[obj2$variable=='bd','variable'] <- 'soil bulk density'
    obj2[obj2$variable=='clay','variable'] <- 'clay content'
    obj2[obj2$variable=='ph','variable'] <- 'soil pH'
    obj2[obj2$variable=='soc','variable'] <- 'SOC'
    obj2[obj2$variable=='tn','variable'] <- 'soil total nitrogen'
    obj2[obj2$variable=='crop_cat','variable'] <- 'crop type'
    obj2[obj2$variable=='ndose','variable'] <- 'N dose'
    
    out[[i]] <- plot(obj2) + theme_bw() + theme(legend.position = 'none') + 
      ggtitle(label=pt[[i]],
              subtitle=pst[[i]])+
      ylab('') +
      theme(axis.text = element_text(size = 20),
            axis.title = element_text(size=18),
            plot.title = element_text(size=20),
            plot.subtitle = element_text(size=18),
            strip.background = element_blank(),
            strip.text = element_blank()) } 
  names(out) <- paste0('p',1:length(obj))
  print(names(out))
  pout <- patchwork::wrap_plots(out, nrow=plotrow)
  
  return(pout)}

rm(list = ls())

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
d1[, c(cols) := lapply(.SD, scale), .SDcols = cols]
colsc <- c('crop_type','management','soil_layers','aggregate_sizes')
d1[,c(colsc) := lapply(.SD,factor),.SDcols = colsc]
d1 <- d1[map <= 4]

#make a model
m1 <- lme(yi ~ ph + I(ph^2) + I(n_dose^2) + crop_type + n_dose + clay + soc + mat + map - 1,
          random = ~ 1 | management,
          weights = varFunc(~ log(vi + 0.0001)),
          data = d1, na.action = na.omit)

#model analysis
anova(m1); r.squaredGLMM(m1); AIC(m1)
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

# Variable Importance Plot

cols.lm <- c('ph','n_dose','clay','soc','mat','map','crop_type','management')

explainer.soc.lm <- explain(model = m1,
                            data = as.data.frame(d1[, .SD, .SDcols = c(cols.lm, 'yi')]),
                            y = d1[, yi], label = "")

imp.soc.lm <- ingredients::feature_importance(explainer.soc.lm, loss_function = loss_root_mean_square, type = "difference")

plot(imp.soc.lm)# this gives you the default
p1 <- ggplot_vip(imp.soc.lm, vexclude='yi', ftitle=c('soc'))
ggsave(plot=p1, filename='.../figure_vip_soc.png', width = 13, height = 8, dpi = 600)


# ALE Plot
set.seed(152)
ale.soc.fertcat <- ingredients::accumulated_dependency(explainer.soc.lm, 'management')
p1 <- ggplot_ale(ale.soc.fertcat, ale.soc.fertcat, ftitle=c('soc','soc'), pncol=1)
ggsave(plot=p1, filename='.../figure_ale_fertcat_soc.png', width = 30, height = 15, dpi = 600)

ale.soc.clay <- ingredients::accumulated_dependency(explainer.soc.lm, 'clay')
ale.soc.temp <- ingredients::accumulated_dependency(explainer.soc.lm, 'map')
ale.soc.ph <- ingredients::accumulated_dependency(explainer.soc.lm, 'ph')
ale.soc.ndose <- ingredients::accumulated_dependency(explainer.soc.lm, 'n_dose')
p1 <- ggplot_ale(ale.soc.clay, ale.soc.temp, ale.soc.ph, ale.soc.ndose,
                 ftitle=rep(c('soc'),4), pncol=1)
ggsave(plot=p1, filename='.../figure_ale_numeric_soc.png', width = 20, height = 20, dpi = 440)

# Residual and histogram plots
res.lm.soc <- auditor::model_residual(explainer.soc.lm)
plot.soc.res <- ggplot_hist(res.lm.soc) + ggtitle(expression(paste("Residual plot for log-EF SOC")))
plot.soc.mp <- ggplot_onetoone(res.lm.soc) + ggtitle(expression(paste("Residual plot for log-EF SOC")))
p5 <- list(plot.soc.res, plot.soc.mp)
p6 <- patchwork::wrap_plots(p5, ncol=2, axis_titles = 'collect')
ggsave(plot=p6, filename='.../figure_residual_soc.png', width = 25, height = 17, dpi = 600)
ggsave(plot=p6, filename='.../figure_residual_soc.png', width = 25, height = 13, dpi = 600)


