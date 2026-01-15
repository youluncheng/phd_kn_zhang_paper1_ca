
library(data.table)
library(metafor)
library(metagear)

d1 <- readxl::read_xlsx('.../soc.xlsx',sheet = 1)
d1 <- as.data.table(d1)

d2<-d1
d2 <- d2[!is.na(soc_t_mean)]
CV_soc_t_bar<-mean(d2$soc_t_sd[is.na(d2$soc_t_sd)==FALSE]/d2$soc_t_mean[is.na(d2$soc_t_sd)==FALSE])
d2$soc_t_sd[is.na(d2$soc_t_sd)==TRUE]<-d2$soc_t_mean[is.na(d2$soc_t_sd)==TRUE]*1.25*CV_soc_t_bar
CV_soc_c_bar<-mean(d2$soc_c_sd[is.na(d2$soc_c_sd)==FALSE]/d2$soc_c_mean[is.na(d2$soc_c_sd)==FALSE])
d2$soc_c_sd[is.na(d2$soc_c_sd)==TRUE]<-d2$soc_c_mean[is.na(d2$soc_c_sd)==TRUE]*1.25*CV_soc_c_bar
d2 <- as.data.table(d2)

setnames(d2,gsub('\\/','_',gsub(' |\\(|\\)','',colnames(d2))))
setnames(d2,tolower(colnames(d2)))

d2[is.na(n_dose), n_dose := median(d2$n_dose,na.rm=TRUE)]

cols_to_fill <- c("mat", "map", "ph", "soc", "tn", "bd", "clay")

for (col in cols_to_fill) {
  d2[is.na(get(col)), (col) := median(d2[[col]], na.rm = TRUE)]
}

# calculate effect size
es21 <- escalc(measure = "ROM", data = d2, 
               m1i = soc_t_mean, sd1i = soc_t_sd, n1i = repetition,
               m2i = soc_c_mean, sd2i = soc_c_sd, n2i = repetition )
d02 <- as.data.table(es21)

d02.treat <- data.table(treatment =  c('ALL',unique(d02$management)))

d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='RES',desc := 'Residue retention']
d02.treat[treatment=='ROT',desc := 'Crop rotation']
d02.treat[treatment=='RT',desc := 'Reduced tillage']
d02.treat[treatment=='NT',desc := 'No tillage']
d02.treat[treatment=='CC',desc := 'Crop cover']
d02.treat[treatment=='RI',desc := 'Row Intercropping']

out2 = out3 = list()

for(i in d02.treat$treatment){
  
  if(i=='ALL'){
    
    r_soc <- rma.mv(yi,vi, data=d02,random= list(~ 1|studyid), method="REML",sparse = TRUE)
    
  } else {
    
    r_soc <- rma.mv(yi,vi, data=d02[management==i,],random= list(~ 1|studyid), method="REML",sparse = TRUE)
    
  }
  
  out2[[i]] <- data.table(mean = as.numeric((exp(r_soc$b)-1)*100),
                          se = as.numeric((exp(r_soc$se)-1)*100), 
                          pval = round(as.numeric(r_soc$pval),4),
                          label =  paste0(d02.treat[treatment==i,desc],' (n=',r_soc$k,')')
  )
}

out2 <- rbindlist(out2)

d02[,mat_scaled := scale(mat)]
d02[,map_scaled := scale(map)]
d02[,clay_scaled := scale(clay)]
d02[,ph_scaled := scale(ph)]
d02[,soc_scaled := scale(soc)]
d02[,n_dose_scaled := scale(n_dose)]

d02[,res_t := fifelse(management=='RES','yes','no')]
d02[,cc_t := fifelse(management=='CC','yes','no')]
d02[,rot_t := fifelse(management=='ROT','yes','no')]
d02[,ri_t := fifelse(management=='RI','yes','no')]
d02[,nt_t := fifelse(management=='NT','yes','no')] 
d02[,rt_t := fifelse(management=='RT','yes','no')] 

var.site <- c('mat_scaled','map_scaled','clay_scaled','soc_scaled','ph_scaled')
var.crop <- c('crop_type','n_dose_scaled')
var.trea <- c( 'res_t', 'cc_t','rot_t','nt_t','rt_t', 'ri_t') 

var.sel <- c(var.trea,var.crop,var.site)
r_soc_0 <- rma.mv(yi,vi, data = d02,random= list(~ 1|studyid), method="REML",sparse = TRUE)

out1.est = out1.sum = list()

for(i in var.sel){
  
  vartype = is.character(d02[,get(i)])
  
  if(vartype == TRUE){
    
    r_soc_1 <- rma.mv(yi,vi, 
                      mods = ~factor(varsel) -1, 
                      data = d02[,.(yi,vi,studyid,varsel = get(i))],
                      random = list(~ 1|studyid), method="REML",sparse = TRUE)
    
  } else {
    
    r_soc_1 <- rma.mv(yi,vi, 
                      mods = ~varsel, 
                      data = d02[,.(yi,vi,studyid,varsel = get(i))],
                      random = list(~ 1|studyid), method="REML",sparse = TRUE)
  }
  
  out1.est[[i]] <- data.table(var = i,
                              varname = gsub('factor\\(varsel\\)','',rownames(r_soc_1$b)),
                              mean = round(as.numeric(r_soc_1$b),3),
                              se = round(as.numeric(r_soc_1$se),3),
                              ci.lb = round(as.numeric(r_soc_1$ci.lb),3),
                              ci.ub = round(as.numeric(r_soc_1$ci.ub),3),
                              pval = round(as.numeric(r_soc_1$pval),3))
  
  out1.sum[[i]] <- data.table(var = i,
                              AIC = r_soc_1$fit.stats[4,2],
                              ll = r_soc_1$fit.stats[1,2],
                              ll_impr = round(100 * (1-r_soc_1$fit.stats[1,2]/r_soc_0$fit.stats[1,2]),2),
                              r2_impr = round(100*max(0,(sum(r_soc_0$sigma2)-sum(r_soc_1$sigma2))/sum(r_soc_0$sigma2)),2),
                              pval = round(anova(r_soc_1,r_soc_0)$pval,3)
  )
}

out1.sum <- rbindlist(out1.sum)
out1.est <- rbindlist(out1.est)
print(out1.sum)
print(out1.est)

fwrite(out1.est, ".../meta_regression_estimates.csv")
fwrite(out1.sum, ".../meta_regression_summary.csv")


# Meta-regression for main factors with interactions

estats <- function(model_new,model_base){
  out <- data.table(AIC = model_new$fit.stats[4,2],
                    ll = model_new$fit.stats[1,2],
                    ll_impr = round(100 * (1-model_new$fit.stats[1,2]/model_base$fit.stats[1,2]),2),
                    r2_impr = round(100*max(0,(sum(model_base$sigma2)-sum(model_new$sigma2))/sum(model_base$sigma2)),2),
                    pval = round(anova(r_soc_1,r_soc_0)$pval,3))
  return(out)
}

r_soc_0 <- rma.mv(yi,vi, data = d02,random= list(~ 1|studyid), method="REML",sparse = TRUE)


r_soc_final <- rma.mv(yi,vi,
                      mods = ~res_t + cc_t + rot_t + nt_t + rt_t + ri_t +
                        n_dose_scaled + crop_type + clay_scaled + soc_scaled + ph_scaled + mat_scaled + map_scaled +
                        nt_t:n_dose_scaled + rt_t:n_dose_scaled + cc_t:clay_scaled + res_t:n_dose_scaled + cc_t:crop_type- 1,
                      data = d02,
                      random = list(~ 1|studyid), method="REML",sparse = TRUE)

out = estats(model_new = r_soc_final,model_base = r_soc_0)
print(paste0('model improved the log likelyhood with ',round(out$ll_impr,1),'%'))
summary(r_soc_final)

k <- r_soc_final$k
wi <- 1/r_soc_final$vi
vt <- (k-1) / (sum(wi) - sum(wi^2)/sum(wi))
PR2 <- r_soc_0$sigma2 / (sum(r_soc_final$sigma2) + vt)

summary_output <- summary(r_soc_final)

beta_table <- data.frame(
  Estimate = summary_output$beta[,1],
  SE = summary_output$se,
  Zval = summary_output$zval,
  Pval = summary_output$pval,
  CI.lb = summary_output$ci.lb,
  CI.ub = summary_output$ci.ub
)

beta_table$Variable <- rownames(summary_output$beta)

beta_table <- beta_table[, c("Variable", "Estimate", "SE", "Zval", "Pval", "CI.lb", "CI.ub")]

extra_stats <- data.frame(
  Variable = c("QE", "df", "pval.QE", "I2"),
  Estimate = c(summary_output$QE, summary_output$df.QE, summary_output$QEp, summary_output$I2),
  SE = NA, Zval = NA, Pval = NA, CI.lb = NA, CI.ub = NA
)

export_table <- rbind(beta_table, extra_stats)

write.csv(export_table, ".../r_soc_try_summary_full.csv", row.names = FALSE)

