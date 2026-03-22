require(sf);require(terra);require(data.table);require(metafor)
library(sf);library(terra);library(data.table);library(metafor)
rm(list=ls())

# load all current practices and site properties
r.soil <- terra::rast('.../data_for_upscaling/soil.tif')
r.clim <- terra::rast('.../data_for_upscaling/climate.tif')
r.agtech <- terra::rast('.../data_for_upscaling/r.agtech.tif')
r.nman <- terra::rast('.../data_for_upscaling/nofert.tif')
r.nfert <- terra::rast('.../data_for_upscaling/nifert.tif')
r.cwheat <- terra::rast('.../data_for_upscaling/r.cwheat.tif')
r.cmaize <- terra::rast('.../data_for_upscaling/r.cmaize.tif')
r.crice <- terra::rast('.../data_for_upscaling/r.crice.tif')
r.notill <- terra::rast('.../data_for_upscaling/r.notill.tif')
r.cropint <- terra::rast('.../data_for_upscaling/r.cropint.tif')
r.ccrop <- terra::rast('.../data_for_upscaling/r.ccrop.tif')
r.residue <- terra::rast('.../data_for_upscaling/r.residue.tif')
r.all <- c(r.soil,r.clim,r.agtech, r.nman, r.nfert,r.cwheat,r.cmaize,r.crice,r.notill,r.cropint,r.ccrop,r.residue)

# convert to data.table
r.dt <- as.data.table(as.data.frame(r.all,xy=TRUE, na.rm = FALSE))

# Here I've added mat,pre,nh4,no3,nam, similar to the previous version.
# setnames
setnames(r.dt,
         old = c('climate_mat', 'climate_pre','isric_phw_mean_0_5','isric_clay_mean_0_5','isric_soc_mean_0_5',
                 'nfert_nh4','nfert_no3','nofert'),
         new = c('mat','pre','phw','clay','soc','nh4','no3','nam'),skip_absent = T)

# select only land area
r.dt <- r.dt[!(is.na(mat)|is.na(pre))]
r.dt <- r.dt[!(is.na(cwheat) & is.na(cmaize) & is.na(crice))]

# replace missing values (adapt values due to (assume that measure can not be applied)
r.dt[is.na(NOTILL), NOTILL := 0]
r.dt[is.na(cropintensity), cropintensity := 1]
r.dt[is.na(CCROP), CCROP := 0]
r.dt[is.na(RES), RES := 0]
r.dt[is.na(nam), nam := 0]
r.dt[is.na(nh4), nh4 := 0]
r.dt[is.na(no3), no3 := 0]

# remove columns not needed
r.dt[,c('CROPINT','TECH_LOW') := NULL]

# derive the meta-analytical model
# read data  
d1 <- readxl::read_xlsx('.../soc.xlsx',sheet = 1)
d1 <- as.data.table(d1)


# add CV for SOC treatment and estimate the SD for missing ones 
d2<-d1
CV_yield_t_bar<-mean(d2$yield_t_sd[is.na(d2$yield_t_sd)==FALSE]/d2$yield_t_mean[is.na(d2$yield_t_sd)==FALSE])
d2$yield_t_sd[is.na(d2$yield_t_sd)==TRUE]<-d2$yield_t_mean[is.na(d2$yield_t_sd)==TRUE]*1.25*CV_yield_t_bar
CV_yield_c_bar<-mean(d2$yield_c_sd[is.na(d2$yield_c_sd)==FALSE]/d2$yield_c_mean[is.na(d2$yield_c_sd)==FALSE])
d2$yield_c_sd[is.na(d2$yield_c_sd)==TRUE]<-d2$yield_c_mean[is.na(d2$yield_c_sd)==TRUE]*1.25*CV_yield_c_bar


# calculate effect size
es21 <- escalc(measure = "ROM", data = d2,
               m1i = yield_t_mean, sd1i = yield_t_sd, n1i = repetition,
               m2i = yield_c_mean, sd2i = yield_c_sd, n2i = repetition )

# convert to data.tables
d02 <- as.data.table(es21)

# what are the treatments to be assessed
d02.treat <- data.table(treatment =  c('ALL',unique(d02$management)))

# what are labels
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='RES',desc := 'Residue retention']
d02.treat[treatment=='ROT',desc := 'Crop rotation']
d02.treat[treatment=='RT',desc := 'Reduced tillage']
d02.treat[treatment=='NT',desc := 'No tillage']
d02.treat[treatment=='CC',desc := 'Crop cover']
d02.treat[treatment=='RI',desc := 'Row Intercropping']

# update the missing values for n_dose
d02[is.na(n_dose), n_dose := median(d02$n_dose,na.rm=TRUE)]
d02[is.na(mat), mat := median(d02$mat,na.rm=TRUE)]
d02[is.na(map), map := median(d02$map,na.rm=TRUE)]
d02[is.na(ph), ph := median(d02$ph,na.rm=TRUE)]
d02[is.na(soc), soc := median(d02$soc,na.rm=TRUE)]
d02[is.na(clay), clay := median(d02$clay,na.rm=TRUE)]

# scale the variables to unit variance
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

# make metafor model
m1 <- rma.mv(yi,vi,
             mods = ~res_t + rot_t + cc_t  + ri_t + rt_t + nt_t +
               n_dose_scaled + crop_type + clay_scaled + soc_scaled + ph_scaled + mat_scaled + map_scaled + 
               rt_t:n_dose_scaled +  cc_t:clay_scaled  + cc_t:soc_scaled + ri_t:soc_scaled + cc_t:map_scaled + rot_t:crop_type + 
               cc_t:n_dose_scaled  +  cc_t:mat_scaled - 1,
             data = d02,
             random = list(~ 1|studyid), method="REML",sparse = TRUE)

# see model structure that need to be filled in to predict SOC as function of the system properties 
p1 <- predict(m1,addx=T)

# this is the order of input variables needed for model predictions (=newmods in predict function) 
m1.cols <- colnames(p1$X)

# make prediction dataset for situation that soil is managed with or without conservation tillage, conventional tillage strategy
dt.new <- copy(r.dt)

# add the columns required for the ma model, baseline scenario 
dt.new[, res_tno := fifelse(RES == 1,1,0)]
dt.new[, res_tyes := fifelse(RES == 1,0,1)]
dt.new[, cc_tyes := fifelse(CCROP == 1,0,1)]
dt.new[, rot_tyes := fifelse(cropintensity == 1,0,1)]
dt.new[, ri_tyes := fifelse(cropintensity == 1,0,1)]
dt.new[, rt_tyes := fifelse(NOTILL == 1,0,1)]

dt.new[, crop_typerice := crice]
dt.new[, crop_typewheat := cwheat]
dt.new[, crop_typemaize := cmaize]

dt.new[, ph_scaled := (phw * 0.1 - mean(d02$ph)) / sd(d02$ph)]
dt.new[, clay_scaled := (clay * 0.1 - mean(d02$clay)) / sd(d02$clay)]
dt.new[, soc_scaled := (soc * 0.1 - mean(d02$soc)) / sd(d02$soc)]
dt.new[, n_dose_scaled := scale(nh4+no3+nam)]
dt.new[, map_scaled := (pre - mean(d02$map)) / sd(d02$map)]
dt.new[, mat_scaled := (mat  - mean(d02$mat)) / sd(d02$mat)]

dt.new[, `rt_tyes:n_dose_scaled` := rt_tyes * n_dose_scaled]
dt.new[, `rot_tyes:crop_typewheat` := rot_tyes * crop_typewheat] 
dt.new[, `rot_tyes:crop_typerice` := rot_tyes * crop_typerice] 
dt.new[, `cc_tyes:clay_scaled` := cc_tyes * clay_scaled]
dt.new[, `cc_tyes:soc_scaled` := cc_tyes * soc_scaled]
dt.new[, `ri_tyes:soc_scaled` := ri_tyes * soc_scaled]
dt.new[, `rt_tyes:soc_scaled` := rt_tyes * soc_scaled]
dt.new[, `cc_tyes:map_scaled` := cc_tyes * map_scaled]
dt.new[, `cc_tyes:n_dose_scaled` := cc_tyes * n_dose_scaled]
dt.new[, `cc_tyes:mat_scaled` := cc_tyes * mat_scaled]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.new[,mget(c(m1.cols))])

# predict the SOC via ROM model
dt.pred <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))

# add predictions to the data.table
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.new[,c(cols) := dt.pred]

dt.new[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]
dt.new[,pROMseAbs := (exp(pROMse) - 1) * 100]

# scenario SI0 (RI)
# make local copy 
dt.s10 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 1 
dt.s10[, ri_tyes := fifelse(cropintensity ==1,1,0)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s10[,mget(c(m1.cols))])

# predict the SOC via ROM model 
dt.pred.s10 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s10[,c(cols) := dt.pred.s10]
dt.s10[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge 
dt.fin <- merge(dt.fin,dt.s10[,.(x,y,s10 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := (s10 - base)]

# make spatial raster of the estimated improvement 

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_SI0.tif', overwrite = TRUE)

# scenario SI1 (RT)
# make local copy 
dt.s11 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario SI1 
dt.s11[, rt_tyes := fifelse(NOTILL == 1,1,0)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s11[,mget(c(m1.cols))])

# predict the SOC via ROM model 
dt.pred.s11 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s11[,c(cols) := dt.pred.s11]
dt.s11[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge 
dt.fin <- merge(dt.fin,dt.s11[,.(x,y,s11 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
#dt.fin[, improvement := s11 - base]
dt.fin[, improvement := (s11 - base)]

# make spatial raster of the estimated improvement

# convert to spatial raster
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_SI1.tif', overwrite = TRUE)

# scenario SI2 (RES) 
# make local copy
dt.s12 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario SI2  
dt.s12[, res_tyes := fifelse(RES == 1,1,0)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s12[,mget(c(m1.cols))])

# predict the SOC via ROM model
dt.pred.s12 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s12[,c(cols) := dt.pred.s12]
dt.s12[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s12[,.(x,y,s12 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := (s12 - base)]

# make spatial raster of the estimated improvement 

# convert to spatial raster
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_SI2.tif', overwrite = TRUE)

# scenario SI3 (CC)
# make local copy 
dt.s13 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario SI3 
dt.s13[, cc_tyes := fifelse(CCROP == 1,1,0)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s13[,mget(c(m1.cols))])

# predict the SOC via ROM model
dt.pred.s13 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s13[,c(cols) := dt.pred.s13]
dt.s13[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge 
dt.fin <- merge(dt.fin,dt.s13[,.(x,y,s13 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := (s13 - base)]

# make spatial raster of the estimated improvement 

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_SI3.tif', overwrite = TRUE)

# scenario SI4 (ROT)
# make local copy 
dt.s14 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario SI4 
dt.s14[, rot_tyes := fifelse(cropintensity == 1,1,0)]


# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s14[,mget(c(m1.cols))])

# predict the SOC via ROM model 
dt.pred.s14 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s14[,c(cols) := dt.pred.s14]
dt.s14[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge 
dt.fin <- merge(dt.fin,dt.s14[,.(x,y,s14 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := (s14 - base)]

# make spatial raster of the estimated improvement 

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_SI4.tif', overwrite = TRUE)

# scenario 4 (combination)
# make local copy 
dt.s4 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 4 
dt.s4[, res_tyes := fifelse(RES == 1,1,0)]
dt.s4[, cc_tyes := fifelse(CCROP == 1,1,0)]
dt.s4[, rot_tyes := fifelse(cropintensity == 1,1,0)]
dt.s4[, rt_tyes := fifelse(NOTILL == 1,1,0)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s4[,mget(c(m1.cols))])

# predict the SOC via ROM model
dt.pred.s4 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s4[,c(cols) := dt.pred.s4]
dt.s4[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 

# select relevant columns of the baseline 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]

# select relevant columns of scenario 1 and merge 
dt.fin <- merge(dt.fin,dt.s4[,.(x,y,s4 = pROMmeanAbs)],by=c('x','y'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := (s4 - base)]

# make spatial raster of the estimated improvement 

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_4.tif', overwrite = TRUE)  
