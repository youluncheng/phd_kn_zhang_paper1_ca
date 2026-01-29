library(sf);library(terra);library(data.table);library(metafor)
rm(list=ls())
# load all current practices and site properties
r.soil <- terra::rast('.../soil.tif')
r.clim <- terra::rast('.../climate.tif')
r.agtech <- terra::rast('.../r.agtech.tif')
r.nman <- terra::rast('.../nofert.tif')
r.nfert <- terra::rast('.../nifert.tif')
r.cwheat <- terra::rast('.../r.cwheat.tif')
r.cmaize <- terra::rast('.../r.cmaize.tif')
r.crice <- terra::rast('.../r.crice.tif')
r.notill <- terra::rast('.../r.notill.tif')
r.cropint <- terra::rast('.../r.cropint.tif')
r.ccrop <- terra::rast('.../r.ccrop.tif')
r.residue <- terra::rast('.../r.residue.tif')
r.all <- c(r.soil,r.clim,r.agtech, r.nman, r.nfert,r.cwheat,r.cmaize,r.crice,r.notill,r.cropint,r.ccrop,r.residue)

# convert to data.table
r.dt <- as.data.table(as.data.frame(r.all,xy=TRUE, na.rm = FALSE))

setnames(r.dt,
         old = c('climate_mat', 'climate_pre','isric_phw_mean_0_5','isric_clay_mean_0_5','isric_soc_mean_0_5',
                 'nfert_nh4','nfert_no3','nofert'),
         new = c('mat','pre','phw','clay','soc','nh4','no3','nam'),skip_absent = T)

# select only land area
r.dt <- r.dt[!(is.na(mat)|is.na(pre))]
r.dt <- r.dt[!(is.na(cwheat) & is.na(cmaize) & is.na(crice))]

r.dt[is.na(NOTILL), NOTILL := 0]
r.dt[is.na(cropintensity), cropintensity := 1]
r.dt[is.na(CCROP), CCROP := 0]
r.dt[is.na(RES), RES := 0]
r.dt[is.na(nam), nam := 0]
r.dt[is.na(nh4), nh4 := 0]
r.dt[is.na(no3), no3 := 0]

r.dt[,c('CROPINT','TECH_LOW') := NULL]


# derive the meta-analytical model
d1 <- readxl::read_xlsx('.../soc.xlsx',sheet = 1)
d1 <- as.data.table(d1)

d2<-d1
CV_soc_t_bar<-mean(d2$soc_t_sd[is.na(d2$soc_t_sd)==FALSE]/d2$soc_t_mean[is.na(d2$soc_t_sd)==FALSE])
d2$soc_t_sd[is.na(d2$soc_t_sd)==TRUE]<-d2$soc_t_mean[is.na(d2$soc_t_sd)==TRUE]*1.25*CV_soc_t_bar

CV_soc_c_bar<-mean(d2$soc_c_sd[is.na(d2$soc_c_sd)==FALSE]/d2$soc_c_mean[is.na(d2$soc_c_sd)==FALSE])
d2$soc_c_sd[is.na(d2$soc_c_sd)==TRUE]<-d2$soc_c_mean[is.na(d2$soc_c_sd)==TRUE]*1.25*CV_soc_c_bar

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

d02[is.na(n_dose), n_dose := median(d02$n_dose,na.rm=TRUE)]
d02[is.na(mat), mat := median(d02$mat,na.rm=TRUE)]
d02[is.na(map), map := median(d02$map,na.rm=TRUE)]
d02[is.na(ph), ph := median(d02$ph,na.rm=TRUE)]
d02[is.na(soc), soc := median(d02$soc,na.rm=TRUE)]
d02[is.na(clay), clay := median(d02$clay,na.rm=TRUE)]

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
             mods = ~res_t + cc_t + rot_t + nt_t + rt_t + ri_t +
               n_dose_scaled + crop_type + clay_scaled + soc_scaled + ph_scaled + mat_scaled + map_scaled +
               nt_t:n_dose_scaled + rt_t:n_dose_scaled + cc_t:clay_scaled + res_t:n_dose_scaled + cc_t:crop_type- 1,
             data = d02,
             random = list(~ 1|studyid), method="REML",sparse = TRUE)

p1 <- predict(m1,addx=T)
m1.cols <- colnames(p1$X)
dt.new <- copy(r.dt)

# add the columns required for the ma model, baseline scenario 
dt.new[, res_tno := fifelse(RES == 1,1,0)]
dt.new[, res_tyes := fifelse(RES == 1,0,1)]
dt.new[, cc_tyes := fifelse(CCROP == 1,0,1)]
dt.new[, rot_tyes := fifelse(cropintensity == 1,0,1)]
dt.new[, nt_tyes := fifelse(NOTILL == 1,0,1)]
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

dt.new[, `nt_tyes:n_dose_scaled` := nt_tyes * n_dose_scaled]
dt.new[, `rt_tyes:n_dose_scaled` := rt_tyes * n_dose_scaled]
dt.new[, `cc_tyes:clay_scaled` := cc_tyes * clay_scaled]
dt.new[, `res_tyes:n_dose_scaled` := res_tyes * n_dose_scaled]
dt.new[, `cc_tyes:crop_typerice` := cc_tyes * crop_typerice] 
dt.new[, `cc_tyes:crop_typewheat` := cc_tyes * crop_typewheat] 

dt.newmod <- as.matrix(dt.new[,mget(c(m1.cols))])

dt.pred <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))

cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.new[,c(cols) := dt.pred]

dt.new[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]
dt.new[,pROMseAbs := (exp(pROMse) - 1) * 100]

#scenario SI0 (NT)
# scenario SI0. the  combination of measures with change in Combined fertilizer (NT vs. CT)

dt.s10 <- copy(dt.new)

dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s10[, nt_tyes := fifelse(NOTILL ==1,1,0)]
dt.newmod <- as.matrix(dt.s10[,mget(c(m1.cols))])

dt.pred.s10 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s10[,c(cols) := dt.pred.s10]
dt.s10[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s10[,.(x,y,s10 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s10 - base)]

# make spatial raster of the estimated improvement 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'
terra::writeRaster(r.fin,'.../scenario_SI0.tif', overwrite = TRUE)

# scenario SI1 (RT) 
# scenario SI1. the  combination of measures with change in Combined fertilizer (RT vs. CT)
dt.s11 <- copy(dt.new)
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s11[, rt_tyes := fifelse(NOTILL == 1,1,0)]


dt.newmod <- as.matrix(dt.s11[,mget(c(m1.cols))])
dt.pred.s11 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s11[,c(cols) := dt.pred.s11]
dt.s11[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s11[,.(x,y,s11 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s11 - base)]

# make spatial raster of the estimated improvement
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'
terra::writeRaster(r.fin,'.../scenario_SI1.tif', overwrite = TRUE)

# scenario SI2 (RES)
# scenario SI2. the combination of measures with change in RES. 
dt.s12 <- copy(dt.new)
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s12[, res_tyes := fifelse(RES == 1,1,0)]
dt.newmod <- as.matrix(dt.s12[,mget(c(m1.cols))])

dt.pred.s12 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s12[,c(cols) := dt.pred.s12]
dt.s12[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s12[,.(x,y,s12 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s12 - base)]

# make spatial raster of the estimated improvement 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'
terra::writeRaster(r.fin,'.../scenario_SI2.tif', overwrite = TRUE)

#scenario SI3 (CC)
# scenario SI3. the combination of measures with change in CC.
dt.s13 <- copy(dt.new)
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s13[, cc_tyes := fifelse(CCROP == 1,1,0)]

dt.newmod <- as.matrix(dt.s13[,mget(c(m1.cols))])
dt.pred.s13 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s13[,c(cols) := dt.pred.s13]
dt.s13[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s13[,.(x,y,s13 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s13 - base)]

# make spatial raster of the estimated improvement 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'
terra::writeRaster(r.fin,'.../scenario_SI3.tif', overwrite = TRUE)

#scenario SI4 (ROT)
# scenario SI4. the combination of measures with change in ROT.
dt.s14 <- copy(dt.new)
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s14[, rot_tyes := fifelse(cropintensity == 1,1,0)]

dt.newmod <- as.matrix(dt.s14[,mget(c(m1.cols))])
dt.pred.s14 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s14[,c(cols) := dt.pred.s14]
dt.s14[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s14[,.(x,y,s14 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s14 - base)]

# make spatial raster of the estimated improvement 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'
terra::writeRaster(r.fin,'.../scenario_SI4.tif', overwrite = TRUE)

#scenario 4 (combination)
# scenario 4. the combination of measures with change in NT, RT, RES, CC, ROT
dt.s4 <- copy(dt.new)
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]
dt.s4[, res_tyes := fifelse(RES == 1,1,0)]
dt.s4[, cc_tyes := fifelse(CCROP == 1,1,0)]
dt.s4[, rot_tyes := fifelse(cropintensity == 1,1,0)]
dt.s4[, rt_tyes := fifelse(NOTILL == 1,1,0)]

dt.newmod <- as.matrix(dt.s4[,mget(c(m1.cols))])
dt.pred.s4 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
dt.s4[,c(cols) := dt.pred.s4]
dt.s4[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# compare baseline with scenario 
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs)]
dt.fin <- merge(dt.fin,dt.s4[,.(x,y,s4 = pROMmeanAbs)],by=c('x','y'))
dt.fin[, improvement := (s4 - base)]

# make spatial raster of the estimated improvement 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'.../scenario_4.tif', overwrite = TRUE)   




