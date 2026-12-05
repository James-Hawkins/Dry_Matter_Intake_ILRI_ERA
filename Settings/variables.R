
# source( str_c(settings.dir,'variables.R'))


# File paths
# Main folders
parent.dir <<- '../' 
helpers.dir <<- 'Helpers/'
results.dir <<- 'Results/'
data.dir <<- 'Data.prep/'
modules.dir <<- 'Modules/'
settings.dir <<- 'Settings/'
results.out.dir <<- 'Results/Results.out/'

results.out.dir.bv <<- 'Results/Results.out/Bovines/'
results.out.dir.sp <<- 'Results/Results.out/Sheep/'
results.out.dir.gt <<- 'Results/Results.out/Goats/'

results.out.dir.bv.data <<- 'Results/Results.out/Bovines/Data/'
results.out.dir.bv.figs <<- 'Results/Results.out/Bovines/Figures/'


# Coefficients and constants

base.nat.log.e <<- 2.71828
SE.scalar.90.pci <<- 1.65 ; SE.scalar.95.pci <<- 1.95 ; SE.scalar.99.pci <<- 2.65


separator <<- ' + '

# Global variable names
# Bovines


# Labels for sample sizes
lab.total.experiment.sample <<- 'k'
lab.total.treatment.sample <<- 'n'
lab.total.animal.sample <<- 'N'




# Sets
na.value <<- 'NA'


species.cattle <<- "Cattle"
species.goat <<-  "Goat" 
species.sheep <<- "Sheep"
species.srs <<- c( species.sheep ,   species.goat )




stage.growing.male <<- "growing.male"
stage.growing.female <<- "growing.female"
stage.growing.all <<-  "growing.all" 


stage.adult.male <<- "adult.male"
stage.adult.female <<- "adult.female"
stage.adult.all <<-  "adult.all"


stage.lactating <<- "lactating.adult.female"
stage.gestating <<- "gestating.adult.female"

unique.stages.cond <<- c( 'Growing' , 'Mature')


breed.types <<- c(1,2)
breed.type.labels.bv <<- c('Bos indicus' , 'Exotic')

# Production systems
prod.sys.sint <<- "s.int"
prod.sys.ext <<- "ext"


# Sex categories
sex.levels <<- c(1,2) # Male, female
sex.male <<- 1 ; sex.female <<- 2

sex.labels <<- c('Male', 'Female')


# Breed categories
breed.levels <<- c(1,2) # Indigenous, Exotic/cross
breed.indig <<- 1 ; breed.cbred <<- 2


breed.labels <<- c('Bos indicus', 'Exotic/cross')

# Model levels
model.class.GBR <<- 1 ; model.class.ME <<- 2
model.classes.labels <<- c('Gradient boosted' , 'Mixed effects')
model.classes.labels.abbv <<- c('GB' , 'ME')
phys.levs <<- c(1,2)


#if (merge.sexes) { sex.male <- c(sex.male , sex.female)}

stages.male <<- c(  "growing.male" ,  "adult.male"  , "growing.male.castrate" ,  "adult.male.castrate" )


mod.tier.1 <<- c(1:3)
mod.tier.2 <<- c(4:6)
mod.tier.3 <<- c(7:9)

tier.label.1 <<- 'Animal\n' ;   tier.label.2 <<- 'Animal & diet\ncomposition'  ;   tier.label.3 <<- 'Animal & diet\ncomp. transformations'

pred.var.EXOT <<-  'is.exotic' 
pred.var.GRAZ <<-  'is.extensive' 
pred.var.BW <<-   'bw_kg'
pred.var.MBW <<-   'Met_bw_kg'
pred.var.BW.fM <<-   'BW_frac_Mat'

pred.var.ADG <<-   'adg_kg_day'
pred.var.MY  <<-    'milk_prod_kg_d'
pred.var.GES <<-   'is_gestating'
pred.var.NDF <<-  'NDF_nutrition'
pred.var.ADF <<-   'ADF_nutrition'
pred.var.CP <<-   'CP_nutrition'
pred.var.Ash <<-   'Ash_nutrition'
pred.var.EE <<-   'EE_nutrition'
pred.var.NDF_Dig <<-  'NDF_digest'

pred.var.ADL <<-  'ADL_nutrition'
pred.var.OM_Dig <<-  'DM_digest'
pred.var.DM_Dig <<-  'OM_digest'
pred.var.DM <<-  'DM_nutrition'


pred.var.Offset <<-   'offset'
pred.var.Intercept <<-   '(Intercept)'

# Specify which Y variable to use
y.var <<- 0
y.var[1] <- 'feed_intake_g_d'
y.var[2] <- 'feed_intake_kg_d'
y.var[3] <- 'feeding.level.g.d.g.bw'
y.var[4] <- 'feeding.level.g.d.kg.bw'

y.var.reg <<- y.var[2]



v.list.DV <<- c( y.var.reg )
v.list.BW<<- c('bw_kg' )   
v.list.MBW<<- c( 'Met_bw_kg')   
v.list.BW.fM  <<- c( 'BW_frac_Mat')


v.list.ADG <<- c(pred.var.ADG) 
v.list.MY <<- c( pred.var.MY ) 
v.list.GES <<- c( pred.var.GES  ) 
v.list.CP <<- c( pred.var.CP ) 
v.list.NDF<<- c( pred.var.NDF  ) 
v.list.ADF<<- c( pred.var.ADF ) 
v.list.EE<<- c( pred.var.EE )  
v.list.Ash <<- c( pred.var.Ash )  
v.list.NDF.dig<<- c( pred.var.NDF_Dig ) 

v.list.ADL <<- c( pred.var.ADL ) 
v.list.OM.dig <<- c( pred.var.OM_Dig  ) 
v.list.DM.dig <<- c( pred.var.DM_Dig   ) 
v.list.DM <<- c( pred.var.DM  ) 



suffixes <<- c(
  
  '.e25'
  , '.sqt' 
  , '.e75'
  , '.sqd'
  , '.cbd' 
  , '.log'
  , '.recip'
  
 # , '.mean.s'
 # , '.min.max.s'
)



gg.freq.label.clr <<- "white"
gg.freq.label.sz  <<- 5.5
gg.freq.label.xc <<- 0.00725
gg.freq.label.yc <<- 0.975


color.grad.freq.hi <<- '#2F5F8A'
color.grad.freq.lo <<-  '#75A2BF'


gg.freq.group.fs.color <- gg.freq.label.clr

# Sample size equation to weight formulae


sample.weight.var <<- 'Sample.size'

sample.coef.weight <<- 0.75



suffx.mm.s <<- 'min.max.s'
suffx.mean.s <<- 'mean.s'




species.lc.plural.labs <- c('sheep' , 'goats')


# Outlier handling

ol.rm.gr.sheep.lo.ndf <<- FALSE
ol.rm.gr.sheep.hi.ndf <<- FALSE
ol.rm.gr.goat.lo.ndf <<- FALSE
ol.rm.gr.goat.hi.ndf <<- FALSE




rd.decs.R2 <<- 2
rd.decs.RMSE <<- 1
rd.decs.nRMSE <<- 1
rd.decs.CCC <<- 2
rd.decs.AIC <<- 0
rd.decs.VIF <<- 1

rd.decs.int <<- 2
rd.decs.offs <<- 2
rd.decs.coefs <<- 3
rd.decs.SEs <<- 3
rd.decs.corr <<- 2


# VARIABLE NAMES - for results data

vn.unique.exp.id <<- 'ue.id'

vn.all.treatment.IDs <<- 'all.treatment.IDs'
vn.all.experiment.IDs <<- 'all.experiment.IDs'


vn.total.animal.sample.size <<- 'Total.animal.sample'
vn.total.exp.sample.size <<- 'Total.exp.sample'
vn.total.trt.sample.size <<- 'Total.trt.sample'


vn.weight.list <<- "weight.list"

vn.loop.iter <<- "loop.iter"
vn.iter.is.NULL <<- "is.NULL"

vn.species <<- "species"
vn.sex <<- 'sex'
vn.breed <<- 'breed'
vn.ndf <<- "ndf" 
vn.phys.stat <<- "phys.stat"


vn.formula <<- "formula"
vn.tier <<- "tier"


vn.mod.vers <<- "mod.vers" 
vn.mod.class <<- "mod.class" 
vn.mod.form <<- "mod.form" 
vn.k <<- "fold" 

vn.nu <<- "nu"
vn.m.stop <<- "m.stop"

# Model objects
vn.mod.object <<- "mod.object" 
vn.mod.object.ws <<- "mod.object.ws" 



# Model rankings
vn.best.in.formula <<- 'is.best.model.in.formula'
vn.is.best.tier <<- 'is.best.model.in.tier'
vn.best.in.class <<-  'is.best.model.in.class'
vn.best.global <<-  'is.best.global.model'



# TEST dataset 
vn.test.r2 <<- "R2" 
vn.test.nrmse <<- "nRMSE" 
vn.test.rmse <<- "RMSE" 
vn.test.aic <<- "AIC" 
vn.test.ccc <<- "CCC" 

vn.test.w.r2 <<- "R2.weighted" 
vn.test.w.nrmse <<- "nRMSE.weighted" 
vn.test.w.rmse <<- "RMSE.weighted" 
vn.test.w.aic <<- "AIC.weighted" 
vn.test.w.ccc <<- "CCC.weighted" 

vn.coef.int <<- "coef.int" 
vn.coef.offset.plus.intercept <<- "test.coef.offset.plus.intercept" 

vn.coef.EXOT <- 'coef.EXOT'
vn.coef.GRAZ <- 'coef.GRAZ'

vn.coef.BW <<- "coef.BW" 
vn.coef.MBW <<- "coef.MBW" 
vn.coef.BW_fM <<- "coef.BW.fM" 

vn.coef.ADG <<- "coef.ADG" 
vn.coef.MY <<- "coef.MY" 
vn.coef.NDF <<- "coef.NDF" 
vn.coef.ADF <<- "coef.ADF" 
vn.coef.CP <<- "coef.CP" 

vn.coef.EE <<- "coef.EE" 
vn.coef.Ash <<- "coef.Ash" 

vn.coef.NDF_digest <<- "coef.NDF_digest" 

vn.coef.ADL <<- "coef.ADL"
vn.coef.OM_digest <<- "coef.OM_Digest"
vn.coef.DM_digest <<- "coef.DM_Digest"
vn.coef.DM <<- "coef.DM"


vn.best.hypar.w.R2 <<-'best.hypar.w.R2'
vn.best.hypar.w.nRMSE <<-'best.hypar.w.nRMSE'
vn.best.hypar.w.RMSE <<-'best.hypar.w.RMSE'
vn.best.hypar.w.CCC <<-'best.hypar.w.CCC'
vn.best.hypar.w.AIC <<-'best.hypar.w.AIC'


vn.best.hypar.ucb.w.R2 <<-'best.hypar.ucb.w.R2'
vn.best.hypar.ucb.w.nRMSE <<-'best.hypar.ucb.w.nRMSE'
vn.best.hypar.ucb.w.RMSE <<-'best.hypar.ucb.w.RMSE'
vn.best.hypar.ucb.w.CCC <<-'best.hypar.ucb.w.CCC'
vn.best.hypar.ucb.w.AIC <<-'best.hypar.ucb.w.AIC'


# Best in tier (all formulae in current tier (and class))
vn.tier.rank <<- 'rank.among.tier'


vn.best.tier.w.R2 <<-'best.tier.w.R2'
vn.best.tier.w.nRMSE <<-'best.tier.w.nRMSE'
vn.best.tier.w.RMSE <<-'best.tier.w.RMSE'
vn.best.tier.w.CCC <<-'best.tier.w.CCC'
vn.best.tier.w.AIC <<-'best.tier.w.AIC'


vn.best.tier.w.R2.ucb <<-'best.tier.w.R2.ucb'
vn.best.tier.w.nRMSE.ucb <<-'best.tier.w.nRMSE.ucb'
vn.best.tier.w.RMSE.ucb <<-'best.tier.w.RMSE.ucb'
vn.best.tier.w.CCC.ucb <<-'best.tier.w.CCC.ucb'
vn.best.tier.w.AIC.ucb <<-'best.tier.w.AIC.ucb'


# Global best - best among all hyperparameters, formulae, and classes
vn.best.global.w.R2 <<- 'best.global.w.R2'
vn.best.global.w.nRMSE <<- 'best.global.w.nRMSE'
vn.best.global.w.RMSE <<- 'best.global.w.RMSE'
vn.best.global.w.CCC <<- 'best.global.w.CCC'
vn.best.global.w.AIC <<- 'best.global.w.AIC'

vn.best.global.w.R2.ucb <<- 'best.global.w.R2.ucb'
vn.best.global.w.nRMSE.ucb <<-'best.global.w.nRMSE.ucb'
vn.best.global.w.RMSE.ucb <<-'best.global.w.RMSE.ucb'
vn.best.global.w.CCC.ucb <<-'best.global.w.CCC.ucb'
vn.best.global.w.AIC.ucb <<- 'best.global.w.AIC.ucb'

vn.R2.mean <<-'R2.mean'
vn.RMSE.mean <<-'RMSE.mean'
vn.nRMSE.mean <<-'nRMSE.mean'
vn.CCC.mean <<-'CCC.mean'
vn.AIC.mean <<-'AIC.mean'

vn.R2.sd <<-'R2.sd'
vn.RMSE.sd <<-'RMSE.sd'
vn.nRMSE.sd <<-'nRMSE.sd'
vn.CCC.sd <<-'CCC.sd'
vn.AIC.sd <<- 'AIC.sd'

vn.R2.ucb <<-'R2.ucb'
vn.RMSE.ucb <<-'RMSE.ucb'
vn.nRMSE.ucb <<-'nRMSE.ucb'
vn.CCC.ucb <<-'CCC.ucb'
vn.AIC.ucb <<-'AIC.ucb'

vn.w.R2.mean <<-'w.R2.mean'
vn.w.RMSE.mean <<-'w.RMSE.mean'
vn.w.nRMSE.mean <<-'w.nRMSE.mean'
vn.w.CCC.mean <<-'w.CCC.mean'
vn.w.AIC.mean <<-'w.AIC.mean'

vn.w.R2.sd <<-'w.R2.sd'
vn.w.RMSE.sd <<-'w.RMSE.sd'
vn.w.nRMSE.sd <<-'w.nRMSE.sd'
vn.w.CCC.sd <<-'w.CCC.sd'
vn.w.AIC.sd <<- 'w.AIC.sd'

vn.w.R2.ucb.ur <<-'w.R2.ucb.ur'
vn.w.R2.ucb <<-'w.R2.ucb'
vn.w.RMSE.ucb <<-'w.RMSE.ucb'
vn.w.nRMSE.ucb <<-'w.nRMSE.ucb'
vn.w.CCC.ucb <<-'w.CCC.ucb'
vn.w.AIC.ucb <<-'w.AIC.ucb'

# Fold averaged metrics
vn.mn.coef.int <<- 'mean.coef.int'
vn.mn.coef.BW <<- 'mean.coef.BW'
vn.mn.coef.MBW <<- 'mean.coef.MBW'
vn.mn.coef.BW.fM <<- 'mean.coef.BW.fM'

vn.mn.coef.ADG <<- 'mean.coef.ADG'
vn.mn.coef.NDF <<- 'mean.coef.NDF'
vn.mn.coef.CP <<- 'mean.coef.CP'
vn.mn.coef.NDF_digest <<- 'mean.coef.NDF_digest'


vn.mn.coef.ADL <<- 'mean.coef.ADL'
vn.mn.coef.DM_digest <<- 'mean.coef.DM_digest'
vn.mn.coef.OM_digest <<- 'mean.coef.OM_digest'
vn.mn.coef.DM <<- 'mean.coef.DM'


vn.sd.coef.int <<- 'sd.coef.int'
vn.sd.coef.BW <<- 'sd.coef.BW'
vn.sd.coef.ADG <<- 'sd.coef.ADG'
vn.sd.coef.NDF <<- 'sd.coef.NDF'
vn.sd.coef.CP <<- 'sd.coef.CP'
vn.sd.coef.NDF_digest <<- 'sd.coef.NDF_digest'

vn.sd.coef.ADL <<- 'sd.coef.ADL'
vn.sd.coef.DM_digest <<- 'sd.coef.DM_digest'
vn.sd.coef.OM_digest <<- 'sd.coef.OM_digest'
vn.sd.coef.DM <<- 'sd.coef.DM'



# Whole sample performance metrics
vn.ws.R2 <<-'ws.R2'
vn.ws.RMSE <<-'ws.RMSE'
vn.ws.nRMSE <<-'ws.nRMSE'
vn.ws.CCC <<-'ws.CCC'
vn.ws.AIC <<-'ws.AIC'

vn.ws.w.R2 <<-'ws.w.R2'
vn.ws.w.RMSE<<-'ws.w.RMSE'
vn.ws.w.nRMSE<<-'ws.w.nRMSE'
vn.ws.w.CCC <<-'ws.w.CCC'
vn.ws.w.AIC <<-'ws.w.AIC'

# Variable importance (ML methods only)
vn.mn.var.imp.int <<- 'mean.var.imp.int'
vn.mn.var.imp.BW <<- 'mean.var.imp.BW'
vn.mn.var.imp.MBW <<- 'mean.var.imp.MBW'
vn.mn.var.imp.BW.fM <<- 'mean.var.imp.BW.fM'

vn.mn.var.imp.ADG <<- 'mean.var.imp.ADG'
vn.mn.var.imp.NDF <<- 'mean.var.imp.NDF'
vn.mn.var.imp.CP <<- 'mean.var.imp.CP'
vn.mn.var.imp.NDF_digest <<- 'mean.var.imp.NDF_digest'

vn.mn.var.imp.ADL <<- 'mean.var.imp.ADL'
vn.mn.var.imp.OM_digest <<- 'mean.var.imp.OM_digest '
vn.mn.var.imp.DM_digest <<- 'mean.var.imp.DM_digest '
vn.mn.var.imp.DM  <<- 'mean.var.imp.DM'

# Variable importance in relative terms 
vn.mn.var.rel.imp.int <<- 'mean.var.rel.imp.int'
vn.mn.var.rel.imp.BW <<- 'mean.var.rel.imp.BW'
vn.mn.var.rel.imp.MBW <<- 'mean.var.rel.imp.MBW'
vn.mn.var.rel.imp.BW.fM <<- 'mean.var.rel.imp.BW.fM'

vn.mn.var.rel.imp.ADG <<- 'mean.var.rel.imp.ADG'
vn.mn.var.rel.imp.NDF <<- 'mean.var.rel.imp.NDF'
vn.mn.var.rel.imp.CP <<- 'mean.var.rel.imp.CP'
vn.mn.var.rel.imp.NDF_digest <<- 'mean.var.rel.imp.NDF_digest'
vn.mn.var.rel.imp.ADL <<- 'mean.var.rel.imp.ADL'
vn.mn.var.rel.imp.OM_digest <<- 'mean.var.rel.imp.OM_digest '
vn.mn.var.rel.imp.DM_digest <<- 'mean.var.rel.imp.DM_digest '
vn.mn.var.rel.imp.DM  <<- 'mean.var.rel.imp.DM'



vn.sd.var.imp.rel.int <<- 'sd.rel.var.imp.int'
vn.sd.var.imp.rel.BW <<- 'sd.rel.var.imp.BW'
vn.sd.var.imp.rel.MBW <<- 'sd.rel.var.imp.MBW'
vn.sd.var.imp.rel.BW.fM <<- 'sd.rel.var.imp.BW.fM'

vn.sd.var.imp.rel.ADG <<- 'sd.rel.var.imp.ADG'
vn.sd.var.imp.rel.NDF <<- 'sd.rel.var.imp.NDF'
vn.sd.var.imp.rel.CP <<- 'sd.rel.var.imp.CP'
vn.sd.var.imp.rel.NDF_digest <<- 'sd.rel.var.imp.NDF_digest'
vn.sd.var.rel.imp.ADL <<- 'sd.var.rel.imp.ADL'
vn.sd.var.rel.imp.OM_digest <<- 'sd.var.rel.imp.OM_digest '
vn.sd.var.rel.imp.DM_digest <<- 'sd.var.rel.imp.DM_digest '
vn.sd.var.rel.imp.DM  <<- 'sd.var.rel.imp.DM'

vn.sd.var.imp.int <<- 'sd.var.imp.int'
vn.sd.var.imp.BW <<- 'sd.var.imp.BW'
vn.sd.var.imp.MBW <<- 'sd.var.imp.MBW'
vn.sd.var.imp.BW.fM <<- 'sd.var.imp.BW.fM'

vn.sd.var.imp.ADG <<- 'sd.var.imp.ADG'
vn.sd.var.imp.NDF <<- 'sd.var.imp.NDF'
vn.sd.var.imp.CP <<- 'sd.var.imp.CP'
vn.sd.var.imp.NDF_digest <<- 'sd.var.imp.NDF_digest'
vn.sd.var.imp.ADL <<- 'sd.var.imp.ADL'
vn.sd.var.imp.OM_digest <<- 'sd.var.imp.OM_digest '
vn.sd.var.imp.DM_digest <<- 'sd.var.imp.DM_digest '
vn.sd.var.imp.DM  <<- 'sd.var.imp.DM'


# Outlier control
ol.status.residual.method.var.name <<- 'ol.status.error.SDs'
ol.status.range.method.var.name <<- 'ol.status.absolute.range.method'


# Threshold values





# Coefficient estimates - whole sample
vn.coef.ws.intercept <<- 'ws.coef.intercept'
vn.coef.ws.offset <<- 'ws.coef.offset'
vn.coef.ws.offset.plus.intercept <<- 'ws.coef.offset.plus.intercept'

vn.coef.ws.GRAZ <<- 'ws.coef.GRAZ'
vn.coef.ws.EXOT <<- 'ws.coef.EXOT'

vn.coef.ws.bw <<- 'ws.coef.bw_kg'
vn.coef.ws.bw.e25 <<- 'ws.coef.bw_kg.e25'
vn.coef.ws.bw.sqt <<- 'ws.coef.bw_kg.sqt'
vn.coef.ws.bw.e75 <<- 'ws.coef.bw_kg.e75'
vn.coef.ws.bw.sqd <<- 'ws.coef.bw_kg.sqd'
vn.coef.ws.bw.cbd <<- 'ws.coef.bw_kg.cbd'
vn.coef.ws.bw.log <<- 'ws.coef.bw_kg.log'


vn.coef.ws.mbw <<- 'ws.coef.Met_bw_kg'
vn.coef.ws.mbw.e25 <<- 'ws.coef.Met_bw_kg.e25'
vn.coef.ws.mbw.sqt <<- 'ws.coef.Met_bw_kg.sqt'
vn.coef.ws.mbw.e75 <<- 'ws.coef.Met_bw_kg.e75'
vn.coef.ws.mbw.sqd <<- 'ws.coef.Met_bw_kg.sqd'
vn.coef.ws.mbw.cbd <<- 'ws.coef.Met_bw_kg.cbd'
vn.coef.ws.mbw.log <<- 'ws.coef.Met_bw_kg.log'


vn.coef.ws.bw_frac_Mat <<- 'ws.coef.bw_frac_Mat'
vn.coef.ws.bw_frac_Mat.e25 <<- 'ws.coef.bw_frac_Mat.e25'
vn.coef.ws.bw_frac_Mat.sqt <<- 'ws.coef.bw_frac_Mat.sqt'
vn.coef.ws.bw_frac_Mat.e75 <<- 'ws.coef.bw_frac_Mat.e75'
vn.coef.ws.bw_frac_Mat.sqd <<- 'ws.coef.bw_frac_Mat.sqd'
vn.coef.ws.bw_frac_Mat.cbd <<- 'ws.coef.bw_frac_Mat.cbd'
vn.coef.ws.bw_frac_Mat.log <<- 'ws.coef.bw_frac_Mat.log'


vn.coef.ws.ADG <<- 'ws.coef.adg_kg_day'
vn.coef.ws.ADG.e25 <<- 'ws.coef.adg_kg_day.e25'
vn.coef.ws.ADG.sqt <<- 'ws.coef.adg_kg_day.sqt'
vn.coef.ws.ADG.e75 <<- 'ws.coef.adg_kg_day.e75'
vn.coef.ws.ADG.sqd <<- 'ws.coef.adg_kg_day.sqd'
vn.coef.ws.ADG.cbd <<- 'ws.coef.adg_kg_day.cbd'
vn.coef.ws.ADG.log <<- 'ws.coef.adg_kg_day.log'

vn.coef.ws.MY <<- 'ws.coef.milk_prod_kg_d'
vn.coef.ws.MY.e25 <<- 'ws.coef.milk_prod_kg_d.e25'
vn.coef.ws.MY.sqt <<- 'ws.coef.milk_prod_kg_d.sqt'
vn.coef.ws.MY.e75 <<- 'ws.coef.milk_prod_kg_d.e75'
vn.coef.ws.MY.sqd <<- 'ws.coef.milk_prod_kg_d.sqd'
vn.coef.ws.MY.cbd <<- 'ws.coef.milk_prod_kg_d.cbd'
vn.coef.ws.MY.log <<- 'ws.coef.milk_prod_kg_d.log'

vn.coef.ws.GES <<- 'ws.coef.is_gestating'
vn.coef.ws.GES.e25 <<- 'ws.coef.is_gestating.e25'
vn.coef.ws.GES.sqt <<- 'ws.coef.is_gestating.sqt'
vn.coef.ws.GES.e75 <<- 'ws.coef.is_gestating.e75'
vn.coef.ws.GES.sqd <<- 'ws.coef.is_gestating.sqd'
vn.coef.ws.GES.cbd <<- 'ws.coef.is_gestating.cbd'
vn.coef.ws.GES.log <<- 'ws.coef.is_gestating.log'


vn.coef.ws.NDF <<- 'ws.coef.NDF'
vn.coef.ws.NDF.e25 <<- 'ws.coef.NDF.e25'
vn.coef.ws.NDF.sqt <<- 'ws.coef.NDF.sqt'
vn.coef.ws.NDF.e75 <<- 'ws.coef.NDF.e75'
vn.coef.ws.NDF.sqd <<- 'ws.coef.NDF.sqd'
vn.coef.ws.NDF.cbd <<- 'ws.coef.NDF.cbd'
vn.coef.ws.NDF.log <<- 'ws.coef.NDF.log'

vn.coef.ws.ADF <<- 'ws.coef.ADF'
vn.coef.ws.ADF.e25 <<- 'ws.coef.ADF.e25'
vn.coef.ws.ADF.sqt <<- 'ws.coef.ADF.sqt'
vn.coef.ws.ADF.e75 <<- 'ws.coef.ADF.e75'
vn.coef.ws.ADF.sqd <<- 'ws.coef.ADF.sqd'
vn.coef.ws.ADF.cbd <<- 'ws.coef.ADF.cbd'
vn.coef.ws.ADF.log <<- 'ws.coef.ADF.log'

vn.coef.ws.CP <<- 'ws.coef.CP'
vn.coef.ws.CP.e25 <<- 'ws.coef.CP_nutrition.e25'
vn.coef.ws.CP.sqt <<- 'ws.coef.CP_nutrition.sqt'
vn.coef.ws.CP.e75 <<- 'ws.coef.CP_nutrition.e75'
vn.coef.ws.CP.sqd <<- 'ws.coef.CP_nutrition.sqd'
vn.coef.ws.CP.cbd <<- 'ws.coef.CP_nutrition.cbd'
vn.coef.ws.CP.log <<- 'ws.coef.CP_nutrition.log'

vn.coef.ws.EE <<- 'ws.coef.EE'
vn.coef.ws.EE.e25 <<- 'ws.coef.EE_nutrition.e25'
vn.coef.ws.EE.sqt <<- 'ws.coef.EE_nutrition.sqt'
vn.coef.ws.EE.e75 <<- 'ws.coef.EE_nutrition.e75'
vn.coef.ws.EE.sqd <<- 'ws.coef.EE_nutrition.sqd'
vn.coef.ws.EE.cbd <<- 'ws.coef.EE_nutrition.cbd'
vn.coef.ws.EE.log <<- 'ws.coef.EE_nutrition.log'

vn.coef.ws.Ash <<- 'ws.coef.Ash'
vn.coef.ws.Ash.e25 <<- 'ws.coef.Ash_nutrition.e25'
vn.coef.ws.Ash.sqt <<- 'ws.coef.Ash_nutrition.sqt'
vn.coef.ws.Ash.e75 <<- 'ws.coef.Ash_nutrition.e75'
vn.coef.ws.Ash.sqd <<- 'ws.coef.Ash_nutrition.sqd'
vn.coef.ws.Ash.cbd <<- 'ws.coef.Ash_nutrition.cbd'
vn.coef.ws.Ash.log <<- 'ws.coef.Ash_nutrition.log'

vn.coef.ws.NDF_Dig <<- 'ws.coef.NDF_digest'
vn.coef.ws.NDF_Dig.e25 <<- 'ws.coef.NDF_digest.e25'
vn.coef.ws.NDF_Dig.sqt <<- 'ws.coef.NDF_digest.sqt'
vn.coef.ws.NDF_Dig.e75 <<- 'ws.coef.NDF_digest.e75'
vn.coef.ws.NDF_Dig.sqd <<- 'ws.coef.NDF_digest.sqd'
vn.coef.ws.NDF_Dig.cbd <<- 'ws.coef.NDF_digest.cbd'
vn.coef.ws.NDF_Dig.log <<- 'ws.coef.NDF_digest.log'

vn.coef.ws.ADL <<- 'ws.coef.ADL'
vn.coef.ws.ADL.e25 <<- 'ws.coef.ADL_nutrition.e25'
vn.coef.ws.ADL.sqt <<- 'ws.coef.ADL_nutrition.sqt'
vn.coef.ws.ADL.e75 <<- 'ws.coef.ADL_nutrition.e75'
vn.coef.ws.ADL.sqd <<- 'ws.coef.ADL_nutrition.sqd'
vn.coef.ws.ADL.cbd <<- 'ws.coef.ADL_nutrition.cbd'
vn.coef.ws.ADL.log <<- 'ws.coef.ADL_nutrition.log'

vn.coef.ws.DM_Dig <<- 'ws.coef.DM_digest'
vn.coef.ws.DM_Dig.e25 <<- 'ws.coef.DM_digest.e25'
vn.coef.ws.DM_Dig.sqt <<- 'ws.coef.DM_digest.sqt'
vn.coef.ws.DM_Dig.e75 <<- 'ws.coef.DM_digest.e75'
vn.coef.ws.DM_Dig.sqd <<- 'ws.coef.DM_digest.sqd'
vn.coef.ws.DM_Dig.cbd <<- 'ws.coef.DM_digest.cbd'
vn.coef.ws.DM_Dig.log <<- 'ws.coef.DM_digest.log'


vn.coef.ws.OM_Dig <<- 'ws.coef.OM_digest'
vn.coef.ws.OM_Dig.e25 <<- 'ws.coef.OM_digest.e25'
vn.coef.ws.OM_Dig.sqt <<- 'ws.coef.OM_digest.sqt'
vn.coef.ws.OM_Dig.e75 <<- 'ws.coef.OM_digest.e75'
vn.coef.ws.OM_Dig.sqd <<- 'ws.coef.OM_digest.sqd'
vn.coef.ws.OM_Dig.cbd <<- 'ws.coef.OM_digest.cbd'
vn.coef.ws.OM_Dig.log <<- 'ws.coef.OM_digest.log'

vn.coef.ws.DM <<- 'ws.coef.DM_digest'
vn.coef.ws.DM.e25 <<- 'ws.coef.DM_digest.e25'
vn.coef.ws.DM.sqt <<- 'ws.coef.DM_digest.sqt'
vn.coef.ws.DM.e75 <<- 'ws.coef.DM_digest.e75'
vn.coef.ws.DM.sqd <<- 'ws.coef.DM_digest.sqd'
vn.coef.ws.DM.cbd <<- 'ws.coef.DM_digest.cbd'
vn.coef.ws.DM.log <<- 'ws.coef.DM_digest.log'


# Variable names -- coefficient standard errors 
vn.coef.se.ws.intercept <<- 'ws.coef.se.intercept'
vn.coef.se.ws.offset <<- 'ws.coef.se.offset'

vn.coef.se.ws.GRAZ <<- 'ws.coef.se.GRAZ'
vn.coef.se.ws.EXOT <<- 'ws.coef.se.EXOT'

vn.coef.se.ws.bw <<- 'ws.coef.se.bw_kg'
vn.coef.se.ws.bw.e25 <<- 'ws.coef.se.bw_kg.e25'
vn.coef.se.ws.bw.sqt <<- 'ws.coef.se.bw_kg.sqt'
vn.coef.se.ws.bw.e75 <<- 'ws.coef.se.bw_kg.e75'
vn.coef.se.ws.bw.sqd <<- 'ws.coef.se.bw_kg.sqd'
vn.coef.se.ws.bw.cbd <<- 'ws.coef.se.bw_kg.cbd'
vn.coef.se.ws.bw.log <<- 'ws.coef.se.bw_kg.log'


vn.coef.se.ws.mbw <<- 'ws.coef.se.Met_bw_kg'
vn.coef.se.ws.mbw.e25 <<- 'ws.coef.se.Met_bw_kg.e25'
vn.coef.se.ws.mbw.sqt <<- 'ws.coef.se.Met_bw_kg.sqt'
vn.coef.se.ws.mbw.e75 <<- 'ws.coef.se.Met_bw_kg.e75'
vn.coef.se.ws.mbw.sqd <<- 'ws.coef.se.Met_bw_kg.sqd'
vn.coef.se.ws.mbw.cbd <<- 'ws.coef.se.Met_bw_kg.cbd'
vn.coef.se.ws.mbw.log <<- 'ws.coef.se.Met_bw_kg.log'


vn.coef.se.ws.bw_frac_Mat <<- 'ws.coef.se.bw_frac_Mat'
vn.coef.se.ws.bw_frac_Mat.e25 <<- 'ws.coef.se.bw_frac_Mat.e25'
vn.coef.se.ws.bw_frac_Mat.sqt <<- 'ws.coef.se.bw_frac_Mat.sqt'
vn.coef.se.ws.bw_frac_Mat.e75 <<- 'ws.coef.se.bw_frac_Mat.e75'
vn.coef.se.ws.bw_frac_Mat.sqd <<- 'ws.coef.se.bw_frac_Mat.sqd'
vn.coef.se.ws.bw_frac_Mat.cbd <<- 'ws.coef.se.bw_frac_Mat.cbd'
vn.coef.se.ws.bw_frac_Mat.log <<- 'ws.coef.se.bw_frac_Mat.log'

vn.coef.se.ws.ADG <<- 'ws.coef.se.adg_kg_day'
vn.coef.se.ws.ADG.e25 <<- 'ws.coef.se.adg_kg_day.e25'
vn.coef.se.ws.ADG.sqt <<- 'ws.coef.se.adg_kg_day.sqt'
vn.coef.se.ws.ADG.e75 <<- 'ws.coef.se.adg_kg_day.e75'
vn.coef.se.ws.ADG.sqd <<- 'ws.coef.se.adg_kg_day.sqd'
vn.coef.se.ws.ADG.cbd <<- 'ws.coef.se.adg_kg_day.cbd'
vn.coef.se.ws.ADG.log <<- 'ws.coef.se.adg_kg_day.log'

vn.coef.se.ws.MY <<- 'ws.coef.se.milk_prod_kg_d'
vn.coef.se.ws.MY.e25 <<- 'ws.coef.se.milk_prod_kg_d.e25'
vn.coef.se.ws.MY.sqt <<- 'ws.coef.se.milk_prod_kg_d.sqt'
vn.coef.se.ws.MY.e75 <<- 'ws.coef.se.milk_prod_kg_d.e75'
vn.coef.se.ws.MY.sqd <<- 'ws.coef.se.milk_prod_kg_d.sqd'
vn.coef.se.ws.MY.cbd <<- 'ws.coef.se.milk_prod_kg_d.cbd'
vn.coef.se.ws.MY.log <<- 'ws.coef.se.milk_prod_kg_d.log'

vn.coef.se.ws.GES <<- 'ws.coef.se.is_gestating'
vn.coef.se.ws.GES.e25 <<- 'ws.coef.se.is_gestating.e25'
vn.coef.se.ws.GES.sqt <<- 'ws.coef.se.is_gestating.sqt'
vn.coef.se.ws.GES.e75 <<- 'ws.coef.se.is_gestating.e75'
vn.coef.se.ws.GES.sqd <<- 'ws.coef.se.is_gestating.sqd'
vn.coef.se.ws.GES.cbd <<- 'ws.coef.se.is_gestating.cbd'
vn.coef.se.ws.GES.log <<- 'ws.coef.se.is_gestating.log'

vn.coef.se.ws.NDF <<- 'ws.coef.se.NDF'
vn.coef.se.ws.NDF.e25 <<- 'ws.coef.se.NDF.e25'
vn.coef.se.ws.NDF.sqt <<- 'ws.coef.se.NDF.sqt'
vn.coef.se.ws.NDF.e75 <<- 'ws.coef.se.NDF.e75'
vn.coef.se.ws.NDF.sqd <<- 'ws.coef.se.NDF.sqd'
vn.coef.se.ws.NDF.cbd <<- 'ws.coef.se.NDF.cbd'
vn.coef.se.ws.NDF.log <<- 'ws.coef.se.NDF.log'

vn.coef.se.ws.ADF <<- 'ws.coef.se.ADF'
vn.coef.se.ws.ADF.e25 <<- 'ws.coef.se.ADF.e25'
vn.coef.se.ws.ADF.sqt <<- 'ws.coef.se.ADF.sqt'
vn.coef.se.ws.ADF.e75 <<- 'ws.coef.se.ADF.e75'
vn.coef.se.ws.ADF.sqd <<- 'ws.coef.se.ADF.sqd'
vn.coef.se.ws.ADF.cbd <<- 'ws.coef.se.ADF.cbd'
vn.coef.se.ws.ADF.log <<- 'ws.coef.se.ADF.log'

vn.coef.se.ws.CP <<- 'ws.coef.se.CP'
vn.coef.se.ws.CP.e25 <<- 'ws.coef.se.CP_nutrition.e25'
vn.coef.se.ws.CP.sqt <<- 'ws.coef.se.CP_nutrition.sqt'
vn.coef.se.ws.CP.e75 <<- 'ws.coef.se.CP_nutrition.e75'
vn.coef.se.ws.CP.sqd <<- 'ws.coef.se.CP_nutrition.sqd'
vn.coef.se.ws.CP.cbd <<- 'ws.coef.se.CP_nutrition.cbd'
vn.coef.se.ws.CP.log <<- 'ws.coef.se.CP_nutrition.log'

vn.coef.se.ws.EE <<- 'ws.coef.se.EE'
vn.coef.se.ws.EE.e25 <<- 'ws.coef.se.EE_nutrition.e25'
vn.coef.se.ws.EE.sqt <<- 'ws.coef.se.EE_nutrition.sqt'
vn.coef.se.ws.EE.e75 <<- 'ws.coef.se.EE_nutrition.e75'
vn.coef.se.ws.EE.sqd <<- 'ws.coef.se.EE_nutrition.sqd'
vn.coef.se.ws.EE.cbd <<- 'ws.coef.se.EE_nutrition.cbd'
vn.coef.se.ws.EE.log <<- 'ws.coef.se.EE_nutrition.log'

vn.coef.se.ws.Ash <<- 'ws.coef.se.Ash'
vn.coef.se.ws.Ash.e25 <<- 'ws.coef.se.Ash_nutrition.e25'
vn.coef.se.ws.Ash.sqt <<- 'ws.coef.se.Ash_nutrition.sqt'
vn.coef.se.ws.Ash.e75 <<- 'ws.coef.se.Ash_nutrition.e75'
vn.coef.se.ws.Ash.sqd <<- 'ws.coef.se.Ash_nutrition.sqd'
vn.coef.se.ws.Ash.cbd <<- 'ws.coef.se.Ash_nutrition.cbd'
vn.coef.se.ws.Ash.log <<- 'ws.coef.se.Ash_nutrition.log'

vn.coef.se.ws.NDF_Dig <<- 'ws.coef.se.NDF_digest'
vn.coef.se.ws.NDF_Dig.e25 <<- 'ws.coef.se.NDF_digest.e25'
vn.coef.se.ws.NDF_Dig.sqt <<- 'ws.coef.se.NDF_digest.sqt'
vn.coef.se.ws.NDF_Dig.e75 <<- 'ws.coef.se.NDF_digest.e75'
vn.coef.se.ws.NDF_Dig.sqd <<- 'ws.coef.se.NDF_digest.sqd'
vn.coef.se.ws.NDF_Dig.cbd <<- 'ws.coef.se.NDF_digest.cbd'
vn.coef.se.ws.NDF_Dig.log <<- 'ws.coef.se.NDF_digest.log'

vn.coef.se.ws.ADL <<- 'ws.coef.se.ADL'
vn.coef.se.ws.ADL.e25 <<- 'ws.coef.se.ADL_nutrition.e25'
vn.coef.se.ws.ADL.sqt <<- 'ws.coef.se.ADL_nutrition.sqt'
vn.coef.se.ws.ADL.e75 <<- 'ws.coef.se.ADL_nutrition.e75'
vn.coef.se.ws.ADL.sqd <<- 'ws.coef.se.ADL_nutrition.sqd'
vn.coef.se.ws.ADL.cbd <<- 'ws.coef.se.ADL_nutrition.cbd'
vn.coef.se.ws.ADL.log <<- 'ws.coef.se.ADL_nutrition.log'

vn.coef.se.ws.DM_Dig <<- 'ws.coef.se.DM_digest'
vn.coef.se.ws.DM_Dig.e25 <<- 'ws.coef.se.DM_digest.e25'
vn.coef.se.ws.DM_Dig.sqt <<- 'ws.coef.se.DM_digest.sqt'
vn.coef.se.ws.DM_Dig.e75 <<- 'ws.coef.se.DM_digest.e75'
vn.coef.se.ws.DM_Dig.sqd <<- 'ws.coef.se.DM_digest.sqd'
vn.coef.se.ws.DM_Dig.cbd <<- 'ws.coef.se.DM_digest.cbd'
vn.coef.se.ws.DM_Dig.log <<- 'ws.coef.se.DM_digest.log'


vn.coef.se.ws.OM_Dig <<- 'ws.coef.se.OM_digest'
vn.coef.se.ws.OM_Dig.e25 <<- 'ws.coef.se.OM_digest.e25'
vn.coef.se.ws.OM_Dig.sqt <<- 'ws.coef.se.OM_digest.sqt'
vn.coef.se.ws.OM_Dig.e75 <<- 'ws.coef.se.OM_digest.e75'
vn.coef.se.ws.OM_Dig.sqd <<- 'ws.coef.se.OM_digest.sqd'
vn.coef.se.ws.OM_Dig.cbd <<- 'ws.coef.se.OM_digest.cbd'
vn.coef.se.ws.OM_Dig.log <<- 'ws.coef.se.OM_digest.log'

vn.coef.se.ws.DM <<- 'ws.coef.se.DM_digest'
vn.coef.se.ws.DM_Dig.e25 <<- 'ws.coef.se.DM_digest.e25'
vn.coef.se.ws.DM_Dig.sqt <<- 'ws.coef.se.DM_digest.sqt'
vn.coef.se.ws.DM_Dig.e75 <<- 'ws.coef.se.DM_digest.e75'
vn.coef.se.ws.DM_Dig.sqd <<- 'ws.coef.se.DM_digest.sqd'
vn.coef.se.ws.DM_Dig.cbd <<- 'ws.coef.se.DM_digest.cbd'
vn.coef.se.ws.DM_Dig.log <<- 'ws.coef.se.DM_digest.log'


vn.coef.se.ws.DM <<- 'ws.coef.se.DM'
vn.coef.se.ws.DM.e25 <<- 'ws.coef.se.DM.e25'
vn.coef.se.ws.DM.sqt <<- 'ws.coef.se.DM.sqt'
vn.coef.se.ws.DM.e75 <<- 'ws.coef.se.DM.e75'
vn.coef.se.ws.DM.sqd <<- 'ws.coef.se.DM.sqd'
vn.coef.se.ws.DM.cbd <<- 'ws.coef.se.DM.cbd'
vn.coef.se.ws.DM.log <<- 'ws.coef.se.DM.log'



# Variable names -- coefficient statistical signifiance
vn.coef.sign.ws.intercept <<- 'ws.coef.sign.intercept'
vn.coef.sign.ws.offset <<- 'ws.coef.sign.offset'

vn.coef.sign.ws.GRAZ <<- 'ws.coef.sign.GRAZ'
vn.coef.sign.ws.EXOT <<- 'ws.coef.sign.EXOT'

vn.coef.sign.ws.bw <<- 'ws.coef.sign.bw_kg'
vn.coef.sign.ws.bw.e25 <<- 'ws.coef.sign.bw_kg.e25'
vn.coef.sign.ws.bw.sqt <<- 'ws.coef.sign.bw_kg.sqt'
vn.coef.sign.ws.bw.e75 <<- 'ws.coef.sign.bw_kg.e75'
vn.coef.sign.ws.bw.sqd <<- 'ws.coef.sign.bw_kg.sqd'
vn.coef.sign.ws.bw.cbd <<- 'ws.coef.sign.bw_kg.cbd'
vn.coef.sign.ws.bw.log <<- 'ws.coef.sign.bw_kg.log'


vn.coef.sign.ws.BW_frac_Mat <<- 'ws.coef.sign.BW_frac_Mat' 
vn.coef.sign.ws.BW_frac_Mat.e25 <<- 'ws.coef.sign.BW_frac_Mat.e25'
vn.coef.sign.ws.BW_frac_Mat.sqt <<- 'ws.coef.sign.BW_frac_Mat.sqt'
vn.coef.sign.ws.BW_frac_Mat.e75 <<- 'ws.coef.sign.BW_frac_Mat.e75'
vn.coef.sign.ws.BW_frac_Mat.sqd <<- 'ws.coef.sign.BW_frac_Mat.sqd' 
vn.coef.sign.ws.BW_frac_Mat.cbd <<- 'ws.coef.sign.BW_frac_Mat.cbd' 
vn.coef.sign.ws.BW_frac_Mat.log <<- 'ws.coef.sign.BW_frac_Mat.log'


vn.coef.sign.ws.mbw <<- 'ws.coef.sign.Met_bw_kg'
vn.coef.sign.ws.mbw.e25 <<-  'ws.coef.sign.Met_bw_kg.e25'
vn.coef.sign.ws.mbw.sqt <<-  'ws.coef.sign.Met_bw_kg.sqt'
vn.coef.sign.ws.mbw.e75 <<-  'ws.coef.sign.Met_bw_kg.e75'
vn.coef.sign.ws.mbw.sqd <<- 'ws.coef.sign.Met_bw_kg.sqd'
vn.coef.sign.ws.mbw.cbd <<- 'ws.coef.sign.Met_bw_kg.cbd'
vn.coef.sign.ws.mbw.log <<-  'ws.coef.sign.Met_bw_kg.log'


vn.coef.sign.ws.ADG <<- 'ws.coef.sign.adg_kg_day'
vn.coef.sign.ws.ADG.e25 <<- 'ws.coef.sign.adg_kg_day.e25'
vn.coef.sign.ws.ADG.sqt <<- 'ws.coef.sign.adg_kg_day.sqt'
vn.coef.sign.ws.ADG.e75 <<- 'ws.coef.sign.adg_kg_day.e75'
vn.coef.sign.ws.ADG.sqd <<- 'ws.coef.sign.adg_kg_day.sqd'
vn.coef.sign.ws.ADG.cbd <<- 'ws.coef.sign.adg_kg_day.cbd'
vn.coef.sign.ws.ADG.log <<- 'ws.coef.sign.adg_kg_day.log'

vn.coef.sign.ws.MY <<- 'ws.coef.sign.milk_prod_kg_d'
vn.coef.sign.ws.MY.e25 <<- 'ws.coef.sign.milk_prod_kg_d.e25'
vn.coef.sign.ws.MY.sqt <<- 'ws.coef.sign.milk_prod_kg_d.sqt'
vn.coef.sign.ws.MY.e75 <<- 'ws.coef.sign.milk_prod_kg_d.e75'
vn.coef.sign.ws.MY.sqd <<- 'ws.coef.sign.milk_prod_kg_d.sqd'
vn.coef.sign.ws.MY.cbd <<- 'ws.coef.sign.milk_prod_kg_d.cbd'
vn.coef.sign.ws.MY.log <<- 'ws.coef.sign.milk_prod_kg_d.log'

vn.coef.sign.ws.GES <<- 'ws.coef.sign.is_gestating'
vn.coef.sign.ws.GES.e25 <<- 'ws.coef.sign.is_gestating.e25'
vn.coef.sign.ws.GES.sqt <<- 'ws.coef.sign.is_gestating.sqt'
vn.coef.sign.ws.GES.e75 <<- 'ws.coef.sign.is_gestating.e75'
vn.coef.sign.ws.GES.sqd <<- 'ws.coef.sign.is_gestating.sqd'
vn.coef.sign.ws.GES.cbd <<- 'ws.coef.sign.is_gestating.cbd'
vn.coef.sign.ws.GES.log <<- 'ws.coef.sign.is_gestating.log'

vn.coef.sign.ws.NDF <<- 'ws.coef.sign.NDF'
vn.coef.sign.ws.NDF.e25 <<- 'ws.coef.sign.NDF.e25'
vn.coef.sign.ws.NDF.sqt <<- 'ws.coef.sign.NDF.sqt'
vn.coef.sign.ws.NDF.e75 <<- 'ws.coef.sign.NDF.e75'
vn.coef.sign.ws.NDF.sqd <<- 'ws.coef.sign.NDF.sqd'
vn.coef.sign.ws.NDF.cbd <<- 'ws.coef.sign.NDF.cbd'
vn.coef.sign.ws.NDF.log <<- 'ws.coef.sign.NDF.log'

vn.coef.sign.ws.ADF <<- 'ws.coef.sign.ADF'
vn.coef.sign.ws.ADF.e25 <<- 'ws.coef.sign.ADF.e25'
vn.coef.sign.ws.ADF.sqt <<- 'ws.coef.sign.ADF.sqt'
vn.coef.sign.ws.ADF.e75 <<- 'ws.coef.sign.ADF.e75'
vn.coef.sign.ws.ADF.sqd <<- 'ws.coef.sign.ADF.sqd'
vn.coef.sign.ws.ADF.cbd <<- 'ws.coef.sign.ADF.cbd'
vn.coef.sign.ws.ADF.log <<- 'ws.coef.sign.ADF.log'

vn.coef.sign.ws.CP <<- 'ws.coef.sign.CP'
vn.coef.sign.ws.CP.e25 <<- 'ws.coef.sign.CP_nutrition.e25'
vn.coef.sign.ws.CP.sqt <<- 'ws.coef.sign.CP_nutrition.sqt'
vn.coef.sign.ws.CP.e75 <<- 'ws.coef.sign.CP_nutrition.e75'
vn.coef.sign.ws.CP.sqd <<- 'ws.coef.sign.CP_nutrition.sqd'
vn.coef.sign.ws.CP.cbd <<- 'ws.coef.sign.CP_nutrition.cbd'
vn.coef.sign.ws.CP.log <<- 'ws.coef.sign.CP_nutrition.log'

vn.coef.sign.ws.EE <<- 'ws.coef.sign.EE'
vn.coef.sign.ws.EE.e25 <<- 'ws.coef.sign.EE_nutrition.e25'
vn.coef.sign.ws.EE.sqt <<- 'ws.coef.sign.EE_nutrition.sqt'
vn.coef.sign.ws.EE.e75 <<- 'ws.coef.sign.EE_nutrition.e75'
vn.coef.sign.ws.EE.sqd <<- 'ws.coef.sign.EE_nutrition.sqd'
vn.coef.sign.ws.EE.cbd <<- 'ws.coef.sign.EE_nutrition.cbd'
vn.coef.sign.ws.EE.log <<- 'ws.coef.sign.EE_nutrition.log'

vn.coef.sign.ws.Ash <<- 'ws.coef.sign.Ash'
vn.coef.sign.ws.Ash.e25 <<- 'ws.coef.sign.Ash_nutrition.e25'
vn.coef.sign.ws.Ash.sqt <<- 'ws.coef.sign.Ash_nutrition.sqt'
vn.coef.sign.ws.Ash.e75 <<- 'ws.coef.sign.Ash_nutrition.e75'
vn.coef.sign.ws.Ash.sqd <<- 'ws.coef.sign.Ash_nutrition.sqd'
vn.coef.sign.ws.Ash.cbd <<- 'ws.coef.sign.Ash_nutrition.cbd'
vn.coef.sign.ws.Ash.log <<- 'ws.coef.sign.Ash_nutrition.log'

vn.coef.sign.ws.NDF_Dig <<- 'ws.coef.sign.NDF_digest'
vn.coef.sign.ws.NDF_Dig.e25 <<- 'ws.coef.sign.NDF_digest.e25'
vn.coef.sign.ws.NDF_Dig.sqt <<- 'ws.coef.sign.NDF_digest.sqt'
vn.coef.sign.ws.NDF_Dig.e75 <<- 'ws.coef.sign.NDF_digest.e75'
vn.coef.sign.ws.NDF_Dig.sqd <<- 'ws.coef.sign.NDF_digest.sqd'
vn.coef.sign.ws.NDF_Dig.cbd <<- 'ws.coef.sign.NDF_digest.cbd'
vn.coef.sign.ws.NDF_Dig.log <<- 'ws.coef.sign.NDF_digest.log'

vn.coef.sign.ws.ADL <<- 'ws.coef.sign.ADL'
vn.coef.sign.ws.ADL.e25 <<- 'ws.coef.sign.ADL_nutrition.e25'
vn.coef.sign.ws.ADL.sqt <<- 'ws.coef.sign.ADL_nutrition.sqt'
vn.coef.sign.ws.ADL.e75 <<- 'ws.coef.sign.ADL_nutrition.e75'
vn.coef.sign.ws.ADL.sqd <<- 'ws.coef.sign.ADL_nutrition.sqd'
vn.coef.sign.ws.ADL.cbd <<- 'ws.coef.sign.ADL_nutrition.cbd'
vn.coef.sign.ws.ADL.log <<- 'ws.coef.sign.ADL_nutrition.log'

vn.coef.sign.ws.DM_Dig <<- 'ws.coef.sign.DM_digest'
vn.coef.sign.ws.DM_Dig.e25 <<- 'ws.coef.sign.DM_digest.e25'
vn.coef.sign.ws.DM_Dig.sqt <<- 'ws.coef.sign.DM_digest.sqt'
vn.coef.sign.ws.DM_Dig.e75 <<- 'ws.coef.sign.DM_digest.e75'
vn.coef.sign.ws.DM_Dig.sqd <<- 'ws.coef.sign.DM_digest.sqd'
vn.coef.sign.ws.DM_Dig.cbd <<- 'ws.coef.sign.DM_digest.cbd'
vn.coef.sign.ws.DM_Dig.log <<- 'ws.coef.sign.DM_digest.log'


vn.coef.sign.ws.OM_Dig <<- 'ws.coef.sign.OM_digest'
vn.coef.sign.ws.OM_Dig.e25 <<- 'ws.coef.sign.OM_digest.e25'
vn.coef.sign.ws.OM_Dig.sqt <<- 'ws.coef.sign.OM_digest.sqt'
vn.coef.sign.ws.OM_Dig.e75 <<- 'ws.coef.sign.OM_digest.e75'
vn.coef.sign.ws.OM_Dig.sqd <<- 'ws.coef.sign.OM_digest.sqd'
vn.coef.sign.ws.OM_Dig.cbd <<- 'ws.coef.sign.OM_digest.cbd'
vn.coef.sign.ws.OM_Dig.log <<- 'ws.coef.sign.OM_digest.log'

vn.coef.sign.ws.DM <<- 'ws.coef.sign.DM_digest'
vn.coef.sign.ws.DM_Dig.e25 <<- 'ws.coef.sign.DM_digest.e25'
vn.coef.sign.ws.DM_Dig.sqt <<- 'ws.coef.sign.DM_digest.sqt'
vn.coef.sign.ws.DM_Dig.e75 <<- 'ws.coef.sign.DM_digest.e75'
vn.coef.sign.ws.DM_Dig.sqd <<- 'ws.coef.sign.DM_digest.sqd'
vn.coef.sign.ws.DM_Dig.cbd <<- 'ws.coef.sign.DM_digest.cbd'
vn.coef.sign.ws.DM_Dig.log <<- 'ws.coef.sign.DM_digest.log'


vn.coef.sign.ws.DM <<- 'ws.coef.sign.DM'
vn.coef.sign.ws.DM.e25 <<- 'ws.coef.sign.DM.e25'
vn.coef.sign.ws.DM.sqt <<- 'ws.coef.sign.DM.sqt'
vn.coef.sign.ws.DM.e75 <<- 'ws.coef.sign.DM.e75'
vn.coef.sign.ws.DM.sqd <<- 'ws.coef.sign.DM.sqd'
vn.coef.sign.ws.DM.cbd <<- 'ws.coef.sign.DM.cbd'
vn.coef.sign.ws.DM.log <<- 'ws.coef.sign.DM.log'



# Variance inflation factors
vn.VIF.bw <<- 'vif.bw_kg'
vn.VIF.GRAZ <<- 'vif.GRAZ'
vn.VIF.EXOT <<- 'vif.EXOT'
vn.VIF.mbw <<- 'vif.Met_bw_kg'
vn.VIF.bw_fM <<- 'vif.BW_frac_Mat'
vn.VIF.ADG <<- 'vif.ADG'
vn.VIF.MY <<- 'vif.MY'
vn.VIF.GES <<- 'vif.GES'
vn.VIF.NDF <<- 'vif.NDF_Nutrition'
vn.VIF.ADF <<- 'vif.ADF_Nutrition'
vn.VIF.CP <<- 'vif.CP_Nutrition'
vn.VIF.EE <<- 'vif.EE_Nutrition'
vn.VIF.Ash <<- 'vif.Ash_Nutrition'
vn.VIF.ADL <<- 'vif.ADL_Nutrition'
vn.VIF.NDF_Dig <<- 'vif.NDF_digest'
vn.VIF.DM_Dig <<- 'vif.DM_digest'
vn.VIF.OM_Dig <- 'vif.OM_digest'
vn.VIF.DM <- 'vif.DM'



# Coefficient estimates - BOOTSTRAP
{
vn.coef.bs.intercept <<- 'bs.coef.intercept'
vn.coef.bs.offset <<- 'bs.coef.offset'
  
vn.coef.bs.GRAZ <<- 'bs.coef.GRAZ'
vn.coef.bs.EXOT <<- 'bs.coef.EXOT'

vn.coef.bs.bw <<- 'bs.coef.bw_kg'
vn.coef.bs.bw.e25 <<- 'bs.coef.bw_kg.e25'
vn.coef.bs.bw.sqt <<- 'bs.coef.bw_kg.sqt'
vn.coef.bs.bw.e75 <<- 'bs.coef.bw_kg.e75'
vn.coef.bs.bw.sqd <<- 'bs.coef.bw_kg.sqd'
vn.coef.bs.bw.cbd <<- 'bs.coef.bw_kg.cbd'
vn.coef.bs.bw.log <<- 'bs.coef.bw_kg.log'

vn.coef.bs.mbw <<- 'bs.coef.Met_bw_kg'
vn.coef.bs.mbw.e25 <<- 'bs.coef.Met_bw_kg.e25'
vn.coef.bs.mbw.sqt <<- 'bs.coef.Met_bw_kg.sqt'
vn.coef.bs.mbw.e75 <<- 'bs.coef.Met_bw_kg.e75'
vn.coef.bs.mbw.sqd <<- 'bs.coef.Met_bw_kg.sqd'
vn.coef.bs.mbw.cbd <<- 'bs.coef.Met_bw_kg.cbd'
vn.coef.bs.mbw.log <<- 'bs.coef.Met_bw_kg.log'

vn.coef.bs.bw_fM <<- 'bs.coef.BW_frac_Mat'
vn.coef.bs.bw_fM.e25 <<- 'bs.coef.BW_frac_Mat.e25'
vn.coef.bs.bw_fM.sqt <<- 'bs.coef.BW_frac_Mat.sqt'
vn.coef.bs.bw_fM.e75 <<- 'bs.coef.BW_frac_Mat.e75'
vn.coef.bs.bw_fM.sqd <<- 'bs.coef.BW_frac_Mat.sqd'
vn.coef.bs.bw_fM.cbd <<- 'bs.coef.BW_frac_Mat.cbd'
vn.coef.bs.bw_fM.log <<- 'bs.coef.BW_frac_Mat.log'


vn.coef.bs.ADG <<- 'bs.coef.adg_kg_day'
vn.coef.bs.ADG.e25 <<- 'bs.coef.adg_kg_day.e25'
vn.coef.bs.ADG.sqt <<- 'bs.coef.adg_kg_day.sqt'
vn.coef.bs.ADG.e75 <<- 'bs.coef.adg_kg_day.e75'
vn.coef.bs.ADG.sqd <<- 'bs.coef.adg_kg_day.sqd'
vn.coef.bs.ADG.cbd <<- 'bs.coef.adg_kg_day.cbd'
vn.coef.bs.ADG.log <<- 'bs.coef.adg_kg_day.log'

vn.coef.bs.MY <<- 'bs.coef.milk_kg_day'  
vn.coef.bs.MY.e25 <<- 'bs.coef.milk_kg_day.e25'
vn.coef.bs.MY.sqt <<- 'bs.coef.milk_kg_day.sqt'
vn.coef.bs.MY.e75 <<- 'bs.coef.milk_kg_day.e75'
vn.coef.bs.MY.sqd <<- 'bs.coef.milk_kg_day.sqd'
vn.coef.bs.MY.cbd <<- 'bs.coef.milk_kg_day.cbd'
vn.coef.bs.MY.log <<- 'bs.coef.milk_kg_day.log'

vn.coef.bs.GES <<- 'bs.coef.is_gestating'  
vn.coef.bs.GES.e25 <<- 'bs.coef.is_gestating.e25'
vn.coef.bs.GES.sqt <<- 'bs.coef.is_gestating.sqt'
vn.coef.bs.GES.e75 <<- 'bs.coef.is_gestating.e75'
vn.coef.bs.GES.sqd <<- 'bs.coef.is_gestating.sqd'
vn.coef.bs.GES.cbd <<- 'bs.coef.is_gestating.cbd'
vn.coef.bs.GES.log <<- 'bs.coef.is_gestating.log'

vn.coef.bs.NDF <<- 'bs.coef.NDF'
vn.coef.bs.NDF.e25 <<- 'bs.coef.NDF.e25'
vn.coef.bs.NDF.sqt <<- 'bs.coef.NDF.sqt'
vn.coef.bs.NDF.e75 <<- 'bs.coef.NDF.e75'
vn.coef.bs.NDF.sqd <<- 'bs.coef.NDF.sqd'
vn.coef.bs.NDF.cbd <<- 'bs.coef.NDF.cbd'
vn.coef.bs.NDF.log <<- 'bs.coef.NDF.log'

vn.coef.bs.ADF <<- 'bs.coef.ADF'
vn.coef.bs.ADF.e25 <<- 'bs.coef.ADF.e25'
vn.coef.bs.ADF.sqt <<- 'bs.coef.ADF.sqt'
vn.coef.bs.ADF.e75 <<- 'bs.coef.ADF.e75'
vn.coef.bs.ADF.sqd <<- 'bs.coef.ADF.sqd'
vn.coef.bs.ADF.cbd <<- 'bs.coef.ADF.cbd'
vn.coef.bs.ADF.log <<- 'bs.coef.ADF.log'

vn.coef.bs.CP <<- 'bs.coef.CP'
vn.coef.bs.CP.e25 <<- 'bs.coef.CP_nutrition.e25'
vn.coef.bs.CP.sqt <<- 'bs.coef.CP_nutrition.sqt'
vn.coef.bs.CP.e75 <<- 'bs.coef.CP_nutrition.e75'
vn.coef.bs.CP.sqd <<- 'bs.coef.CP_nutrition.sqd'
vn.coef.bs.CP.cbd <<- 'bs.coef.CP_nutrition.cbd'
vn.coef.bs.CP.log <<- 'bs.coef.CP_nutrition.log'

vn.coef.bs.EE <<- 'bs.coef.EE'
vn.coef.bs.EE.e25 <<- 'bs.coef.EE_nutrition.e25'
vn.coef.bs.EE.sqt <<- 'bs.coef.EE_nutrition.sqt'
vn.coef.bs.EE.e75 <<- 'bs.coef.EE_nutrition.e75'
vn.coef.bs.EE.sqd <<- 'bs.coef.EE_nutrition.sqd'
vn.coef.bs.EE.cbd <<- 'bs.coef.EE_nutrition.cbd'
vn.coef.bs.EE.log <<- 'bs.coef.EE_nutrition.log'

vn.coef.bs.Ash <<- 'bs.coef.Ash'
vn.coef.bs.Ash.e25 <<- 'bs.coef.Ash_nutrition.e25'
vn.coef.bs.Ash.sqt <<- 'bs.coef.Ash_nutrition.sqt'
vn.coef.bs.Ash.e75 <<- 'bs.coef.Ash_nutrition.e75'
vn.coef.bs.Ash.sqd <<- 'bs.coef.Ash_nutrition.sqd'
vn.coef.bs.Ash.cbd <<- 'bs.coef.Ash_nutrition.cbd'
vn.coef.bs.Ash.log <<- 'bs.coef.Ash_nutrition.log'

vn.coef.bs.NDF_Dig <<- 'bs.coef.NDF_digest'
vn.coef.bs.NDF_Dig.e25 <<- 'bs.coef.NDF_digest.e25'
vn.coef.bs.NDF_Dig.sqt <<- 'bs.coef.NDF_digest.sqt'
vn.coef.bs.NDF_Dig.e75 <<- 'bs.coef.NDF_digest.e75'
vn.coef.bs.NDF_Dig.sqd <<- 'bs.coef.NDF_digest.sqd'
vn.coef.bs.NDF_Dig.cbd <<- 'bs.coef.NDF_digest.cbd'
vn.coef.bs.NDF_Dig.log <<- 'bs.coef.NDF_digest.log'


vn.coef.bs.ADL <<- 'bs.coef.ADL'
vn.coef.bs.ADL.e25 <<- 'bs.coef.ADL_nutrition.e25'
vn.coef.bs.ADL.sqt <<- 'bs.coef.ADL_nutrition.sqt'
vn.coef.bs.ADL.e75 <<- 'bs.coef.ADL_nutrition.e75'
vn.coef.bs.ADL.sqd <<- 'bs.coef.ADL_nutrition.sqd'
vn.coef.bs.ADL.cbd <<- 'bs.coef.ADL_nutrition.cbd'
vn.coef.bs.ADL.log <<- 'bs.coef.ADL_nutrition.log'

vn.coef.bs.DM_Dig <<- 'bs.coef.DM_digest'
vn.coef.bs.DM_Dig.e25 <<- 'bs.coef.DM_digest.e25'
vn.coef.bs.DM_Dig.sqt <<- 'bs.coef.DM_digest.sqt'
vn.coef.bs.DM_Dig.e75 <<- 'bs.coef.DM_digest.e75'
vn.coef.bs.DM_Dig.sqd <<- 'bs.coef.DM_digest.sqd'
vn.coef.bs.DM_Dig.cbd <<- 'bs.coef.DM_digest.cbd'
vn.coef.bs.DM_Dig.log <<- 'bs.coef.DM_digest.log'

vn.coef.bs.OM_Dig <<- 'bs.coef.OM_digest'
vn.coef.bs.OM_Dig.e25 <<- 'bs.coef.OM_digest.e25'
vn.coef.bs.OM_Dig.sqt <<- 'bs.coef.OM_digest.sqt'
vn.coef.bs.OM_Dig.e75 <<- 'bs.coef.OM_digest.e75'
vn.coef.bs.OM_Dig.sqd <<- 'bs.coef.OM_digest.sqd'
vn.coef.bs.OM_Dig.cbd <<- 'bs.coef.OM_digest.cbd'
vn.coef.bs.OM_Dig.log <<- 'bs.coef.OM_digest.log'

vn.coef.bs.DM <<- 'bs.coef.DM'
vn.coef.bs.DM.e25 <<- 'bs.coef.DM.e25'
vn.coef.bs.DM.sqt <<- 'bs.coef.DM.sqt'
vn.coef.bs.DM.e75 <<- 'bs.coef.DM.e75'
vn.coef.bs.DM.sqd <<- 'bs.coef.DM.sqd'
vn.coef.bs.DM.cbd <<- 'bs.coef.DM.cbd'
vn.coef.bs.DM.log <<- 'bs.coef.DM.log'
}

# Coefficient estimates - TRAIN DATASET
{
  vn.coef.train.intercept <<- 'train.coef.intercept'
  vn.coef.train.offset <<- 'train.coef.offset'
  
  vn.coef.train.GRAZ <<- 'train.coef.GRAZ'
  vn.coef.train.EXOT <<- 'train.coef.EXOT'
  
  vn.coef.train.bw <<- 'train.coef.bw_kg'
  vn.coef.train.bw.e25 <<- 'train.coef.bw_kg.e25'
  vn.coef.train.bw.sqt <<- 'train.coef.bw_kg.sqt'
  vn.coef.train.bw.e75 <<- 'train.coef.bw_kg.e75'
  vn.coef.train.bw.sqd <<- 'train.coef.bw_kg.sqd'
  vn.coef.train.bw.cbd <<- 'train.coef.bw_kg.cbd'
  vn.coef.train.bw.log <<- 'train.coef.bw_kg.log'
  
  vn.coef.train.mbw <<- 'train.coef.Met_bw_kg'
  vn.coef.train.mbw.e25 <<- 'train.coef.Met_bw_kg.e25'
  vn.coef.train.mbw.sqt <<- 'train.coef.Met_bw_kg.sqt'
  vn.coef.train.mbw.e75 <<- 'train.coef.Met_bw_kg.e75'
  vn.coef.train.mbw.sqd <<- 'train.coef.Met_bw_kg.sqd'
  vn.coef.train.mbw.cbd <<- 'train.coef.Met_bw_kg.cbd'
  vn.coef.train.mbw.log <<- 'train.coef.Met_bw_kg.log'
  
  vn.coef.train.bw_fM <<- 'train.coef.BW_frac_Mat'
  vn.coef.train.bw_fM.e25 <<- 'train.coef.BW_frac_Mat.e25'
  vn.coef.train.bw_fM.sqt <<- 'train.coef.BW_frac_Mat.sqt'
  vn.coef.train.bw_fM.e75 <<- 'train.coef.BW_frac_Mat.e75'
  vn.coef.train.bw_fM.sqd <<- 'train.coef.BW_frac_Mat.sqd'
  vn.coef.train.bw_fM.cbd <<- 'train.coef.BW_frac_Mat.cbd'
  vn.coef.train.bw_fM.log <<- 'train.coef.BW_frac_Mat.log'
  
  
  vn.coef.train.ADG <<- 'train.coef.adg_kg_day'
  vn.coef.train.ADG.e25 <<- 'train.coef.adg_kg_day.e25'
  vn.coef.train.ADG.sqt <<- 'train.coef.adg_kg_day.sqt'
  vn.coef.train.ADG.e75 <<- 'train.coef.adg_kg_day.e75'
  vn.coef.train.ADG.sqd <<- 'train.coef.adg_kg_day.sqd'
  vn.coef.train.ADG.cbd <<- 'train.coef.adg_kg_day.cbd'
  vn.coef.train.ADG.log <<- 'train.coef.adg_kg_day.log'
  
  vn.coef.train.MY <<- 'train.coef.milk_kg_day'  
  vn.coef.train.MY.e25 <<- 'train.coef.milk_kg_day.e25'
  vn.coef.train.MY.sqt <<- 'train.coef.milk_kg_day.sqt'
  vn.coef.train.MY.e75 <<- 'train.coef.milk_kg_day.e75'
  vn.coef.train.MY.sqd <<- 'train.coef.milk_kg_day.sqd'
  vn.coef.train.MY.cbd <<- 'train.coef.milk_kg_day.cbd'
  vn.coef.train.MY.log <<- 'train.coef.milk_kg_day.log'
  
  vn.coef.train.GES <<- 'train.coef.is_gestating'  
  vn.coef.train.GES.e25 <<- 'train.coef.is_gestating.e25'
  vn.coef.train.GES.sqt <<- 'train.coef.is_gestating.sqt'
  vn.coef.train.GES.e75 <<- 'train.coef.is_gestating.e75'
  vn.coef.train.GES.sqd <<- 'train.coef.is_gestating.sqd'
  vn.coef.train.GES.cbd <<- 'train.coef.is_gestating.cbd'
  vn.coef.train.GES.log <<- 'train.coef.is_gestating.log'
  
  vn.coef.train.NDF <<- 'train.coef.NDF'
  vn.coef.train.NDF.e25 <<- 'train.coef.NDF.e25'
  vn.coef.train.NDF.sqt <<- 'train.coef.NDF.sqt'
  vn.coef.train.NDF.e75 <<- 'train.coef.NDF.e75'
  vn.coef.train.NDF.sqd <<- 'train.coef.NDF.sqd'
  vn.coef.train.NDF.cbd <<- 'train.coef.NDF.cbd'
  vn.coef.train.NDF.log <<- 'train.coef.NDF.log'
  
  vn.coef.train.ADF <<- 'train.coef.ADF'
  vn.coef.train.ADF.e25 <<- 'train.coef.ADF.e25'
  vn.coef.train.ADF.sqt <<- 'train.coef.ADF.sqt'
  vn.coef.train.ADF.e75 <<- 'train.coef.ADF.e75'
  vn.coef.train.ADF.sqd <<- 'train.coef.ADF.sqd'
  vn.coef.train.ADF.cbd <<- 'train.coef.ADF.cbd'
  vn.coef.train.ADF.log <<- 'train.coef.ADF.log'
  
  vn.coef.train.CP <<- 'train.coef.CP'
  vn.coef.train.CP.e25 <<- 'train.coef.CP_nutrition.e25'
  vn.coef.train.CP.sqt <<- 'train.coef.CP_nutrition.sqt'
  vn.coef.train.CP.e75 <<- 'train.coef.CP_nutrition.e75'
  vn.coef.train.CP.sqd <<- 'train.coef.CP_nutrition.sqd'
  vn.coef.train.CP.cbd <<- 'train.coef.CP_nutrition.cbd'
  vn.coef.train.CP.log <<- 'train.coef.CP_nutrition.log'
  
  vn.coef.train.EE <<- 'train.coef.EE'
  vn.coef.train.EE.e25 <<- 'train.coef.EE_nutrition.e25'
  vn.coef.train.EE.sqt <<- 'train.coef.EE_nutrition.sqt'
  vn.coef.train.EE.e75 <<- 'train.coef.EE_nutrition.e75'
  vn.coef.train.EE.sqd <<- 'train.coef.EE_nutrition.sqd'
  vn.coef.train.EE.cbd <<- 'train.coef.EE_nutrition.cbd'
  vn.coef.train.EE.log <<- 'train.coef.EE_nutrition.log'
  
  vn.coef.train.Ash <<- 'train.coef.Ash'
  vn.coef.train.Ash.e25 <<- 'train.coef.Ash_nutrition.e25'
  vn.coef.train.Ash.sqt <<- 'train.coef.Ash_nutrition.sqt'
  vn.coef.train.Ash.e75 <<- 'train.coef.Ash_nutrition.e75'
  vn.coef.train.Ash.sqd <<- 'train.coef.Ash_nutrition.sqd'
  vn.coef.train.Ash.cbd <<- 'train.coef.Ash_nutrition.cbd'
  vn.coef.train.Ash.log <<- 'train.coef.Ash_nutrition.log'
  
  vn.coef.train.NDF_Dig <<- 'train.coef.NDF_digest'
  vn.coef.train.NDF_Dig.e25 <<- 'train.coef.NDF_digest.e25'
  vn.coef.train.NDF_Dig.sqt <<- 'train.coef.NDF_digest.sqt'
  vn.coef.train.NDF_Dig.e75 <<- 'train.coef.NDF_digest.e75'
  vn.coef.train.NDF_Dig.sqd <<- 'train.coef.NDF_digest.sqd'
  vn.coef.train.NDF_Dig.cbd <<- 'train.coef.NDF_digest.cbd'
  vn.coef.train.NDF_Dig.log <<- 'train.coef.NDF_digest.log'
  
  
  vn.coef.train.ADL <<- 'train.coef.ADL'
  vn.coef.train.ADL.e25 <<- 'train.coef.ADL_nutrition.e25'
  vn.coef.train.ADL.sqt <<- 'train.coef.ADL_nutrition.sqt'
  vn.coef.train.ADL.e75 <<- 'train.coef.ADL_nutrition.e75'
  vn.coef.train.ADL.sqd <<- 'train.coef.ADL_nutrition.sqd'
  vn.coef.train.ADL.cbd <<- 'train.coef.ADL_nutrition.cbd'
  vn.coef.train.ADL.log <<- 'train.coef.ADL_nutrition.log'
  
  vn.coef.train.DM_Dig <<- 'train.coef.DM_digest'
  vn.coef.train.DM_Dig.e25 <<- 'train.coef.DM_digest.e25'
  vn.coef.train.DM_Dig.sqt <<- 'train.coef.DM_digest.sqt'
  vn.coef.train.DM_Dig.e75 <<- 'train.coef.DM_digest.e75'
  vn.coef.train.DM_Dig.sqd <<- 'train.coef.DM_digest.sqd'
  vn.coef.train.DM_Dig.cbd <<- 'train.coef.DM_digest.cbd'
  vn.coef.train.DM_Dig.log <<- 'train.coef.DM_digest.log'
  
  vn.coef.train.OM_Dig <<- 'train.coef.OM_digest'
  vn.coef.train.OM_Dig.e25 <<- 'train.coef.OM_digest.e25'
  vn.coef.train.OM_Dig.sqt <<- 'train.coef.OM_digest.sqt'
  vn.coef.train.OM_Dig.e75 <<- 'train.coef.OM_digest.e75'
  vn.coef.train.OM_Dig.sqd <<- 'train.coef.OM_digest.sqd'
  vn.coef.train.OM_Dig.cbd <<- 'train.coef.OM_digest.cbd'
  vn.coef.train.OM_Dig.log <<- 'train.coef.OM_digest.log'
  
  vn.coef.train.DM <<- 'train.coef.DM'
  vn.coef.train.DM.e25 <<- 'train.coef.DM.e25'
  vn.coef.train.DM.sqt <<- 'train.coef.DM.sqt'
  vn.coef.train.DM.e75 <<- 'train.coef.DM.e75'
  vn.coef.train.DM.sqd <<- 'train.coef.DM.sqd'
  vn.coef.train.DM.cbd <<- 'train.coef.DM.cbd'
  vn.coef.train.DM.log <<- 'train.coef.DM.log'
}


# Fold conditioning
vn.train.t.IDS  <<- 'train.t.IDs' 
vn.train.t.IDS.length   <<- 'train.t.IDs.length' 

vn.test.t.IDS <<- 'test.t.IDs' 
vn.test.t.IDS.length <<- 'test.t.IDs.length'

vn.t.IDS.CCs <<- 't.ID.CCs'
vn.t.IDS.CCs.remaining <<- 't.IDS.CCs.remaining'


vn.total.experimental.units <<- 'total.exp.units'

vn.all.data <<- "all.data"
vn.r.cond <<- 'r.cond'


# Predicted/observed data
vn.ws.observed <<- "ws.Observed"
vn.ws.predicted <<- "ws.Predicted"
vn.ws.predicted.base <<- "ws.Predicted.base"
vn.ws.residuals <<- "ws.Residuals"
vn.ws.rms.residuals <<- "ws.rms.Residuals"



