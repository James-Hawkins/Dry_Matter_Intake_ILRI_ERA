

# source( str_c(modules.dir ,'formulae.R')  )



if (FALSE){ 
  

  # SELECT WHICH SAMPLE YOU ARE WORKING WITH
  # Cattle

  current.ds.ids <- ue.ids.bv.Bind.castr.male 
  current.ds.ids <- ue.ids.bv.Bind.non.castr.male 
  
  current.ds.ids <- ue.ids.bv.Btau.castr.male 
  current.ds.ids <- ue.ids.bv.Btau.non.castr.male 

  current.ds.ids <- ue.ids.bv.Bind.lact.female 
  current.ds.ids <- ue.ids.bv.Bind.non.lact.female 
  
  current.ds.ids <- ue.ids.bv.Btau.lact.female 
  current.ds.ids <- ue.ids.bv.Btau.non.lact.female 

{

nrow(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , ] ) 


 
# NDF
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'NDF_nutrition'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# ADF
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'ADF_nutrition'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# CP
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'CP_nutrition'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# Ash
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'Ash_nutrition'])) / nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ]))  

# EE
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'EE_nutrition'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# ADL
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'ADL_nutrition'])) / nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ]))  

# NDF digestibility
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'NDF_digest'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# OM digestibility
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'OM_digest'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 

# DM digestibility
sum(!is.na(d.reg.in[d.reg.in$ue.id %in% current.ds.ids , 'DM_digest'])) /  nrow((d.reg.in[d.reg.in$ue.id %in% current.ds.ids & !is.na(d.reg.in$breed.type), ])) 





} # Quantify fraction complete cases per variable



# all predictor variables to choose from
all.x.vars


x.vars.reg  <- c(
     
  
  "is.extensive"
  
  # TIER 1 - Animal only 
   , "bw_kg"   
     ,  "adg_kg_day"  
   #  , "adg_kg_day.sqd"
   #  ,   "Met_bw_kg"
   #  ,   "BW_frac_Mat"
  
  # If female -- milk yield
  # ,"milk_prod_kg_d" 
  
  
  # TIER 2 - Diet chemical comp.
   , "NDF_nutrition" 
    , "ADF_nutrition" 
      ,"CP_nutrition"  
     ,"EE_nutrition"  
    ,"Ash_nutrition" 
    , "ADL_nutrition" 
  
  
  # TIER 3 - Advanced diet chemical comp. + digestibilities

  # Digestibility values
  #  ,"NDF_digest"  
  #  ,"OM_digest" 
  # ,"DM_digest"
  
  
  # Transformations of main DCC variables
  #  , "NDF_nutrition.e25" 
  #     , "NDF_nutrition.sqt" 
  #  , "NDF_nutrition.e75" 
  #   , "NDF_nutrition.sqd" 
  #  , "NDF_nutrition.cbd" 
  #    , "NDF_nutrition.log" 
  
  # , "CP_nutrition.e25" 
  #   , "CP_nutrition.sqt" 
  #   , "CP_nutrition.e75" 
  #  , "CP_nutrition.sqd" 
  #  , "CP_nutrition.cbd" 
  #   , "CP_nutrition.log" 
  
  #    , "ADF_nutrition.e25" 
  #   , "ADF_nutrition.sqt" 
  #   , "ADF_nutrition.e75" 
  #   , "ADF_nutrition.sqd" 
  #   , "ADF_nutrition.cbd" 
  #  , "ADF_nutrition.log" 
  
  #   , "EE_nutrition.e25" 
  #   , "EE_nutrition.sqt" 
  #    , "EE_nutrition.e75" 
  #    , "EE_nutrition.sqd" 
  #   , "EE_nutrition.cbd" 
  #   , "EE_nutrition.log" 
  
  #  , "Ash_nutrition.e25" 
  #   , "Ash_nutrition.sqt" 
  #   , "Ash_nutrition.e75" 
  #   , "Ash_nutrition.sqd" 
  #   , "Ash_nutrition.cbd" 
  #   , "Ash_nutrition.log" 
  
  #  , "ADL_nutrition.e25" 
  #  , "ADL_nutrition.sqt" 
  #  , "ADL_nutrition.e75" 
  #   , "ADL_nutrition.sqd" 
  # , "ADL_nutrition.cbd" 
  #  , "ADL_nutrition.log" 
  

   )
   
   

{
for (x in x.vars.reg   ){
     
     if (x == x.vars.reg[1]) { formula <- paste(    "feed_intake_kg_d  ~ ", x.vars.reg[1]) ; next}
     
     # x <- x.vars[2]
     
  formula <- paste( formula  , ' + ' ,x )
  
  if ( which(x == x.vars.reg) == length(x.vars.reg)){ 
    
    formula.me <- paste( formula , '+ ( 1 | ue.id)') 
    formula <- as.formula(  formula )
    formula.me <- as.formula(  formula.me )
    
    }
     
} 
   
    
    
# Generate dataframes for regression and for variance inflation factor (only Xs/predictors)
reg.data <-  d.reg.in[ d.reg.in$ue.id %in% current.ds.ids    , c('feed_intake_kg_d' ,  x.vars.reg ) ]
reg.data.me <-  d.reg.in[ d.reg.in$ue.id %in% current.ds.ids    , c('feed_intake_kg_d' ,  x.vars.reg , 'ue.id' ) ]
pred.data <-  reg.data[  -( which( colnames(reg.data) == 'feed_intake_kg_d') )  ]


} # Generate formula/data


# Report variance inflation factor on predictor variables
usdm::vif(       pred.data ) 


# GRADIENT BOOSTED REGRESSION
{
  
  
scope.gbr <- glmboost( 

formula

, data =  reg.data 
#, family = Gaussian() 
, control = boost_control(mstop = 5000 , nu = 0.15)
, center = FALSE
)


varimp(scope.gbr)  #Variable importance - this shows how much MSE is reduced by inclusion of the variable


{
coef( scope.gbr) # Coefficients  - not relevant


summary(scope.gbr) # Summarize all results


AIC( scope.gbr , method = "corrected")  # Get AIC value - for comparing models

} # Irrelevant stuff

# Order variables according to importance
names <-  as.vector(   names(varimp(scope.gbr))  )

var.imps <- as.numeric(  varimp(scope.gbr )  )
var.imps.ordered <- sort(var.imps, decreasing = TRUE)

names[which( var.imps == var.imps.ordered[1] ) ]
names[which( var.imps == var.imps.ordered[2] ) ]
names[which( var.imps == var.imps.ordered[3] ) ]
names[which( var.imps == var.imps.ordered[4] ) ]
names[which( var.imps == var.imps.ordered[5] ) ]
names[which( var.imps == var.imps.ordered[6] ) ]
names[which( var.imps == var.imps.ordered[7] ) ]
names[which( var.imps == var.imps.ordered[8] ) ]
    
    
}
  
# MIXED EFFECTS
{
  
scope.me <- lmer(  

formula.me 

, data = reg.data.me 

)



summary(  scope.me)

}
    
    
# Model comparisons
AIC( scope.gbr)
AIC( scope.me)
    

  

} # Formula initialisations


# ~ ------ ~ FORMULA DECLARATIONS

{
  
  

{
  

  # Bos indicus
  # MALE -  Castrated
  GBR.mod.1.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~ bw_kg.log + is.extensive   )
  GBR.mod.2.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~  bw_kg   + adg_kg_day  +  adg_kg_day.log  + is.extensive )
  GBR.mod.3.bv.Bind.castr.male <- as.formula(  feed_intake_kg_d  ~  bw_kg   + adg_kg_day  +  adg_kg_day.log  + BW_frac_Mat  + is.extensive )
  
  GBR.mod.4.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd +  CP_nutrition + is.extensive)
  GBR.mod.5.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  Ash_nutrition  + is.extensive )
  GBR.mod.6.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  NDF_nutrition + is.extensive)
  
  GBR.mod.7.bv.Bind.castr.male <- as.formula(  feed_intake_kg_d  ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd +   Ash_nutrition.cbd  + is.extensive )
  GBR.mod.8.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~ bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  NDF_nutrition.cbd + is.extensive)
  GBR.mod.9.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +   CP_nutrition.cbd + is.extensive)
  
  # MALE -  Non-castrated
  GBR.mod.1.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~ bw_kg.log    + is.extensive )
  GBR.mod.2.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~  bw_kg   + adg_kg_day  +  adg_kg_day.log  + is.extensive)
  GBR.mod.3.bv.Bind.non.castr.male <- as.formula(  feed_intake_kg_d  ~  bw_kg   + adg_kg_day  +  adg_kg_day.sqd  + BW_frac_Mat  + is.extensive )
  
  GBR.mod.4.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day.log  +  adg_kg_day.log  + is.extensive )
  GBR.mod.5.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd    + is.extensive )
  GBR.mod.6.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd   + is.extensive)
  
  GBR.mod.7.bv.Bind.non.castr.male <- as.formula(  feed_intake_kg_d  ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd +   Ash_nutrition.cbd  + is.extensive )
  GBR.mod.8.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~ bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  NDF_nutrition.cbd  + is.extensive)
  GBR.mod.9.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +   CP_nutrition.cbd + is.extensive)
  
  
  
  # FEMALE - lactating
  GBR.mod.1.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat+ milk_prod_kg_d.log    + is.extensive)
  GBR.mod.2.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat + Met_bw_kg.log + adg_kg_day  + milk_prod_kg_d  + is.extensive)
  GBR.mod.3.bv.Bind.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat + Met_bw_kg + adg_kg_day  + milk_prod_kg_d  + adg_kg_day.log + is.extensive )
  
  GBR.mod.4.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day +   milk_prod_kg_d  + is.extensive + CP_nutrition )
  GBR.mod.5.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day  +  milk_prod_kg_d  + is.extensive + NDF_nutrition)
  GBR.mod.6.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day +    milk_prod_kg_d  + is.extensive + Ash_nutrition)
  
  GBR.mod.7.bv.Bind.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat +  adg_kg_day + Ash_nutrition.cbd  + milk_prod_kg_d + is.extensive)
  GBR.mod.8.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + EE_nutrition.cbd  + milk_prod_kg_d + is.extensive)
  GBR.mod.9.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + NDF_nutrition.cbd +  milk_prod_kg_d  + is.extensive)
  
  # FEMALE - non - lactating
  GBR.mod.1.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat.log + is.extensive )
  GBR.mod.2.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat.log + Met_bw_kg + adg_kg_day  + is.extensive )
  GBR.mod.3.bv.Bind.non.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat + Met_bw_kg + adg_kg_day + adg_kg_day.log   + is.extensive) 
  
  GBR.mod.4.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  NDF_nutrition + is.extensive)
  GBR.mod.5.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  CP_nutrition  + is.extensive)
  GBR.mod.6.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  CP_nutrition.e25 + is.extensive)
  
  GBR.mod.7.bv.Bind.non.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat +  adg_kg_day + OM_digest  + is.extensive)
  GBR.mod.8.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + NDF_nutrition.cbd + is.extensive )
  GBR.mod.9.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + CP_nutrition.e25  + is.extensive)
  
  
  # Crossbreds
  # MALE - castrrated
  GBR.mod.1.bv.Btau.castr.male <- GBR.mod.1.bv.Bind.castr.male
  GBR.mod.2.bv.Btau.castr.male <- GBR.mod.2.bv.Bind.castr.male
  GBR.mod.3.bv.Btau.castr.male <- GBR.mod.3.bv.Bind.castr.male
  
  GBR.mod.4.bv.Btau.castr.male <- GBR.mod.4.bv.Bind.castr.male
  GBR.mod.5.bv.Btau.castr.male <- GBR.mod.5.bv.Bind.castr.male
  GBR.mod.6.bv.Btau.castr.male <- GBR.mod.6.bv.Bind.castr.male
  
  GBR.mod.7.bv.Btau.castr.male <- GBR.mod.7.bv.Bind.castr.male
  GBR.mod.8.bv.Btau.castr.male <- GBR.mod.8.bv.Bind.castr.male
  GBR.mod.9.bv.Btau.castr.male <- GBR.mod.9.bv.Bind.castr.male
  
  # MALE - non castrrated
  GBR.mod.1.bv.Btau.non.castr.male <- GBR.mod.1.bv.Bind.non.castr.male
  GBR.mod.2.bv.Btau.non.castr.male <- GBR.mod.2.bv.Bind.non.castr.male
  GBR.mod.3.bv.Btau.non.castr.male <- GBR.mod.3.bv.Bind.non.castr.male
  
  GBR.mod.4.bv.Btau.non.castr.male <- GBR.mod.4.bv.Bind.non.castr.male
  GBR.mod.5.bv.Btau.non.castr.male <- GBR.mod.5.bv.Bind.non.castr.male
  GBR.mod.6.bv.Btau.non.castr.male <- GBR.mod.6.bv.Bind.non.castr.male
  
  GBR.mod.7.bv.Btau.non.castr.male <- GBR.mod.7.bv.Bind.non.castr.male
  GBR.mod.8.bv.Btau.non.castr.male <- GBR.mod.8.bv.Bind.non.castr.male
  GBR.mod.9.bv.Btau.non.castr.male <- GBR.mod.9.bv.Bind.non.castr.male
  
  
  # FEMALE - lactating
  GBR.mod.1.bv.Btau.lact.female <- GBR.mod.1.bv.Bind.lact.female
  GBR.mod.2.bv.Btau.lact.female <- GBR.mod.2.bv.Bind.lact.female
  GBR.mod.3.bv.Btau.lact.female <- GBR.mod.3.bv.Bind.lact.female
  
  GBR.mod.4.bv.Btau.lact.female <- GBR.mod.4.bv.Bind.lact.female
  GBR.mod.5.bv.Btau.lact.female <- GBR.mod.5.bv.Bind.lact.female
  GBR.mod.6.bv.Btau.lact.female <- GBR.mod.6.bv.Bind.lact.female
  
  GBR.mod.7.bv.Btau.lact.female <- GBR.mod.7.bv.Bind.lact.female
  GBR.mod.8.bv.Btau.lact.female <- GBR.mod.8.bv.Bind.lact.female
  GBR.mod.9.bv.Btau.lact.female <- GBR.mod.9.bv.Bind.lact.female
  
  # FEMALE - non -lactating
  GBR.mod.1.bv.Btau.non.lact.female <- GBR.mod.1.bv.Bind.non.lact.female
  GBR.mod.2.bv.Btau.non.lact.female <- GBR.mod.2.bv.Bind.non.lact.female
  GBR.mod.3.bv.Btau.non.lact.female <- GBR.mod.3.bv.Bind.non.lact.female
  
  GBR.mod.4.bv.Btau.non.lact.female <- GBR.mod.4.bv.Bind.non.lact.female
  GBR.mod.5.bv.Btau.non.lact.female <- GBR.mod.5.bv.Bind.non.lact.female
  GBR.mod.6.bv.Btau.non.lact.female <- GBR.mod.6.bv.Bind.non.lact.female
  
  GBR.mod.7.bv.Btau.non.lact.female <- GBR.mod.7.bv.Bind.non.lact.female
  GBR.mod.8.bv.Btau.non.lact.female <- GBR.mod.8.bv.Bind.non.lact.female
  GBR.mod.9.bv.Btau.non.lact.female <- GBR.mod.9.bv.Bind.non.lact.female
  
  
  }  # GRADIENT BOOSTING
  
{
    
    
    # Bos indicus
    # MALE -  Castrated
    ME.mod.1.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~ bw_kg.log  + is.extensive )
    ME.mod.2.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~  bw_kg.log   + adg_kg_day  +  adg_kg_day.sqd + is.extensive)
    ME.mod.3.bv.Bind.castr.male <- as.formula(  feed_intake_kg_d  ~  bw_kg.log   + adg_kg_day  +  adg_kg_day.sqd  + BW_frac_Mat  + is.extensive)
    
    ME.mod.4.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg.log  + adg_kg_day  +  adg_kg_day.sqd   + is.extensive)
    ME.mod.5.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg.log  + adg_kg_day  +  adg_kg_day.sqd  + is.extensive )
    ME.mod.6.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd  + is.extensive )
    
    ME.mod.7.bv.Bind.castr.male <- as.formula(  feed_intake_kg_d  ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd +   Ash_nutrition.cbd  + is.extensive )
    ME.mod.8.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~ bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  NDF_nutrition.cbd + is.extensive)
    ME.mod.9.bv.Bind.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +   CP_nutrition.cbd + is.extensive)
    
    # MALE -  Non-castrated
    ME.mod.1.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~ bw_kg  + is.extensive )
    ME.mod.2.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~  bw_kg   + adg_kg_day  +  adg_kg_day.sqd + is.extensive)
    ME.mod.3.bv.Bind.non.castr.male <- as.formula(  feed_intake_kg_d  ~  bw_kg   + adg_kg_day  +  adg_kg_day.sqd  + BW_frac_Mat  + is.extensive)
    
    ME.mod.4.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd  + is.extensive)
    ME.mod.5.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd   + is.extensive  )
    ME.mod.6.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd  + is.extensive )
    
    ME.mod.7.bv.Bind.non.castr.male <- as.formula(  feed_intake_kg_d  ~   bw_kg  + adg_kg_day  +  adg_kg_day.sqd +   Ash_nutrition.cbd + is.extensive  )
    ME.mod.8.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~ bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +  NDF_nutrition.cbd + is.extensive)
    ME.mod.9.bv.Bind.non.castr.male <- as.formula(   feed_intake_kg_d  ~  bw_kg  + adg_kg_day  +  adg_kg_day.sqd  +   CP_nutrition.cbd+ is.extensive)
    
    
    
    # FEMALE - lactating
    ME.mod.1.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat+ milk_prod_kg_d + is.extensive )
    ME.mod.2.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat + Met_bw_kg + adg_kg_day  + milk_prod_kg_d  + is.extensive)
    ME.mod.3.bv.Bind.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat + Met_bw_kg + adg_kg_day  + milk_prod_kg_d  + adg_kg_day.sqd + is.extensive)
    
    ME.mod.4.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + is.extensive + milk_prod_kg_d  + NDF_nutrition )  
    ME.mod.5.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day + is.extensive + milk_prod_kg_d  + CP_nutrition)
    ME.mod.6.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day + is.extensive + milk_prod_kg_d  + Ash_nutrition )
    
    ME.mod.7.bv.Bind.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat +  adg_kg_day + Ash_nutrition.cbd  + milk_prod_kg_d + is.extensive)
    ME.mod.8.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + EE_nutrition.cbd  + milk_prod_kg_d + is.extensive)
    ME.mod.9.bv.Bind.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + NDF_nutrition.cbd +  milk_prod_kg_d + is.extensive)
    
    # FEMALE - non - lactating
    ME.mod.1.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat  + is.extensive)
    ME.mod.2.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~ BW_frac_Mat + Met_bw_kg + adg_kg_day  + is.extensive  )
    ME.mod.3.bv.Bind.non.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat + Met_bw_kg + adg_kg_day  +  adg_kg_day.sqd + is.extensive)
    
    ME.mod.4.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + is.extensive)
    ME.mod.5.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day  + is.extensive )
    ME.mod.6.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d ~  BW_frac_Mat +  adg_kg_day + is.extensive)
    
    ME.mod.7.bv.Bind.non.lact.female <- as.formula(  feed_intake_kg_d  ~  BW_frac_Mat +  adg_kg_day + Ash_nutrition.cbd + is.extensive )
    ME.mod.8.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + EE_nutrition.cbd  + is.extensive)
    ME.mod.9.bv.Bind.non.lact.female <- as.formula(   feed_intake_kg_d  ~ BW_frac_Mat +  adg_kg_day + NDF_nutrition.cbd + is.extensive)
    
    
    # Crossbreds
    # MALE - castrrated
    ME.mod.1.bv.Btau.castr.male <- ME.mod.1.bv.Bind.castr.male
    ME.mod.2.bv.Btau.castr.male <- ME.mod.2.bv.Bind.castr.male
    ME.mod.3.bv.Btau.castr.male <- ME.mod.3.bv.Bind.castr.male
    
    ME.mod.4.bv.Btau.castr.male <- ME.mod.4.bv.Bind.castr.male
    ME.mod.5.bv.Btau.castr.male <- ME.mod.5.bv.Bind.castr.male
    ME.mod.6.bv.Btau.castr.male <- ME.mod.6.bv.Bind.castr.male
    
    ME.mod.7.bv.Btau.castr.male <- ME.mod.7.bv.Bind.castr.male
    ME.mod.8.bv.Btau.castr.male <- ME.mod.8.bv.Bind.castr.male
    ME.mod.9.bv.Btau.castr.male <- ME.mod.9.bv.Bind.castr.male
    
    # MALE - non-castrrated
    ME.mod.1.bv.Btau.non.castr.male <- ME.mod.1.bv.Bind.non.castr.male
    ME.mod.2.bv.Btau.non.castr.male <- ME.mod.2.bv.Bind.non.castr.male
    ME.mod.3.bv.Btau.non.castr.male <- ME.mod.3.bv.Bind.non.castr.male
    
    ME.mod.4.bv.Btau.non.castr.male <- ME.mod.4.bv.Bind.non.castr.male
    ME.mod.5.bv.Btau.non.castr.male <- ME.mod.5.bv.Bind.non.castr.male
    ME.mod.6.bv.Btau.non.castr.male <- ME.mod.6.bv.Bind.non.castr.male
    
    ME.mod.7.bv.Btau.non.castr.male <- ME.mod.7.bv.Bind.non.castr.male
    ME.mod.8.bv.Btau.non.castr.male <- ME.mod.8.bv.Bind.non.castr.male
    ME.mod.9.bv.Btau.non.castr.male <- ME.mod.9.bv.Bind.non.castr.male
    
    
    
    # FEMALE - lactating
    ME.mod.1.bv.Btau.lact.female <- ME.mod.1.bv.Bind.lact.female
    ME.mod.2.bv.Btau.lact.female <- ME.mod.2.bv.Bind.lact.female
    ME.mod.3.bv.Btau.lact.female <- ME.mod.3.bv.Bind.lact.female
    
    ME.mod.4.bv.Btau.lact.female <- ME.mod.4.bv.Bind.lact.female
    ME.mod.5.bv.Btau.lact.female <- ME.mod.5.bv.Bind.lact.female
    ME.mod.6.bv.Btau.lact.female <- ME.mod.6.bv.Bind.lact.female
    
    ME.mod.7.bv.Btau.lact.female <- ME.mod.7.bv.Bind.lact.female
    ME.mod.8.bv.Btau.lact.female <- ME.mod.8.bv.Bind.lact.female
    ME.mod.9.bv.Btau.lact.female <- ME.mod.9.bv.Bind.lact.female
    
    # FEMALE - non -lactating
    ME.mod.1.bv.Btau.non.lact.female <- ME.mod.1.bv.Bind.non.lact.female
    ME.mod.2.bv.Btau.non.lact.female <- ME.mod.2.bv.Bind.non.lact.female
    ME.mod.3.bv.Btau.non.lact.female <- ME.mod.3.bv.Bind.non.lact.female
    
    ME.mod.4.bv.Btau.non.lact.female <- ME.mod.4.bv.Bind.non.lact.female
    ME.mod.5.bv.Btau.non.lact.female <- ME.mod.5.bv.Bind.non.lact.female
    ME.mod.6.bv.Btau.non.lact.female <- ME.mod.6.bv.Bind.non.lact.female
    
    ME.mod.7.bv.Btau.non.lact.female <- ME.mod.7.bv.Bind.non.lact.female
    ME.mod.8.bv.Btau.non.lact.female <- ME.mod.8.bv.Bind.non.lact.female
    ME.mod.9.bv.Btau.non.lact.female <- ME.mod.9.bv.Bind.non.lact.female
    
    
  }  # MIXED EFFECTS
  

  
  
} # BOVINES

{

# LOW NDF
# MALE
mod.1.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d ~  bw_kg  + adg_kg_day  )
mod.2.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d ~  bw_kg + adg_kg_day   )
mod.3.sp.lo.ndf.male <- as.formula(  feed_intake_kg_d  ~  bw_kg + adg_kg_day    )

mod.4.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d  ~ bw_kg +  adg_kg_day +  ADF_nutrition + NDF_nutrition  )
mod.5.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d ~  bw_kg +  adg_kg_day + CP_nutrition +  ADF_nutrition )
mod.6.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d ~  bw_kg +  adg_kg_day + NDF_nutrition + CP_nutrition )

mod.7.sp.lo.ndf.male <- as.formula(  feed_intake_kg_d  ~  bw_kg +  adg_kg_day  +  adg_kg_day+ ADF_nutrition + Ash_nutrition  )
mod.8.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d  ~ bw_kg +  adg_kg_day  +  adg_kg_day + ADF_nutrition  + NDF_nutrition + CP_nutrition )
mod.9.sp.lo.ndf.male <- as.formula(   feed_intake_kg_d  ~ bw_kg +  adg_kg_day +  adg_kg_day + Ash_nutrition  + CP_nutrition + ADF_nutrition  + NDF_nutrition)

# FEMALE
mod.1.sp.lo.ndf.female <-   mod.1.sp.lo.ndf.male
mod.2.sp.lo.ndf.female <- mod.2.sp.lo.ndf.male
mod.3.sp.lo.ndf.female <-  mod.3.sp.lo.ndf.male

mod.4.sp.lo.ndf.female <-  mod.4.sp.lo.ndf.male
mod.5.sp.lo.ndf.female <-  mod.5.sp.lo.ndf.male
mod.6.sp.lo.ndf.female <-  mod.6.sp.lo.ndf.male

mod.7.sp.lo.ndf.female <-  mod.7.sp.lo.ndf.male
mod.8.sp.lo.ndf.female <-  mod.8.sp.lo.ndf.male
mod.9.sp.lo.ndf.female <-  mod.9.sp.lo.ndf.male


# High NDF
# MALE
mod.1.sp.hi.ndf.male <-   mod.1.sp.lo.ndf.male
mod.2.sp.hi.ndf.male <- mod.2.sp.lo.ndf.male
mod.3.sp.hi.ndf.male <-  mod.3.sp.lo.ndf.male

mod.4.sp.hi.ndf.male <-  mod.4.sp.lo.ndf.male
mod.5.sp.hi.ndf.male <-  mod.5.sp.lo.ndf.male
mod.6.sp.hi.ndf.male <-  mod.6.sp.lo.ndf.male

mod.7.sp.hi.ndf.male <-  mod.7.sp.lo.ndf.male
mod.8.sp.hi.ndf.male <-  mod.8.sp.lo.ndf.male
mod.9.sp.hi.ndf.male <-  mod.9.sp.lo.ndf.male


# FEMALE
mod.1.sp.hi.ndf.female <-   mod.1.sp.lo.ndf.male
mod.2.sp.hi.ndf.female <- mod.2.sp.lo.ndf.male
mod.3.sp.hi.ndf.female <-  mod.3.sp.lo.ndf.male

mod.4.sp.hi.ndf.female <-  mod.4.sp.lo.ndf.male
mod.5.sp.hi.ndf.female <-  mod.5.sp.lo.ndf.male
mod.6.sp.hi.ndf.female <-  mod.6.sp.lo.ndf.male

mod.7.sp.hi.ndf.female <-  mod.7.sp.lo.ndf.male
mod.8.sp.hi.ndf.female <-  mod.8.sp.lo.ndf.male
mod.9.sp.hi.ndf.female <-  mod.9.sp.lo.ndf.male

} #  SHEEP

{
# Low NDF - male
mod.1.gt.lo.ndf.male <- mod.1.sp.lo.ndf.male
mod.2.gt.lo.ndf.male <- mod.2.sp.lo.ndf.male
mod.3.gt.lo.ndf.male <- mod.3.sp.lo.ndf.male
mod.4.gt.lo.ndf.male <- mod.4.sp.lo.ndf.male
mod.5.gt.lo.ndf.male <- mod.5.sp.lo.ndf.male
mod.6.gt.lo.ndf.male <- mod.6.sp.lo.ndf.male
mod.7.gt.lo.ndf.male <- mod.7.sp.lo.ndf.male
mod.8.gt.lo.ndf.male <- mod.8.sp.lo.ndf.male
mod.9.gt.lo.ndf.male <- mod.9.sp.lo.ndf.male


# Low NDF - female
mod.1.gt.lo.ndf.female <- mod.1.sp.lo.ndf.female
mod.2.gt.lo.ndf.female <- mod.2.sp.lo.ndf.female
mod.3.gt.lo.ndf.female <- mod.3.sp.lo.ndf.female
mod.4.gt.lo.ndf.female <- mod.4.sp.lo.ndf.female
mod.5.gt.lo.ndf.female <- mod.5.sp.lo.ndf.female
mod.6.gt.lo.ndf.female <- mod.6.sp.lo.ndf.female
mod.7.gt.lo.ndf.female <- mod.7.sp.lo.ndf.female
mod.8.gt.lo.ndf.female <- mod.8.sp.lo.ndf.female
mod.9.gt.lo.ndf.female <- mod.9.sp.lo.ndf.female



# hiw NDF - male
mod.1.gt.hi.ndf.male <- mod.1.sp.hi.ndf.male
mod.2.gt.hi.ndf.male <- mod.2.sp.hi.ndf.male
mod.3.gt.hi.ndf.male <- mod.3.sp.hi.ndf.male
mod.4.gt.hi.ndf.male <- mod.4.sp.hi.ndf.male
mod.5.gt.hi.ndf.male <- mod.5.sp.hi.ndf.male
mod.6.gt.hi.ndf.male <- mod.6.sp.hi.ndf.male
mod.7.gt.hi.ndf.male <- mod.7.sp.hi.ndf.male
mod.8.gt.hi.ndf.male <- mod.8.sp.hi.ndf.male
mod.9.gt.hi.ndf.male <- mod.9.sp.hi.ndf.male


# high NDF - female
mod.1.gt.hi.ndf.female <- mod.1.sp.hi.ndf.female
mod.2.gt.hi.ndf.female <- mod.2.sp.hi.ndf.female
mod.3.gt.hi.ndf.female <- mod.3.sp.hi.ndf.female
mod.4.gt.hi.ndf.female <- mod.4.sp.hi.ndf.female
mod.5.gt.hi.ndf.female <- mod.5.sp.hi.ndf.female
mod.6.gt.hi.ndf.female <- mod.6.sp.hi.ndf.female
mod.7.gt.hi.ndf.female <- mod.7.sp.hi.ndf.female
mod.8.gt.hi.ndf.female <- mod.8.sp.hi.ndf.female
mod.9.gt.hi.ndf.female <- mod.9.sp.hi.ndf.female

} # GOATS


# ~ ------ ~ DATAFRAME INSERTIONS


{
  
{
  model.cond <- d.reg.out$mod.class == model.class.GBR
  
  #  B ind - male castrates
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 1 &    model.cond , vn.formula] <- listify(  GBR.mod.1.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 2 &    model.cond, vn.formula] <- listify( GBR.mod.2.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 3 &    model.cond, vn.formula] <- listify( GBR.mod.3.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 4 &    model.cond, vn.formula] <- listify( GBR.mod.4.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 6 &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 7 &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 8 &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Bind.castr.male )
  
  #  B ind - male non-castrates
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 1 &    model.cond , vn.formula] <- listify(  GBR.mod.1.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 2 &    model.cond, vn.formula] <- listify( GBR.mod.2.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 3 &    model.cond, vn.formula] <- listify( GBR.mod.3.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 4 &    model.cond, vn.formula] <- listify( GBR.mod.4.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 6 &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 7 &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 8 &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Bind.non.castr.male )
  
  #  B ind - lactating female
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( GBR.mod.2.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( GBR.mod.3.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( GBR.mod.4.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 6 &    model.cond , vn.formula] <- listify( GBR.mod.6.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 7 &    model.cond , vn.formula] <- listify( GBR.mod.7.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 8 &    model.cond , vn.formula] <- listify( GBR.mod.8.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Bind.lact.female )
  
  #  B ind - non-lactating female
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( GBR.mod.2.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( GBR.mod.3.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( GBR.mod.4.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 6 &    model.cond , vn.formula] <- listify( GBR.mod.6.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 7 &    model.cond , vn.formula] <- listify( GBR.mod.7.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 8 &    model.cond , vn.formula] <- listify( GBR.mod.8.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Bind.non.lact.female )
  
  
  # B tau - castrated male
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 2  &    model.cond, vn.formula] <- listify( GBR.mod.2.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 3  &    model.cond, vn.formula] <- listify( GBR.mod.3.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( GBR.mod.4.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Btau.castr.male )
  
  # Non castrated
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 2  &    model.cond, vn.formula] <- listify( GBR.mod.2.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 3  &    model.cond, vn.formula] <- listify( GBR.mod.3.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( GBR.mod.4.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Btau.non.castr.male )
  
  
  # B tau - lactating female
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( GBR.mod.2.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( GBR.mod.3.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 4  &    model.cond, vn.formula] <- listify( GBR.mod.4.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Btau.lact.female )
  
  
  # B tau - non-lactating female
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  GBR.mod.1.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( GBR.mod.2.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( GBR.mod.3.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 4  &    model.cond, vn.formula] <- listify( GBR.mod.4.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  GBR.mod.5.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( GBR.mod.6.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( GBR.mod.7.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( GBR.mod.8.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( GBR.mod.9.bv.Btau.non.lact.female )
  
  
  }  # GRADIENT BOOSTING
  
{
    model.cond <- d.reg.out$mod.class == model.class.ME
  
  #  B ind - male castrates
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 1 &    model.cond , vn.formula] <- listify(  ME.mod.1.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 2 &    model.cond, vn.formula] <- listify( ME.mod.2.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 3 &    model.cond, vn.formula] <- listify( ME.mod.3.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 4 &    model.cond, vn.formula] <- listify( ME.mod.4.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 6 &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 7 &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 8 &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Bind.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Bind.castr.male )
  
  #  B ind - male non-castrates
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 1 &    model.cond , vn.formula] <- listify(  ME.mod.1.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 2 &    model.cond, vn.formula] <- listify( ME.mod.2.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 3 &    model.cond, vn.formula] <- listify( ME.mod.3.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 4 &    model.cond, vn.formula] <- listify( ME.mod.4.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 6 &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 7 &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 8 &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Bind.non.castr.male )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Bind.non.castr.male )
  
  #  B ind - lactating female
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( ME.mod.2.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( ME.mod.3.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( ME.mod.4.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 6 &    model.cond , vn.formula] <- listify( ME.mod.6.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 7 &    model.cond , vn.formula] <- listify( ME.mod.7.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 8 &    model.cond , vn.formula] <- listify( ME.mod.8.bv.Bind.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Bind.lact.female )
  
  #  B ind - non-lactating female
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( ME.mod.2.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( ME.mod.3.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( ME.mod.4.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 6 &    model.cond , vn.formula] <- listify( ME.mod.6.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 7 &    model.cond , vn.formula] <- listify( ME.mod.7.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 8 &    model.cond , vn.formula] <- listify( ME.mod.8.bv.Bind.non.lact.female )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Bind.non.lact.female )
  
  
  # B tau - castrated male
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 2  &    model.cond, vn.formula] <- listify( ME.mod.2.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 3  &    model.cond, vn.formula] <- listify( ME.mod.3.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( ME.mod.4.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Btau.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Btau.castr.male )
  
  # Non castrated
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 2  &    model.cond, vn.formula] <- listify( ME.mod.2.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 3  &    model.cond, vn.formula] <- listify( ME.mod.3.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 4 &    model.cond , vn.formula] <- listify( ME.mod.4.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Btau.non.castr.male )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Btau.non.castr.male )
  
  
  # B tau - lactating female
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( ME.mod.2.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( ME.mod.3.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 4  &    model.cond, vn.formula] <- listify( ME.mod.4.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Btau.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Btau.lact.female )
  
  
  # B tau - non-lactating female
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 1 &    model.cond, vn.formula] <- listify(  ME.mod.1.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 2 &    model.cond , vn.formula] <- listify( ME.mod.2.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 3 &    model.cond , vn.formula] <- listify( ME.mod.3.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 4  &    model.cond, vn.formula] <- listify( ME.mod.4.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 5 &    model.cond, vn.formula] <- listify(  ME.mod.5.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 6  &    model.cond, vn.formula] <- listify( ME.mod.6.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 7  &    model.cond, vn.formula] <- listify( ME.mod.7.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 8  &    model.cond, vn.formula] <- listify( ME.mod.8.bv.Btau.non.lact.female )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female & d.reg.out$mod.form == 9 &    model.cond, vn.formula] <- listify( ME.mod.9.bv.Btau.non.lact.female )
  
  
    
  }  # MIXED EFFECTS
  
} # BOVINES



if (FALSE) {
  # Sheep low NDF male
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 1, vn.formula] <- listify(  mod.1.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 2 , vn.formula] <- listify( mod.2.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 3 , vn.formula] <- listify( mod.3.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 4 , vn.formula] <- listify( mod.4.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 5, vn.formula] <- listify(  mod.5.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 6 , vn.formula] <- listify( mod.6.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 7 , vn.formula] <- listify( mod.7.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 8 , vn.formula] <- listify( mod.8.sp.lo.ndf.male )
  d.reg.out[reg.out.cond.shp.lo.ndf.male & d.reg.out$mod.form == 9, vn.formula] <- listify( mod.9.sp.lo.ndf.male )
  
  
  # Sheep low ndf female
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 1, vn.formula] <- listify(  mod.1.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 2 , vn.formula] <- listify( mod.2.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 3 , vn.formula] <- listify( mod.3.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 4 , vn.formula] <- listify( mod.4.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 5, vn.formula] <- listify(  mod.5.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 6 , vn.formula] <- listify( mod.6.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 7 , vn.formula] <- listify( mod.7.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 8 , vn.formula] <- listify( mod.8.sp.lo.ndf.female )
  d.reg.out[reg.out.cond.shp.lo.ndf.female & d.reg.out$mod.form == 9, vn.formula] <- listify( mod.9.sp.lo.ndf.female )
  
  
  # Sheep hi ndf male
  d.reg.out[reg.out.cond.shp.hi.ndf.male & d.reg.out$mod.form == 1 , vn.formula] <- listify( mod.1.sp.hi.ndf.male )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.sp.hi.ndf.male )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.sp.hi.ndf.male  )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.sp.hi.ndf.male  )
  d.reg.out[reg.out.cond.shp.hi.ndf.male & d.reg.out$mod.form == 5 , vn.formula] <- listify( mod.5.sp.hi.ndf.male )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.sp.hi.ndf.male  )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.sp.hi.ndf.male  )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.sp.hi.ndf.male )
  d.reg.out[reg.out.cond.shp.hi.ndf.male  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.sp.hi.ndf.male )
  
  # Sheep hi ndf female
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 1 , vn.formula] <-  listify( mod.1.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 5 , vn.formula] <-  listify( mod.5.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.sp.hi.ndf.female )
  d.reg.out[reg.out.cond.shp.hi.ndf.female  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.sp.hi.ndf.female )
  
} # SHEEP

if (FALSE) {
  
  d.reg.out[ reg.out.cond.gt.lo.ndf.male & d.reg.out$mod.form == 1, vn.formula] <- listify( mod.1.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 5, vn.formula] <- listify( mod.5.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.gt.lo.ndf.male)
  d.reg.out[ reg.out.cond.gt.lo.ndf.male  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.gt.lo.ndf.male)
  
  
  d.reg.out[ reg.out.cond.gt.lo.ndf.female & d.reg.out$mod.form == 1, vn.formula] <- listify( mod.1.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 5, vn.formula] <- listify( mod.5.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.gt.lo.ndf.female )
  d.reg.out[ reg.out.cond.gt.lo.ndf.female  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.gt.lo.ndf.female )
  
  
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 1, vn.formula] <-  listify( mod.1.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 5, vn.formula] <-  listify( mod.5.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.gt.hi.ndf.male )
  d.reg.out[ reg.out.cond.gt.hi.ndf.male  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.gt.hi.ndf.male )
  
  
  d.reg.out[ reg.out.cond.gt.hi.ndf.female & d.reg.out$mod.form == 1, vn.formula] <- listify( mod.1.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 2, vn.formula] <-  listify( mod.2.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 3, vn.formula] <-  listify( mod.3.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 4, vn.formula] <-  listify( mod.4.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 5, vn.formula] <- listify( mod.5.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 6, vn.formula] <-  listify( mod.6.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 7, vn.formula] <-  listify( mod.7.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 8, vn.formula] <-  listify( mod.8.gt.hi.ndf.female )
  d.reg.out[ reg.out.cond.gt.hi.ndf.female  & d.reg.out$mod.form == 9, vn.formula] <-  listify( mod.9.gt.hi.ndf.female )
  
} # GOATS



if ( random.exp.int){ 
  for (r in 1:nrow(d.reg.out)){
    
    form <- de.listify( d.reg.out[r , vn.formula])
    
    form.with.ue.id <- listify( update(  form , . ~ . + ue.id) )
    
    d.reg.out[r , vn.formula] <- form.with.ue.id 
    
  }} # If including random intercepts, add 'ue.id' to all formulae



d.reg.out.null <- d.reg.out



