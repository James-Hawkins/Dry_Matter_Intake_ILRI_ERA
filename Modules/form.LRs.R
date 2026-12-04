



# Conditions specification

# Goats
# Breed
cnd.gt.indg <- (d.reg.in$Species == species.goat  & d.reg.in$breed.type == 1 ) 
cnd.gt.cbred <- (d.reg.in$Species == species.goat  & d.reg.in$breed.type == 2 ) 
cnd.gt.breed.all <- (d.reg.in$Species == species.goat  & d.reg.in$breed.type %in% c(1,2) & !is.na(d.reg.in$breed.type) ) 

# Low vs. high NDF
cnd.gt.hi.ndf <- (d.reg.in$Species == 'Goat' & d.reg.in$ndf.level == ndf.lev.hi & !is.na(d.reg.in$ndf.level)) 
cnd.gt.lo.ndf <- (d.reg.in$Species == 'Goat' & d.reg.in$ndf.level == ndf.lev.lo & !is.na(d.reg.in$ndf.level))
cnd.gt.ndf.all <-   !is.na(d.reg.in$Species == 'Goat'  & !is.na(d.reg.in$ndf.level)) 

# Growing vs. mature
cnd.gt.growing <- (d.reg.in$Species == 'Goat' & !d.reg.in$is.adult ) 
cnd.gt.mature <- (d.reg.in$Species == 'Goat' &  d.reg.in$is.adult) 
cnd.gt.age.all <-   (!is.na(d.reg.in$is.adult) & d.reg.in$Species == 'Goat' ) 

# Male vs. female
cnd.gt.male <- (d.reg.in$is.male  ) 
cnd.gt.female <- ( !d.reg.in$is.male  ) 
cnd.gt.sex.all <-   !is.na(d.reg.in$is.male ) 


# Sheep
# Breed
cnd.sp.indg <- (d.reg.in$Species == species.sheep  & d.reg.in$breed.type == 1) 
cnd.sp.cbred <- (d.reg.in$Species == species.sheep  & d.reg.in$breed.type == 2) 
cnd.sp.breed.all <- (d.reg.in$Species == species.sheep  & d.reg.in$breed.type %in% c(1,2) & !is.na(d.reg.in$breed.type) ) 


# Low vs. high NDF
cnd.sp.hi.ndf <- (d.reg.in$species.ndf == 'Sheep - High NDF' ) 
cnd.sp.lo.ndf <- (d.reg.in$species.ndf == 'Sheep - Low NDF' ) 
cnd.sp.ndf.all <-   !is.na(d.reg.in$species.ndf  ) 

# Growing vs. mature
cnd.sp.growing <- (!d.reg.in$is.adult & d.reg.in$Species == "Sheep" ) 
cnd.sp.mature <- ( d.reg.in$is.adult & d.reg.in$Species == "Sheep") 
cnd.sp.age.all <-   !is.na(d.reg.in$is.adult & d.reg.in$Species == "Sheep") 

# Male vs. female
# Sheep
cnd.sp.male <- (d.reg.in$is.male  & d.reg.in$Species == "Sheep" & d.reg.in$ndf.level == ndf.lev.hi ) 
cnd.sp.female <- ( !d.reg.in$is.male  & d.reg.in$Species == "Sheep" & d.reg.in$ndf.level == ndf.lev.hi ) 
cnd.sp.sex.all <-   !is.na(d.reg.in$is.male & d.reg.in$Species == "Sheep" & d.reg.in$ndf.level == ndf.lev.hi ) 



# Cattle
# Breed
cnd.bv.indg <- (d.reg.in$Species == species.cattle & d.reg.in$breed.type == 1) 
cnd.bv.cbred <- (d.reg.in$Species == species.cattle  & d.reg.in$breed.type == 2) 
cnd.bv.breed.all <- (d.reg.in$Species == species.cattle  & d.reg.in$breed.type %in% c(1,2) & !is.na(d.reg.in$breed.type) ) 


# Castrated/lactating vs. intact/non-lactating
# Males
cnd.bv.intact <-  (d.reg.in$Species == species.cattle & d.reg.in$sex == 1 & !d.reg.in$is_castrate   ) 
cnd.bv.castrate <-  (d.reg.in$Species == species.cattle & d.reg.in$sex == 1 & d.reg.in$is_castrate   ) 


# Females
cnd.bv.dry <-  (d.reg.in$Species == species.cattle & d.reg.in$sex == 2 & !d.reg.in$is_lactating   ) 
cnd.bv.lact <-  (d.reg.in$Species == species.cattle & d.reg.in$sex == 2 & d.reg.in$is_lactating  ) 



# Growing vs. mature
cnd.bv.growing <- (!d.reg.in$is.adult & d.reg.in$Species == species.cattle ) 
cnd.bv.mature <- ( d.reg.in$is.adult & d.reg.in$Species == species.cattle) 
cnd.bv.age.all <-   !is.na(d.reg.in$is.adult & d.reg.in$Species == species.cattle) 

# Male vs. female
cnd.bv.male <- (d.reg.in$is.male  & d.reg.in$Species == species.cattle & d.reg.in$ndf.level == ndf.lev.hi & !is.na(d.reg.in$ndf.level == ndf.lev.hi ) )  
cnd.bv.female <- ( !d.reg.in$is.male  & d.reg.in$Species == species.cattle & d.reg.in$ndf.level == ndf.lev.hi & !is.na(d.reg.in$ndf.level == ndf.lev.hi )) 
cnd.bv.sex.all <-   !is.na(d.reg.in$is.male & d.reg.in$Species == species.cattle & d.reg.in$ndf.level == ndf.lev.hi & !is.na(d.reg.in$ndf.level == ndf.lev.hi )) 



formula.me.all <-    as.formula(
  feed_intake_g_d
~
  bw_kg 
#+   bw_kg^2
+ adg_kg_day
#+ adg_g_day ^2
#+ CP_nutrition
#+ NDF_nutrition
+ ( 1 | ue.id))




formula.gbr.all <-    as.formula(
  feed_intake_g_d
  ~
    bw_kg 
  #+   bw_kg^2
  + adg_g_day
  #+ adg_g_day ^2
  #+ CP_nutrition
  #+ NDF_nutrition
  + ( 1 | ue.id))





formula.all.fe <-    as.formula(
  feed_intake_g_d
  ~
    bw_kg
  #+   bw_kg^2
 # + adg_g_day
  #+ adg_g_day ^2
  #+ CP_nutrition
   + NDF_nutrition
  )

formula.all.sex <- as.formula(feed_intake_g_d
                             ~
                               bw_kg 
                             #+   bw_kg^2
                             + adg_g_day 
                             
                             + is.male
                             #+ adg_g_day ^2
                             #   + CP_nutrition
                             #+ NDF_nutrition
                             
                             + ( 1 | ue.id)
                             
)

formula.red <- as.formula(feed_intake_g_d
                          ~
                            bw_kg
                          #+   bw_kg^2
                          + adg_g_day
                          #+ adg_g_day ^2
                       #   + CP_nutrition
                          #+ NDF_nutrition
                         
                        + ( 1 | ue.id)
                       
                       )



# df = predictors + 2 = 6 + 2 = 8 
# significance = 0.05
# threshold for rejection: > 12.6


# ~~~~~~ Castration/LACTATION ~~~~~~~
# Sheep
{
  
  {
    form.sp.me.indg.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.indg,]
      
    )
    
    
    
    LL.sp.me.indg <- as.numeric(logLik(form.sp.me.indg.only))
    
    
    form.sp.me.cbred.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.cbred,]
      
    )
    
    LL.sp.me.cbred <- as.numeric(logLik(  form.sp.me.cbred.only))
    
    
    form.sp.me.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.sp.breed.all ,]
      
    )
    
    
    LL.sp.me.all <- as.numeric(logLik(form.sp.me.all))
    
    LR.sp.me.breed <- -2 * (LL.sp.me.all  - (LL.sp.me.indg + LL.sp.me.cbred ))
    LR.sp.me.breed
    
  } # ME
  
  {
    
    form.gbr.sp.indg.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.indg,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.indg <- as.numeric(logLik(form.gbr.sp.indg.only ))
    
    
    form.gbr.sp.cb.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.cbred,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.cb <- as.numeric(logLik(form.gbr.sp.cb.only ))
    
    
    
    form.gbr.sp.breed.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.breed.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.breed.all <- as.numeric(logLik(form.gbr.sp.breed.all ))
    
    
    LR.sp.gb.breed <- -2 * (LL.gbr.sp.breed.all  - ( LL.gbr.sp.indg + LL.gbr.sp.cb ))
    LR.sp.gb.breed
    
  } # GB
  
}

# Goats
{
  
  {
    form.gt.me.indg.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.gt.indg,]
      
    )
    
    
    
    LL.gt.me.indg <- as.numeric(logLik(form.gt.me.indg.only))
    
    
    form.gt.me.cbred.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.gt.cbred,]
      
    )
    
    LL.gt.me.cbred <- as.numeric(logLik(  form.gt.me.cbred.only))
    
    
    form.gt.me.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.gt.breed.all ,]
      
    )
    
    
    LL.gt.me.all <- as.numeric(logLik(form.gt.me.all))
    
    LR.gt.me.breed <- -2 * (LL.gt.me.all  - (LL.gt.me.indg + LL.gt.me.cbred ))
    LR.gt.me.breed
    
  } # ME
  
  {
    
    form.gbr.gt.indg.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.indg,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.indg <- as.numeric(logLik(form.gbr.gt.indg.only ))
    
    
    form.gbr.gt.cb.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.cbred,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.cb <- as.numeric(logLik(form.gbr.gt.cb.only ))
    
    
    
    form.gbr.gt.breed.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.breed.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.breed.all <- as.numeric(logLik(form.gbr.gt.breed.all ))
    
    
    LR.gt.gb.breed <- -2 * (LL.gbr.gt.breed.all  - ( LL.gbr.gt.indg + LL.gbr.gt.cb ))
    LR.gt.gb.breed
    
  } # GB
  
}

# Cattle
{
  
{
  # MALES
    form.bv.me.intact.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.intact,]
      
    )
    
    
    
    LL.bv.me.intact <- as.numeric(logLik(form.bv.me.intact.only))
    
    
    form.bv.me.castr.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[ cnd.bv.castrate ,]
      
    )
    
    LL.bv.me.castr <- as.numeric(logLik( form.bv.me.castr.only))
    
    
    form.bv.me.male.all <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.castrate | cnd.bv.intact ,]
      
    )
    
    
    LL.bv.me.male.all <- as.numeric(logLik(form.bv.me.male.all ))
    
    LR.bv.me.breed.male <- -2 * (LL.bv.me.male.all  - (  LL.bv.me.castr + LL.bv.me.intact))
    LR.bv.me.breed.male
    
    AIC(    form.bv.me.male.all ) / mean( AIC(  form.bv.me.castr.only ) , AIC(  form.bv.me.intact.only )) 
    
    
    # Lactation/dry
    form.bv.me.dry.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.dry,]
      
    )
    
    
    
    LL.bv.me.dry <- as.numeric(logLik(form.bv.me.dry.only))
    
    
    form.bv.me.lact.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[ cnd.bv.lact ,]
      
    )
    
    LL.bv.me.lact <- as.numeric(logLik( form.bv.me.lact.only))
    
    
    form.bv.me.female.all <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.dry | cnd.bv.lact ,]
      
    )
    
    
    LL.bv.me.all <- as.numeric(logLik(form.bv.me.female.all ))
    
    LR.bv.me.lact <- -2 * (LL.bv.me.all  - (  LL.bv.me.dry + LL.bv.me.lact))
    LR.bv.me.lact
    
    AIC(    form.bv.me.female.all ) / mean( AIC(  form.bv.me.dry.only ) , AIC(  form.bv.me.lact.only )) 
    
    
  } # ME
  
{
    
    form.gbr.bv.indg.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.indg,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.indg <- as.numeric(logLik(form.gbr.bv.indg.only ))
    
    
    form.gbr.bv.cb.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.cbred,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.cb <- as.numeric(logLik(form.gbr.bv.cb.only ))
    
    
    
    form.gbr.bv.breed.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.breed.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.breed.all <- as.numeric(logLik(form.gbr.bv.breed.all ))
    
    
    LR.bv.gb.breed <- -2 * (LL.gbr.bv.breed.all  - ( LL.gbr.bv.indg + LL.gbr.bv.cb ))
    LR.bv.gb.breed
    
  } # GB
  
}

# ~~~~~~ BREED ~~~~~~~
# Sheep
{
  
{
  form.sp.me.indg.only <-  lm( 
    
    formula.me.all
    
    , data =  d.reg.in[cnd.sp.indg,]
    
  )
  
  

  LL.sp.me.indg <- as.numeric(logLik(form.sp.me.indg.only))
  
  
  form.sp.me.cbred.only <-  lm( 
    
    formula.me.all
    
    , data =  d.reg.in[cnd.sp.cbred,]
    
  )
  
  LL.sp.me.cbred <- as.numeric(logLik(  form.sp.me.cbred.only))
  
  
  form.sp.me.all <-  lm( 
    
    formula.me.all
    
    , data =  d.reg.in[  cnd.sp.breed.all ,]
    
  )
  
  
  LL.sp.me.all <- as.numeric(logLik(form.sp.me.all))
  
  LR.sp.me.breed <- -2 * (LL.sp.me.all  - (LL.sp.me.indg + LL.sp.me.cbred ))
  LR.sp.me.breed
  
} # ME
  
{
  
form.gbr.sp.indg.only <-   glmboost( 

formula.all.fe

, data = d.reg.in[cnd.sp.indg,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)

    
LL.gbr.sp.indg <- as.numeric(logLik(form.gbr.sp.indg.only ))
  
    
form.gbr.sp.cb.only <-   glmboost( 
  
  formula.all.fe
  
  , data = d.reg.in[cnd.sp.cbred,]
  
  # , family =  family
  ,  control = boost_control(mstop =   1000 , nu = 0.1)
  , center = FALSE
)


LL.gbr.sp.cb <- as.numeric(logLik(form.gbr.sp.cb.only ))
    


form.gbr.sp.breed.all <-  glmboost( 
  
  formula.all.fe
  
  , data = d.reg.in[cnd.sp.breed.all,]
  
  # , family =  family
  ,  control = boost_control(mstop =   1000 , nu = 0.1)
  , center = FALSE
)


LL.gbr.sp.breed.all <- as.numeric(logLik(form.gbr.sp.breed.all ))

    
    LR.sp.gb.breed <- -2 * (LL.gbr.sp.breed.all  - ( LL.gbr.sp.indg + LL.gbr.sp.cb ))
    LR.sp.gb.breed
    
  } # GB
  
}

# Goats
{
  
{
form.gt.me.indg.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.indg,]

)



LL.gt.me.indg <- as.numeric(logLik(form.gt.me.indg.only))


form.gt.me.cbred.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.cbred,]

)

LL.gt.me.cbred <- as.numeric(logLik(  form.gt.me.cbred.only))


form.gt.me.all <-  lm( 

formula.me.all

, data =  d.reg.in[  cnd.gt.breed.all ,]

)


LL.gt.me.all <- as.numeric(logLik(form.gt.me.all))

LR.gt.me.breed <- -2 * (LL.gt.me.all  - (LL.gt.me.indg + LL.gt.me.cbred ))
LR.gt.me.breed

} # ME

{

form.gbr.gt.indg.only <-   glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.indg,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.indg <- as.numeric(logLik(form.gbr.gt.indg.only ))


form.gbr.gt.cb.only <-   glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.cbred,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.cb <- as.numeric(logLik(form.gbr.gt.cb.only ))



form.gbr.gt.breed.all <-  glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.breed.all,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.breed.all <- as.numeric(logLik(form.gbr.gt.breed.all ))


LR.gt.gb.breed <- -2 * (LL.gbr.gt.breed.all  - ( LL.gbr.gt.indg + LL.gbr.gt.cb ))
LR.gt.gb.breed

} # GB

}

# Cattle
{
  
{
  
  # All sexes
    form.bv.me.indg.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.indg,]
      
    )
    
    
    
    LL.bv.me.indg <- as.numeric(logLik(form.bv.me.indg.only))
    
    
    form.bv.me.cbred.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.cbred,]
      
    )
    
    LL.bv.me.cbred <- as.numeric(logLik(  form.bv.me.cbred.only))
    
    
    form.bv.me.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.breed.all ,]
      
    )
    
    
    LL.bv.me.all <- as.numeric(logLik(form.bv.me.all))
    
    LR.bv.me.breed <- -2 * (LL.bv.me.all  - (LL.bv.me.indg + LL.bv.me.cbred ))
    LR.bv.me.breed
    
    
    # Male only (for comparing to results of phys.stat disaggregation)
    form.bv.me.indg.male.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.indg & d.reg.in$is.male ,]
      
    )
    
    
    
    LL.bv.me.indg.male <- as.numeric(logLik(form.bv.me.indg.male.only))
    
    
    form.bv.me.cbred.male.only <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.cbred,]
      
    )
    
    LL.bv.me.cbred.male <- as.numeric(logLik(  form.bv.me.cbred.male.only))
    
    
    form.bv.me.male.all <-  lmer( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.breed.all & d.reg.in$is.male ,]
      
    )
    
    
    LL.bv.me.all.male <- as.numeric(logLik(form.bv.me.male.all))
    
    LR.bv.me.breed <- -2 * (LL.bv.me.all.male  - (LL.bv.me.indg.male + LL.bv.me.cbred.male ))
    LR.bv.me.breed
    
    AIC(  form.bv.me.male.all) / mean( AIC(  form.bv.me.cbred.male.only ) , AIC(  form.bv.me.indg.male.only )) 
    
    
  } # ME
  
{
    
    form.gbr.bv.indg.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.indg,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.indg <- as.numeric(logLik(form.gbr.bv.indg.only ))
    
    
    form.gbr.bv.cb.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.cbred,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.cb <- as.numeric(logLik(form.gbr.bv.cb.only ))
    
    
    
    form.gbr.bv.breed.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.breed.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.breed.all <- as.numeric(logLik(form.gbr.bv.breed.all ))
    
    
    LR.bv.gb.breed <- -2 * (LL.gbr.bv.breed.all  - ( LL.gbr.bv.indg + LL.gbr.bv.cb ))
    LR.bv.gb.breed
    
  } # GB
  
}



# ~~~~~ Age status  ~~~~~~~~~

# Sheep
{
  
{
    form.sp.me.growing.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.growing,]
      
    )
    
    
    
    LL.sp.me.growing <- as.numeric(logLik(form.sp.me.growing.only))
    
    
    form.sp.me.mature.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.mature,]
      
    )
    
    LL.sp.me.mature <- as.numeric(logLik(  form.sp.me.mature.only))
    
    
    form.sp.me.age.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.sp.age.all ,]
      
    )
    
    
    LL.sp.me.age.all <- as.numeric(logLik(form.sp.me.age.all))
    
    LR.sp.me.age <- -2 * (    LL.sp.me.age.all - (LL.sp.me.growing + LL.sp.me.mature ))
    LR.sp.me.age
    
  } # ME
  
{
    
    form.gbr.sp.growing.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.growing,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.growing <- as.numeric(logLik(form.gbr.sp.growing.only ))
    
    
    form.gbr.sp.mature.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.mature,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.mature <- as.numeric(logLik(form.gbr.sp.mature.only))
    
    
    
    form.gbr.sp.age.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.age.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.age.all <- as.numeric(logLik(form.gbr.sp.age.all ))
    
    
    LR.sp.gb.age <- -2 * (  LL.gbr.sp.age.all - ( LL.gbr.sp.growing + LL.gbr.sp.mature  ))
    LR.sp.gb.age
    
  } # GB
  
}

# Goats
{
  
{
form.gt.me.growing.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.growing,]

)



LL.gt.me.growing <- as.numeric(logLik(form.gt.me.growing.only))


form.gt.me.mature.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.mature,]

)

LL.gt.me.mature <- as.numeric(logLik(  form.gt.me.mature.only))


form.gt.me.age.all <-  lm( 

formula.me.all

, data =  d.reg.in[  cnd.gt.age.all ,]

)


LL.gt.me.age.all <- as.numeric(logLik(form.gt.me.age.all))

LR.gt.me.age <- -2 * (    LL.gt.me.age.all - (LL.gt.me.growing + LL.gt.me.mature ))
LR.gt.me.age

} # ME
  
{
    
    form.gbr.gt.growing.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.growing,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.growing <- as.numeric(logLik(form.gbr.gt.growing.only ))
    
    
    form.gbr.gt.mature.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.mature,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.mature <- as.numeric(logLik(form.gbr.gt.mature.only))
    
    
    
    form.gbr.gt.age.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.gt.age.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.gt.age.all <- as.numeric(logLik(form.gbr.gt.age.all ))
    
    
    LR.gt.gb.age <- -2 * (  LL.gbr.gt.age.all - ( LL.gbr.gt.growing + LL.gbr.gt.mature  ))
    LR.gt.gb.age
    
  } # GB
  
} # ~ not enough observations to conduct either ME and GB models


{
  
  {
    form.bv.me.growing.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.growing,]
      
    )
    
    
    
    LL.bv.me.growing <- as.numeric(logLik(form.bv.me.growing.only))
    
    
    form.bv.me.mature.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.mature,]
      
    )
    
    LL.bv.me.mature <- as.numeric(logLik(  form.bv.me.mature.only))
    
    
    form.bv.me.age.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.age.all ,]
      
    )
    
    
    LL.bv.me.age.all <- as.numeric(logLik(form.bv.me.age.all))
    
    LR.bv.me.age <- -2 * (    LL.bv.me.age.all - (LL.bv.me.growing + LL.bv.me.mature ))
    LR.bv.me.age
    
  } # ME
  
  {
    
    form.gbr.bv.growing.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.growing,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.growing <- as.numeric(logLik(form.gbr.bv.growing.only ))
    
    
    form.gbr.bv.mature.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.mature,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.mature <- as.numeric(logLik(form.gbr.bv.mature.only))
    
    
    
    form.gbr.bv.age.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.age.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.age.all <- as.numeric(logLik(form.gbr.bv.age.all ))
    
    
    LR.bv.gb.age <- -2 * (  LL.gbr.bv.age.all - ( LL.gbr.bv.growing + LL.gbr.bv.mature  ))
    LR.bv.gb.age
    
  } # GB
  
} # Cattle #


# ~~~~~ Sex  ~~~~~~~~~

{
  
{
    form.sp.me.male.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.male,]
      
    )
    
    
    
    LL.sp.me.male <- as.numeric(logLik(form.sp.me.male.only))
    
    
    form.sp.me.female.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.sp.female,]
      
    )
    
    LL.sp.me.female <- as.numeric(logLik(  form.sp.me.female.only))
    
    
    form.sp.me.sex.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.sp.sex.all ,]
      
    )
    
    
    LL.sp.me.sex.all <- as.numeric(logLik(form.sp.me.sex.all))
    
    LR.sp.me.sex <- -2 * (    LL.sp.me.sex.all - (LL.sp.me.male + LL.sp.me.female ))
    LR.sp.me.sex
    
  } # ME
  
{
    
    form.gbr.sp.male.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.male,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.male <- as.numeric(logLik(form.gbr.sp.male.only ))
    
    
    form.gbr.sp.female.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.female,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.female <- as.numeric(logLik(form.gbr.sp.female.only))
    
    
    
    form.gbr.sp.sex.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.sp.sex.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.sp.sex.all <- as.numeric(logLik(form.gbr.sp.sex.all ))
    
    
    LR.sp.gb.sex <- -2 * (  LL.gbr.sp.sex.all - ( LL.gbr.sp.male + LL.gbr.sp.female  ))
    LR.sp.gb.sex
    
  } # GB
  
}  # Sheep

{

{
form.gt.me.male.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.male,]

)



LL.gt.me.male <- as.numeric(logLik(form.gt.me.male.only))


form.gt.me.female.only <-  lm( 

formula.me.all

, data =  d.reg.in[cnd.gt.female,]

)

LL.gt.me.female <- as.numeric(logLik(  form.gt.me.female.only))


form.gt.me.sex.all <-  lm( 

formula.me.all

, data =  d.reg.in[  cnd.gt.sex.all ,]

)


LL.gt.me.sex.all <- as.numeric(logLik(form.gt.me.sex.all))

LR.gt.me.sex <- -2 * (    LL.gt.me.sex.all - (LL.gt.me.male + LL.gt.me.female ))
LR.gt.me.sex

} # ME

{

form.gbr.gt.male.only <-   glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.male,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.male <- as.numeric(logLik(form.gbr.gt.male.only ))


form.gbr.gt.female.only <-   glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.female,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.female <- as.numeric(logLik(form.gbr.gt.female.only))



form.gbr.gt.sex.all <-  glmboost( 

formula.all.fe

, data = d.reg.in[cnd.gt.sex.all,]

# , family =  family
,  control = boost_control(mstop =   1000 , nu = 0.1)
, center = FALSE
)


LL.gbr.gt.sex.all <- as.numeric(logLik(form.gbr.gt.sex.all ))


LR.gt.gb.sex <- -2 * (  LL.gbr.gt.sex.all - ( LL.gbr.gt.male + LL.gbr.gt.female  ))
LR.gt.gb.sex

} # GB

} # Goats

{
  
{
    form.bv.me.male.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.male,]
      
    )
    
    
    
    LL.bv.me.male <- as.numeric(logLik(form.bv.me.male.only))
    
    
    form.bv.me.female.only <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[cnd.bv.female,]
      
    )
    
    LL.bv.me.female <- as.numeric(logLik(  form.bv.me.female.only))
    
    
    form.bv.me.sex.all <-  lm( 
      
      formula.me.all
      
      , data =  d.reg.in[  cnd.bv.sex.all ,]
      
    )
    
    
    LL.bv.me.sex.all <- as.numeric(logLik(form.bv.me.sex.all))
    
    LR.bv.me.sex <- -2 * (    LL.bv.me.sex.all - (LL.bv.me.male + LL.bv.me.female ))
    LR.bv.me.sex
    
  } # ME
  
{
    
    form.gbr.bv.male.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.male,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.male <- as.numeric(logLik(form.gbr.bv.male.only ))
    
    
    form.gbr.bv.female.only <-   glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.female,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.female <- as.numeric(logLik(form.gbr.bv.female.only))
    
    
    
    form.gbr.bv.sex.all <-  glmboost( 
      
      formula.all.fe
      
      , data = d.reg.in[cnd.bv.sex.all,]
      
      # , family =  family
      ,  control = boost_control(mstop =   1000 , nu = 0.1)
      , center = FALSE
    )
    
    
    LL.gbr.bv.sex.all <- as.numeric(logLik(form.gbr.bv.sex.all ))
    
    
    LR.bv.gb.sex <- -2 * (  LL.gbr.bv.sex.all - ( LL.gbr.bv.male + LL.gbr.bv.female  ))
    LR.bv.gb.sex
    
  } # GB
  
} # Cattle


lr.res  <-  data.frame(
  species = NA
  , mod = NA
  , nrow= 10
)

lr.res  <-  data.frame(matrix(NA,  nrow = n.species * 2 * 4, ncol = 1))


lr.res$species <- NA
lr.res$mod <- NA

r.cnt <- 1

lr.metrics <-  c('breed' , 'sys' , 'age' , 'sex') ; lr.models <- c('me','gbr')

for (t in lr.metrics){
for (s in species.srs){
for (m in lr.models){
  
  # test: s <- species.sheep ; m <- 'me'
   
  lr.res[ r.cnt  , 'species'] <- s 
  lr.res[ r.cnt  , 'model'] <- m
  lr.res[ r.cnt  , 'metric'] <- t
  
  r.cnt <- r.cnt + 1
  
}}}


# Breed
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[1] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.sp.me.breed
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[1] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.sp.gb.breed

lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[1] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.gt.me.breed
lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[1] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.gt.gb.breed

# NDF
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[2] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.sp.me.ndf
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[2] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.sp.gb.ndf

lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[2] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.gt.me.ndf
lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[2] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.gt.gb.ndf

# Age
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[3] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.sp.me.age
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[3] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.sp.gb.age

lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[3] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.gt.me.age
lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[3] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.gt.gb.age

# Sex
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[4] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.sp.me.sex
lr.res[ lr.res$species == species.sheep & lr.res$metric == lr.metrics[4] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.sp.gb.sex

lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[4] &  lr.res$model == lr.models[1]   , 'LR.stat']  <- LR.gt.me.sex
lr.res[ lr.res$species == species.goat & lr.res$metric == lr.metrics[4] & lr.res$model == lr.models[2]  , 'LR.stat']  <- LR.gt.gb.sex

lr.res$Ho <- NA ; ho.reject <- 16.8

lr.res[  lr.res$LR.stat > ho.reject , 'Ho'] <- 'rejected'
lr.res[  lr.res$LR.stat <= ho.reject , 'Ho'] <- 'not rejected'


write.csv(  lr.res , file =  str_c(results.out.dir , 'lr.res.csv')  )


