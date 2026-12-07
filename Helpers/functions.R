

# source('helpers/functions.R')



listify <<- function( d ){
  
  
  return (  list(list(d)) )

}


get.rounded.char <<- function( number , rd){
  
  # test: number <- c(1,2,2,2,NA)  ; rd <- 2
  
  if (length(number) ==1  ){
    
    if ( is.na(number)) { return (NA) }
    
  if (rd == 1) { return ( sprintf(  "%.1f"  ,number )  )}
  if (rd == 2) { return ( sprintf(  "%.2f"  ,number )  )}
  if (rd == 3) { return ( sprintf(  "%.3f"  ,number )  )}
  if (rd == 4) { return ( sprintf(  "%.4f"  ,number )  )}
  if (rd == 5) { return ( sprintf(  "%.5f"  ,number )  )}
    
  }
  
  if (   length(number)> 1   ){
    
    return.obj <- c()
    
    for ( e in 1:length(number)){
      

      if ( is.na(number[e])  ) {return.obj[e] <- NA ; next}
        
      if (rd == 1) {    return.obj[e] <- sprintf(  "%.1f"  ,number[e] )  }
      if (rd == 2) {    return.obj[e] <- sprintf(  "%.2f"  ,number[e] )    }
      if (rd == 3) { return.obj[e] <- sprintf(  "%.3f"  ,number[e] )  }
      if (rd == 4) {return.obj[e] <- sprintf(  "%.4f"  ,number[e] )  }
      if (rd == 5) { return.obj[e] <- sprintf(  "%.5f"  ,number[e] )  }
      
      
    }
    
    
  }
  
  
  return (   return.obj  )
}


de.listify <<- function( d ){
  
  return (  d[[1]] )
  
}



gen.gg.df.specific <<- function(  cur.mod , species , breed , phys.stat , sex){
  
  # cur.mod <- 7; vers <- 'pmetric' ; mc <- 1 ; species <- species.cattle ; breed <- breed.indig
  
  # cur.mod <- 1 ; vers <- 'n.pmetric'
  
  
  test <- function(){
    
    species <- species.cattle
    phys.stat <- 1
    cur.mod <- 1 ; mc <- 1
    
    sex <- 1
    breed <- 2
   
  }
  

  
  # Params
  
  vers <- "pmetric"
  

  if (  cur.mod %in%  c(1,2,3)   ){ current.tier <- tier.label.1 }
  if (  cur.mod %in%  c(4,5,6)   ){ current.tier <-  tier.label.2 }
  if (  cur.mod %in%  c(7,8,9)   ){ current.tier <- tier.label.3 }
  
  
  # Update for caprinae below
  if (species == species.sheep & phys.stat == 1 & sex %in% sex.male ) {   ss.cond<- reg.out.cond.shp.lo.ndf.male }
  if (species == species.sheep & phys.stat == 1  & sex %in% sex.female ) {   ss.cond <- reg.out.cond.shp.lo.ndf.female }
  

  if (species == species.goat & phys.stat == 1 & sex %in% sex.male) {     ss.cond<- reg.out.cond.gt.lo.ndf.male }
  if (species == species.goat & phys.stat == 1 & sex %in% sex.female) {    ss.cond <- reg.out.cond.gt.lo.ndf.female }
  

  # Bovines
  if (  species == species.cattle & phys.stat == 1 & breed %in% breed.indig & sex %in% sex.male  ) {    ss.cond <- reg.out.cond.bv.Bind.castr.male }
  if (  species == species.cattle & phys.stat == 2 & breed %in% breed.indig & sex %in% sex.male  ) {    ss.cond <- reg.out.cond.bv.Bind.non.castr.male  }
  
  if (  species == species.cattle &  phys.stat == 1 & breed %in% breed.indig & sex %in% sex.female  ) {    ss.cond <- reg.out.cond.bv.Bind.lact.female }
  if (  species == species.cattle &  phys.stat == 2 & breed %in% breed.indig & sex %in% sex.female  ) {    ss.cond <- reg.out.cond.bv.Bind.non.lact.female }
  
  if (  species == species.cattle & phys.stat == 1 & breed %in% breed.cbred & sex %in% sex.male  ) {    ss.cond <- reg.out.cond.bv.Btau.castr.male }
  if (  species == species.cattle & phys.stat == 2 & breed %in% breed.cbred & sex %in% sex.male  ) {    ss.cond <- reg.out.cond.bv.Btau.non.castr.male  }
  
  if (  species == species.cattle &  phys.stat == 1 & breed %in% breed.cbred & sex %in% sex.female  ) {    ss.cond <- reg.out.cond.bv.Btau.lact.female }
  if (  species == species.cattle &  phys.stat == 2 & breed %in% breed.cbred & sex %in% sex.female  ) {    ss.cond <- reg.out.cond.bv.Btau.non.lact.female }
  
  
  r.cond <-  ss.cond & d.reg.out$mod.form == cur.mod 
  
  if  (  !any(  r.cond )   ) {return (NULL)}
  
  {
    
    gg.dat.nrow <- unique( d.reg.out[ 
      
      (
        r.cond 
        #   & d.reg.out$mod.class == mc   # verify this
           & d.reg.out$is.best.model.in.formula 
      )
      
      ,   vn.total.trt.sample.size]) 
    
    
    
      tier.rank <- unique(  d.reg.out[
      
      (
      r.cond 
      #   & d.reg.out$is.best.model.in.formula
     )
      
      
     , vn.tier.rank  ]
    
      )
      
      tier.rank <- tier.rank[ which( !is.na(tier.rank) )]
    
    #  if  (   length(tier.rank) == 0   ) {return (NULL)}
      
      if ( length(tier.rank) == 0){return (NULL)}
      if  (   is.na(tier.rank)   ) {return (NULL)}
    

      if (FALSE){
    if (  cur.mod == 1  ) { tier.rank <- 1 }
    if (  cur.mod == 2  ) { tier.rank <- 2 }
    if (  cur.mod == 3  ) { tier.rank <- 3 }
    
    if (  cur.mod == 4  ) { tier.rank <- 1 }
    if (  cur.mod == 5  ) { tier.rank <- 2 }
    if (  cur.mod == 6  ) { tier.rank <- 3 }
    
    if (  cur.mod == 7  ) { tier.rank <- 1 }
    if (  cur.mod == 8  ) { tier.rank <- 2 }
    if (  cur.mod == 9  ) { tier.rank <- 3 }
    
      }
    
    
    # Figure display items
    reg.out.cond.opt.mod <- (  
      r.cond 
      & d.reg.out$is.best.model.in.formula 
      )
    
    
    #  Get model class of best performing formula
    mc <- d.reg.out[  reg.out.cond.opt.mod , 'mod.class' ][1]
    
    mod.form <-  de.listify( d.reg.out[   reg.out.cond.opt.mod,  vn.formula ] )
    
    mod.form.label.w.eqn <- de.listify( gen.formula.label.1r( mod.form ) )
    
    # Treatment IDs
    mod.1.u.tid <- de.listify( d.reg.out[  
      reg.out.cond.opt.mod  
      ,    vn.all.treatment.IDs ] )
    
    mod.1.ccc <-  round( (  d.reg.out[  reg.out.cond.opt.mod  ,  vn.ws.w.CCC ]  ) , rd.decs.R2)[3]  
    
    mod.1.r2 <-  round( (  d.reg.out[  reg.out.cond.opt.mod  & !is.na(d.reg.out$w.R2.mean) ,  vn.ws.w.R2 ]  ) , rd.decs.R2)[1] 
    
    mod.1.r2.ucb <-  round( (d.reg.out[  reg.out.cond.opt.mod  & !is.na(d.reg.out$w.R2.mean) ,   vn.w.R2.ucb  ]) , rd.decs.R2)[1] 
    
    mod.1.nRMSE <-  round( (  d.reg.out[  reg.out.cond.opt.mod  & !is.na(d.reg.out$w.nRMSE.mean) ,   vn.ws.w.nRMSE ] ) , rd.decs.nRMSE )[1]
    
    
    # Format decimals
    mod.1.ccc <-   sprintf("%.2f",mod.1.ccc )
    mod.1.r2 <-   sprintf("%.2f",mod.1.r2)
    mod.1.r2.ucb<-   sprintf("%.2f", mod.1.r2.ucb)
    mod.1.nRMSE  <-   sprintf("%.1f",mod.1.nRMSE  )
    
    
    gg.dat.labl.ccc <- paste0("\u03c1 = ",   mod.1.ccc )
    
    
    
    
    gg.dat.labl.R2 <- paste0("Adj.R", supsc("2") ,   "= ",  mod.1.r2 )
    
    
    gg.dat.labl.R2.ucb <-   paste0("Adj.R\u1D64",  "\u00B2" , " = " ,      mod.1.r2.ucb )
    
    
    gg.dat.labl.nRMSE <- paste0("nRMSE(%) = ",  mod.1.nRMSE )
    
    
    experiment.sample <- ( de.listify( d.reg.out[  reg.out.cond.opt.mod,  vn.total.exp.sample.size ][1]))
    
    treatment.sample <- (de.listify(d.reg.out[  reg.out.cond.opt.mod ,  vn.total.trt.sample.size][1]))
    
    animal.sample <- (de.listify( d.reg.out[  reg.out.cond.opt.mod ,  vn.total.animal.sample.size ][1]))
    
    gg.dat.fact.labl.r1.mod <- gen.gg.model.label(  breed, phys.stat, sex ,    tier.rank, cur.mod , mc , FALSE)
    
    gg.dat.fact.labl.r2 <- str_c( mod.form.label.w.eqn )
    
    gg.dat.fact.labl.r3 <- str_c( 
      lab.total.experiment.sample , ' = ' ,  experiment.sample
      , '    ' ,  lab.total.treatment.sample , ' = ' ,     treatment.sample
      , '    ' , lab.total.animal.sample , ' = ' ,  animal.sample
    )
    
 
  } # Plot data prep
  
  
{
    
    col.mod.form <- c(  
      rep( cur.mod, times = (gg.dat.nrow ) )   
    ) 
    
    col.mod.form.label.r1 <- c(  
      rep(     gg.dat.fact.labl.r1.mod , times = (gg.dat.nrow  ) ) 
    )
    
    col.mod.form.label.r2 <- c(  
      rep(   gg.dat.fact.labl.r2 , times = (gg.dat.nrow   ) ) 
    )
    
    col.mod.form.label.r3 <- c(  
      rep(   gg.dat.fact.labl.r3  , times = (gg.dat.nrow   ) ) 
    )
    
    
    col.species <- c(  
      rep( species , times = (gg.dat.nrow ) )  
    ) 
    
    col.phys.stat <- c(  
      rep( phys.stat , times = ( gg.dat.nrow  ) ) 
    )
    
    col.tier.rank <- c(  
      rep( tier.rank , times = ( gg.dat.nrow  ) ) 
    )

    
    col.mod.tier <- c(  
      rep( current.tier , times = (gg.dat.nrow   ) ) 
    )
    
    
    #  col.sample.size <- c(  
    #  rep( species.ndf , times = (gg.dat.nrow  ) ) 
    #  )
    
    col.formula  <- c(  
      rep( cur.mod , times = (gg.dat.nrow ) )  
    ) 
    
    col.residual  <- c(
      de.listify(   d.reg.out[reg.out.cond.opt.mod ,  vn.ws.residuals ][1][1]   )  
    )
    

    col.modelled  <- c(  
      
      as.numeric(  de.listify(  d.reg.out[  reg.out.cond.opt.mod ,   vn.ws.predicted.base ] )  )  
      
    )
    

    col.observed  <- c(
      de.listify(d.reg.out[reg.out.cond.opt.mod  ,   vn.ws.observed ][1][1] )  
    )
    
    col.bw_kg <- c(
      
      as.numeric(  de.listify(   d.reg.out[reg.out.cond.opt.mod ,  'ws.bw_kg.measrs' ][1][1] ))  
      
    ) 
    
    col.label.ut.id <- c(
      mod.1.u.tid
    ) 
    
    col.label.ccc  <- c(
      rep( gg.dat.labl.ccc , times = (gg.dat.nrow   ) ) 
    )
    
    col.label.r2  <- c(
      rep( gg.dat.labl.R2 , times = (gg.dat.nrow   ) ) 
    )
    
    col.label.r2.ucb  <- c(
      rep( gg.dat.labl.R2.ucb , times = (gg.dat.nrow   ) ) 
    )
    
    col.label.nrmse  <- c(
      rep( gg.dat.labl.nRMSE , times = (gg.dat.nrow   ) ) 
    )
    
    if (  mc == model.class.GBR | mc == model.class.ME  ){
      
      
      col.coef.bw_kg <- c( 
        rep( d.reg.out[reg.out.cond.opt.mod ,  'ws.coef.bw_kg' ][1] , times = gg.dat.nrow )  
      )
      
      col.coef.intercept <- c( 
        rep( d.reg.out[   reg.out.cond.opt.mod ,  'ws.coef.intercept' ][1] , times = gg.dat.nrow)    
        
      )
      
    }
    
    
    
  } # Pre-define dataframe columns
  
  length(col.species)
  
  length(col.label.nrmse)
  length(col.label.r2)
  length(col.label.ut.id)
  length(col.phys.stat)
  length(col.observed)
  length(col.modelled)
  length(col.residual)
  
  
  
  gg.dat <- data.frame(
    
    
    col.mod.form =  col.mod.form
    
    ,  col.mod.form.label.r1 =  col.mod.form.label.r1
    
    ,  col.mod.form.label.r2 =  col.mod.form.label.r2
    
    ,  col.mod.form.label.r3 =  col.mod.form.label.r3
    
    , species   = col.species
    
    , phys.stat     = col.phys.stat
    
    ,  mod.tier = col.mod.tier 
    
    , tier.rank =   col.tier.rank
    
    , observed =   col.observed
    
    , modelled =  col.modelled
    
    ,  residual =   col.residual
    
    # ,  rms.residual.1 =   col.rms.residual
    
    #, bw_kg = col.bw_kg
    
    
    , label.ut.id = col.label.ut.id 
    
    , label.ccc = col.label.ccc
    
    , label.r2 = col.label.r2
    
    , label.r2.ucb = col.label.r2.ucb
    
    , label.nrmse = col.label.nrmse
    
  )
  
  if ( vers == "pmetric") { 
    
    gg.dat$coef.bw_kg <- col.coef.bw_kg 
    gg.dat$coef.intercept <- col.coef.intercept
    
    #gg.dat$label.form.r1 <- col.label.r1.form
    # gg.dat$label.form.r2 <- col.label.r2.form
    # gg.dat$label.form.r3 <- col.label.r3.form
    
  }
  
  
  return ( gg.dat )
  
}



gen.upper.confidence.bound <<- function( mean, sd  ){
  
  # test: mean <- d.reg.out[r.cnd.ss.mf.mv, vn.R2.mean ] ; sd <- d.reg.out[r.cnd.ss.mf.mv, vn.R2.sd ] 
  
   
  ucb <- mean +   optimization.metric.c.param  * sd
  
  return (ucb)
  
}


listify.coef.names <<- function(model , mt){
  
  test <- function(){
    
    model <- ws.model
    mc <- 2

  }
  
   names <- "(Intercept)"  #names(coef(model)[1])
  
  
  if (  mc %in% model.class.GBR  ) { x.vars <- coef(model) }
  if (  mc %in% model.class.ME  ) { x.vars <- fixef(model) }
  

  names <- c(names ,    names( x.vars[1])   )
  names <- c(names ,    names( x.vars[2])   )
  names <- c(names ,    names( x.vars[3])   )
  names <- c(names ,    names( x.vars[4])   )
  names <- c(names ,    names( x.vars[5])   )
  names <- c(names ,    names( x.vars[6])   )
  
  names <- unique(names)
  names <- names[ which( !is.na(names))]
  
  # Remove id variables (random effects)
  names <- names[which(  !str_detect(names,'ue.')  )]

  return(names)
  
}


predict.manual <<- function(form , dat , offset , data.set.type , row  , x.vars.re){
  
  # test: form <- formula ; offset <-  ws.offset.coef ; dat <- all.data ; data.set.type <- 'test' ; row <- 1

  # From whole sample ; form <- formula ; dat <- all.data ; offset <- ws.offset.coef ; data.set.type <- 'whole' ; row <- 1 
  
  
  test.ds <- function(){
    
    form <- formula  
    dat <- test.data 
    offset <- model.offset 
    data.set.type <- 'test' 
    row <- r 
    
  }
  
  
  test.test <- function(){
    
    form <- formula 
    offset <-  model.offset 
    dat <- test.data 
    data.set.type <- 'test' 
    row <- 17
    
    
    
  }
 
  x.vars <- de.listify(return.x.vars(form , data.set.type , row )[1])[[1]]
  x.coefs <- de.listify(return.x.vars(form , data.set.type  , row)[2])[[1]]
  
  x.vars.re.coefs <- as.numeric(x.vars.re)
  x.vars.re.ids <- substr(names(x.vars.re),6,10)

  predicted.df <- data.frame(matrix(NA, nrow = nrow(dat)) )
  
  
  predicted.df$predicted <- offset + (x.coefs[1] +
                                       x.coefs[2] * dat[, x.vars[1]  ] ) 
  
  
  predicted.df$ue.id <- dat$ue.id
  
  for (r in 1:nrow(predicted.df)){
    
    if (FALSE){
      
     r <- 6
     
    }
    
    ue.id <-   as.character(predicted.df[r  , 'ue.id'])
    
    if (   ue.id %in% x.vars.re.ids ) {
    
    predicted.df[r  , 'predicted' ] <- predicted.df[r  , 'predicted' ]  + x.vars.re.coefs[ which(x.vars.re.ids ==ue.id) ]
    
    
    }
  }
  
  

  
  predicted <- predicted.df$predicted
  
  
  if (   !is.na(x.coefs[3]) ){ predicted <- predicted +  x.coefs[3] * dat[, x.vars[2] ]  }
  if (   !is.na(x.coefs[4]) ){ predicted <- predicted +  x.coefs[4] * dat[, x.vars[3] ]}
  if (   !is.na(x.coefs[5]) ){ predicted <- predicted +  x.coefs[5] * dat[, x.vars[4] ]}
  if (   !is.na(x.coefs[6]) ){ predicted <- predicted +  x.coefs[6] * dat[, x.vars[5] ]}
  if (   !is.na(x.coefs[7]) ){ predicted <- predicted +  x.coefs[7] * dat[, x.vars[6] ]}
  
  return (predicted)
  
}


gen.weights <- function( ids , ids.exmt ){
    
  test <- function(){
    
     ids.exmt <- e.ids
     ids  <- t.ids
    
    
  }
  


    
    experiments <- d.reg.in[  d.reg.in$ut.id %in%  ids , 'ue.id'  ]
    unique.experiments <- unique(experiments)
      
      
    ws.standard.deviations <- c()
    
    for (  e in 1 : length( experiments )   ){  
      
      e.id <- experiments[e]
      
      #e <- 1
      
      sd <- sd(   d.reg.in[  d.reg.in$ue.id ==   e.id   ,  y.var.reg ]   )
      
      if ( is.na(sd) ){ sd  <- mean(  ws.standard.deviations) }
      
      ws.standard.deviations[e] <-   sd 
      
       }
    
    ws.variances <- ws.standard.deviations^2
    
    bs.standard.deviation <- sd(ws.standard.deviations)
    bs.standard.variance <- bs.standard.deviation^2

    
    weights <- 1 / (ws.variances + bs.standard.variance )
    
    weights.stdz <- (weights - min(weights))  / ( max(weights) - min(weights))
  
    return ( weights.stdz )
    
 }
  
    
gen.eval.metrics <- function( m , mt ,form ,d , y  , t.ids , e.ids  ,offset , data.set.type , row ){
  
test.criteria <- function(){
  
  row <- r
  m <-  model
  mc <- mc
  form <- formula
  d <- test.data
  y <-   d[,y.var.reg] 
  t.ids <-   test.ids 
  e.ids <- test.ids.exmt 
  offset <- model.offset
  data.set.type <-  'test'
  
 
row <- 102
m <- model
mc <- mc
form <- formula
d <- test.data
y <-  test.data[,y.var.reg] 
t.ids <- test.ids 
e.ids <-  test.ids.exmt 
offset <- model.offset
data.set.type <-  'test'



row <- r
m <- ws.model
mc <- mc
form <- formula
d <- all.data
y <-  all.data[,y.var.reg] 
t.ids <- all.ids 
e.ids <-  all.ids.exmt 
offset <- ws.model.offset
data.set.type <-  'whole'



}


if ( !random.exp.int ) { 
  
if (  mc == model.class.ME  ){ 
  pred <- predict( m , newdata = d , re.form = NA ) 
  } else {

pred <- predict( m , newdata = d  ) 
}}

if (  random.exp.int ) { pred <-  predict.manual( form , d , offset , data.set.type , row , x.vars.re)   }


NA.indices <- which( is.na(pred))




# Omit from pred the values which are NA
pred <- pred[ !is.na(pred) ]


form.lhs <- as.character(form[[2]])
observed.tformd <-  d[,  form.lhs  ] 

# If NAs are observed in predicted values, remove corresponding entries for observed
if ( length(NA.indices) >0 ){ observed.tformd <-  observed.tformd[  -c(as.vector(NA.indices))  ] }



  # Non-weighted
  # Normalized RMSE
  rsds <- observed.tformd  -  pred
  sq.rdsd <- rsds ^ 2
  msr <- mean( sq.rdsd )
  rmse <- sqrt( msr  )
  nrmse <- 100 * rmse / mean(observed.tformd)
  
  # Adjusted R2
  rss <- sum( sq.rdsd )
  tss <- sum( ( y - mean(y) )^2 )
  r2 <- 1 -  rss/ tss
  
  x.vars <- de.listify( return.x.vars(form , data.set.type , row)  )[[1]] 

  k <- length(x.vars) 
  n <- sum(d$Sample.size)
  
  r2.adj <-  1 -  (rss/ (n - k)) / (tss / (n-1) )
  
  
  # WEIGHTED PERFORMANCE METRICS
  weights <- gen.weights( t.ids , e.ids  ) 
  
  # Normalized RMSE
  w.sq.rdsd  <- sq.rdsd * weights 
  
  sum.w.sq.rds <- sum(w.sq.rdsd  )
  mean.w.sq.rds <- sum.w.sq.rds / sum( weights )
  rmse.w <- sqrt(  mean.w.sq.rds)
  
  w.nrmse <- 100 * rmse.w / mean(observed.tformd)
  

  # Adjusted R2
  w.rss <- sum( weights * sq.rdsd)
  w.tss <- sum( weights * (y - mean(y))^2 )
  w.r2 <- 1 - w.rss / w.tss
  
  w.r2.adj <- 1 -  (w.rss/ (n - k)) / (w.tss / (n-1)  )
  
  
  
  # Round performance metrics
  r2 <- round( r2, rd.decs.R2 )
  rmse <- round(  rmse , rd.decs.RMSE )
  nrmse <- round( nrmse , rd.decs.nRMSE )
  
  w.r2  <- round( w.r2, rd.decs.R2 )
  rmse.w <- round(  rmse.w , rd.decs.RMSE )
  w.nrmse<- round( w.nrmse , rd.decs.nRMSE )
  
  return.item <- c(  listify( r2 ) ,  listify(rmse )  ,  listify(nrmse )  , listify( w.r2 ) ,  listify(rmse.w ) , listify(  w.nrmse )  )
  

  d.reg.in  <- rank.residual.outliers(  d , rsds , row )
  
  
  return ( return.item   )
  
}


rank.residual.outliers <- function( d ,  rsds  , row ){
  
  # test: 
  if (row == 1) { 
    
    d.resds.SDs <- data.frame((matrix( nrow = nrow(d.reg.in) , ncol = 4))) 
    
    colnames(d.resds.SDs)[1] <- 'ue.id'
    colnames(d.resds.SDs)[2] <- 'ut.id'
    colnames(d.resds.SDs)[3] <- 'B.Code'
    colnames(d.resds.SDs)[4] <- 'diet.code' 
    

    d.resds.SDs$ue.id <- d.reg.in$ue.id
    d.resds.SDs$ut.id <- d.reg.in$ut.id
    d.resds.SDs$B.Code <- d.reg.in$B.Code
    d.resds.SDs$diet.code <- d.reg.in$diet.code
    
    d.resds.SDs <<-  d.resds.SDs[ ,  -c(1) ]
    }
  
  
  t.ids <- d$ut.id
  
  sqd.resds <- as.numeric(rsds)^2 
  mean.sq.resd <- mean(   sqd.resds  )
  
  standard.devs.resds <-  sqd.resds /   mean.sq.resd
  
  
  mv <- d.reg.out[ row , 'mod.vers']
  
  col.id <- str_c( 'resd.SD.' , mv )
  
  for ( t in t.ids ){
    
    
    # t <- t.ids
    
    SD.resd <- round( standard.devs.resds[  which(t == t.ids)   ] , 1)
    
    
    d.resds.SDs[   d.reg.in$ut.id == t , col.id ] <- SD.resd 
    
  }
  
  
  d.resds.SDs <<-  d.resds.SDs
  #  return (  d.reg.in  )
  
}


gen.reg.model <- function(  data , form   , mod.v      ){
  
test <- function(){
    
    form <- formula
    data <- train.data
    mod.v <-  d.reg.out[r, 'mod.vers'] 
    
    
    #
    form <- formula
    data <- all.data
    mod.v <-  d.reg.out[r, 'mod.vers'] 
    
    
  }

cur.class.index <- as.numeric(substr(mod.v , 1 , 1))
cur.family.index <- as.numeric(substr(mod.v , 3 , 3))
cur.mstop.index <-  as.numeric( substr(mod.v , 5 , 5) )
cur.nu.index <- as.numeric(  substr(mod.v , 7 , 7))

family.list <- c(   1  ,  2  ) ;   mod.fam.gaussian <- 1 ; mod.fam.laplace <- 2

mstop.list <- seq( mstop.min , mstop.max , by =  m.stop.range /    n.mod.v.boost.control.mstop )
nu.list <- seq( nu.min , nu.max  , by =  nu.range /      n.mod.v.boost.control.nu  )

family <- de.listify(ml.boost.families[  cur.family.index ])
mstop <-  mstop.list[cur.mstop.index]
nu <- nu.list[cur.nu.index]


if (cur.class.index == model.class.ME ){   form <- update(  form, . ~ . - ue.id) }




if (  cur.class.index == model.class.GBR  ){  
    
 try.reg <- try(
  
  mod.0 <- glmboost( 
    
    form  
    
    , data =  data
    
    , family =    family
   # ,  control = boost_control(mstop =   mstop , nu = nu)
    , center = FALSE
    
  )
  

  , silent = TRUE)
  
  if (  inherits(   try.reg , "try-error") )  { return (NULL) }  
  

if (   m.stop.cv   ){
    
 # cv_folds <- cv(model.weights(mod.0 ), type = "kfold", k = 5)
  
   cvm <- cvrisk(mod.0 , grid = cv.risk.min.grid :cv.risk.max.grid  )
   mstop <- mstop(cvm)
   #mstop.opt <- mstop
   
  }
  
  x.vars <- xtract.x.vars(  form )
  cols.2.include <- c( x.vars )
  
  data$ue.id <- factor(  data$ue.id )
  
if (  TRUE ){ 
  
  model <- glmboost( 
  
    form  
    , data =  data
    
   # , family =  family
    ,  control = boost_control(mstop =   mstop, nu = nu)
    , center = FALSE
    
   
   , weights = reg.weight
  )
  
  # summary(  model )
  
  
  } else if (  family == mod.fam.laplace  ) { 
    

    model <- glmboost( 
      
      form  
      
      , data =  data
      
      , family = Gaussian()
      ,  control = boost_control(mstop =   mstop, nu = nu)
      , center = FALSE
      
    )
    
   # model <-  gbm(
    #  form  , 
     # data = data[,cols.2.include]  , 
     # distribution = "gaussian"
    #  , bag.fraction = 1
     # , n.minobsinnode = 1
      #  cv.folds = 5,         # Perform 10-fold cross-validation
      # shrinkage = .01,       # Learning rate
      # n.minobsinnode = 10,   # Minimum observations in a terminal node
      #  n.trees = 500          # Number of trees (boosting iterations)
   #@ )
    
    #  model <- xgboost(
    # data = data[,cols.2.include] 
    #, formula =     form 
    #, label = data[,  y.var  ]
    # , max.depth = 3
    # , eta = 1
     # , nthread = 2
     # , nrounds = 2
    # , objective = "reg:squarederror"
    #  )
 
 
    # xgb.importance(feature_names = cols.2.include, model = model)
    
  
  }

  } else if (  cur.class.index == model.class.ME  ){ # Mixed effect regression using LMER
    
    mstop <- NA  ;  nu <- NA 
    form <- gen.me.form(  as.formula(form)  )
    
    model <- lmer( 
      
      form
      , data =  data
      
      , weights = reg.weight
    )
    
      
    } 
    


  return.item <- c( listify(model) ,  mstop ,   nu )
 
  return ( return.item )
   
}


gen.me.form <- function(   form ){
  

  # form <- form 
  
  rd.intercept <- '+ (1' ; rd.unit <- '| ue.id)'
  
  
  form.me <-  update( form , as.formula(paste(". ~ .", paste(rd.intercept , rd.unit ))))
    
    
  return (form.me)
}

ols.status.residual.method <<- function( row.cond ){
  
test <- function(){
  
  row.cond <- cnd.bv.Bind.lact.female.pre.ol
  
}  

  if (   !any(row.cond) ) { return (d.reg.in) }  
  

  if ( y.var.reg == "feed_intake_kg_d"  ){ lin.mod <- lm( feed_intake_kg_d ~ bw_kg + adg_kg_day + NDF_nutrition   , data = d.reg.in[ row.cond  ,]  )  }
  if (  y.var.reg == "feed_intake_g_d" ){lin.mod <- lm( feed_intake_g_d ~ bw_kg + adg_kg_day + NDF_nutrition   , data = d.reg.in[ row.cond  ,]  )     }
  
 
  
  predicted <- predict(lin.mod   , data = d.reg.in[  row.cond  ,] )
  actual <- d.reg.in[  row.cond  , y.var.reg ]
  
  resds <- predicted -  actual
  resds.sqd <-  resds ^ 2

  msr <- mean(  resds.sqd)
  
  delta.msr <- resds.sqd / msr
  
  d.reg.in[row.cond,'delta.msr'] <-   delta.msr 
  

  d.reg.in[  row.cond & d.reg.in[,'delta.msr'] > cutoff.ol.s.residual.method   , ol.status.residual.method.var.name] <- TRUE
    
  
  
  return (d.reg.in)
}


ols.status.variable.range.method <<- function( row.cond ){
  
  
  # row.cond <-  cnd.bv.Btau.non.lact.female.pre.ol
  
if ( !any(row.cond) ) { return (d.reg.in) }
  
species <- d.reg.in[ row.cond , 'Species' ][1]
  
for ( v in 1 : length( vars.outlier.ranges ) ){
  
  # v <- 3
  
   var <- vars.outlier.ranges[v]
   
   if ( var == 'is.extensive'  | var == 'is.exotic' ) { next} # SKip since there are no ranges
   
   if (  species %in% species.srs  ) {  min.value  <- outlier.range.minimum.sr[v] ;  max.value <- outlier.range.minimum.sr[v]   }
   if (  species %in% species.cattle  ) {  min.value  <- outlier.range.minimum.bv[v] ;  max.value <- outlier.range.maximum.bv[v]   }
   
   
    
    d.reg.in[  
      
      row.cond & (( d.reg.in[, var] > max.value | d.reg.in[, var] < min.value  ) & !is.na(d.reg.in[, var]) ) 
      
      , ol.status.range.method.var.name ] <- TRUE
    
    
}
  
  return (d.reg.in)

}


gen.gg.valid.data <<- function(   species , breed , phys.stat , sex  ){
  
  test <- function(){
    
    species <- species.cattle
    breed <- 1
    phys.stat <- 1
    sex <- sex.male
    
  }
  

  df <- gen.gg.df.specific( 1 ,  species , breed, phys.stat , sex) 
  
  if (  is.null(df)  ){   df <- gen.gg.df.specific( 2 ,   species , breed, phys.stat, sex)  }
  if (  is.null(df)  ){   df <- gen.gg.df.specific( 3 ,  species , breed, phys.stat , sex)  }
  if (  is.null(df)  ){  return (NULL) }
  
  
  tier.2.unq.lab.1rs <- NA ;   tier.3.unq.lab.1rs <- NA
  
  for (  m in 2 : n.mod.form  ){ 
    
    test <- function(){
      
    m <- 6
      
    }
    
    #  d.reg.out[ , 'is.NULL']
    
    df <- rbind( df , gen.gg.df.specific(m ,  species , breed , phys.stat , sex)  )  
    
    if ( is.null(df)) { next}
    
    tier <- df$mod.tier
    
    if (  m %% 3 == 0 & m == 3 ){ tier.1.unq.lab.1rs <- unique(  df[ df$mod.tier == tier.label.1  , 'col.mod.form.label.r1' ]) ;  all.tiers.unq.lab.1rs <- tier.1.unq.lab.1rs  }
    if (  m %% 3 == 0 & m == 6 ){ tier.2.unq.lab.1rs <- unique(  df[ df$mod.tier == tier.label.2, 'col.mod.form.label.r1' ])  ;  all.tiers.unq.lab.1rs <- cbind( all.tiers.unq.lab.1rs  , tier.2.unq.lab.1rs ) }
    if (  m %% 3 == 0 & m == 9 ){ tier.3.unq.lab.1rs <- unique(  df[ df$mod.tier == tier.label.3 , 'col.mod.form.label.r1' ])  ;  all.tiers.unq.lab.1rs <- cbind( all.tiers.unq.lab.1rs  , tier.3.unq.lab.1rs )}
    
  }
  
   all.tiers.unq.lab.1rs <- c( tier.1.unq.lab.1rs ,tier.2.unq.lab.1rs  , tier.3.unq.lab.1rs ) 
   all.tiers.unq.lab.1rs <-  all.tiers.unq.lab.1rs[ which(  !is.na(all.tiers.unq.lab.1rs))]
   
    df$col.mod.form.label.r1 <- factor(   df$col.mod.form.label.r1 , levels = order.labels(all.tiers.unq.lab.1rs )) 
  
   

   
  return (  df  )
  
  
}

order.labels <<- function(    labels){
  
  # test: labels <- all.tiers.unq.lab.1rs 
  
  label.ids <- as.array( str_sub(labels ,-4,-4))
  
   index.rank.1.tier.1 <- which(label.ids == 'a')     
   index.rank.2.tier.1 <- which(label.ids == 'b')
  index.rank.3.tier.1 <- which(label.ids == 'c')
  
  string.counts <- c()
  for (i in 1:length(label.ids)){   string.counts[i]  <- str_count( labels[i] , '\\*')   }


  
  ordered.labels <- c(  labels[ index.rank.1.tier.1] ,  labels[ index.rank.2.tier.1] ,     labels[ index.rank.3.tier.1] ,      labels[ string.counts == 3 ] , labels[ string.counts == 2 ] , labels[ string.counts == 1  ])
  
  return (ordered.labels)
}

gen.formula.label.1r <<- function(  form.obj ){
  
  function(){
    
    form.obj <- mod.2.sp.lo.ndf 
    
    form.obj <- mod.form
    
  }
  

  form.obj <- Reduce(paste, deparse(  form.obj ))
  
  form.obj <- as.character(  form.obj  ) 
  
  form.list <- strsplit(  form.obj , " ")[[1]]
  
  form.list <-  form.list[ which(form.list != '')]
  
  rhs.c.1 <-  form.list[3]
  rhs.c.2 <- form.list[5]
  rhs.c.3  <- form.list[7]
  rhs.c.4  <- form.list[9]
  rhs.c.5  <- form.list[11]
  rhs.c.6  <- form.list[13]
  
  begin <- '\u0192( '
  subsc.i <<- '\u1D62'
  end <- ' )'
  comma <- ', '
  new.line <- '\n'
  
  
  b1 <- gen.var.alias(  all.x.vars[ which( all.x.vars ==  rhs.c.1 )  ]  )
  
  


  if (  !is.na(rhs.c.2) & !(  rhs.c.2 == vn.unique.exp.id)   ){ b2 <- gen.var.alias(  all.x.vars[ which(  all.x.vars ==  rhs.c.2 )  ] )  }
  if (  !is.na(rhs.c.2) & (  rhs.c.2 == vn.unique.exp.id)   ){ b2 <- str_c("E" ,   subsc.i )     }
  
  
  if (  !is.na(rhs.c.3) & !(  rhs.c.3 == vn.unique.exp.id)   ){ b3 <- gen.var.alias(  all.x.vars[ which(  all.x.vars ==  rhs.c.3 )  ] )  }
  if (  !is.na(rhs.c.3) & (  rhs.c.3 == vn.unique.exp.id)   ){ b3 <- str_c("E" ,   subsc.i ) }
  
  
  if (  !is.na(rhs.c.4) & !(  rhs.c.4 == vn.unique.exp.id)){ b4 <- gen.var.alias(  all.x.vars[ which(  all.x.vars ==  rhs.c.4 )  ] )  }
  if (  !is.na(rhs.c.4) & (  rhs.c.4 == vn.unique.exp.id)){ b4 <- str_c("E" ,   subsc.i ) }
  
  
  if (  !is.na(rhs.c.5) & !(  rhs.c.5 == vn.unique.exp.id)){ b5 <- gen.var.alias(  all.x.vars[ which(  all.x.vars ==  rhs.c.5 )  ] )  }
  if (  !is.na(rhs.c.5) & (  rhs.c.5 == vn.unique.exp.id)){ b5 <- str_c("E" ,   subsc.i )  }
  
  if (  !is.na(rhs.c.6) & !(  rhs.c.6 == vn.unique.exp.id)){ b6 <- gen.var.alias(  all.x.vars[ which(  all.x.vars ==  rhs.c.6 )  ] )  }
  if (  !is.na(rhs.c.6) & (  rhs.c.6 == vn.unique.exp.id)){ b6 <- str_c("E" ,   subsc.i ) }
  

  
  
  
  lab <- paste0(  begin,   b1 )
  
  if (   !is.na(rhs.c.2)  ){  lab <- paste0(  lab , comma , b2 )    }
  if (   !is.na(rhs.c.3)  ){  lab <- paste0(  lab , comma , b3 )    }
  if (   !is.na(rhs.c.4) ){    lab <- paste0(  lab , comma , b4 ) } 
  if (   !is.na(rhs.c.5)  ){  lab <- paste0(  lab , comma , b5 )    }
  if (   !is.na(rhs.c.6)  ){  lab <- paste0(  lab , comma , b6 )    }
  
  
  lab <- paste0(  lab , end )
  
  return.obj <-   lab  #listify( c(  lab.rhs.r.1 ,   lab.rhs.r.2 ,   lab.rhs.r.3 ) )
  
  return( return.obj )
}


return.x.vars <- function(  form.obj , data.set.type ,r ){
  
  # test: form.obj <-  form ; data.set.type <- 'test'  ; r <- 1
  # test: whole sampple ; form.obj <-  form ; data.set.type <- 'whole' ; r <- 3
  
  # form.obj <- form ; data.set.type <- 'valid' ; r <- 1
  
  form.obj <- Reduce(paste, deparse(  form.obj ))

  form.obj <- as.character(  form.obj  ) 
  
  form.list <- strsplit(  form.obj , " ")[[1]]
  
  form.list <-  form.list[ which(form.list != '')]
  
  rhs.c.1 <-  form.list[3]
  rhs.c.2 <- form.list[5]
  rhs.c.3  <- form.list[7]
  rhs.c.4  <- form.list[9]
  rhs.c.5  <- form.list[11]
  
  x.vars.list <- c(  rhs.c.1 )
  
  if (  !is.na(rhs.c.2) ){  x.vars.list <- c( x.vars.list,  rhs.c.2 ) }
  if (  !is.na(rhs.c.3) ){  x.vars.list <- c( x.vars.list,  rhs.c.3 ) }
  if (  !is.na(rhs.c.4) ){  x.vars.list <- c( x.vars.list,  rhs.c.4 ) }
  if (  !is.na(rhs.c.5) ){  x.vars.list <- c( x.vars.list,  rhs.c.5 ) }
  
  
 if (  data.set.type == 'train' | data.set.type == 'test' ){
  
 # intercept.plus.offset <- d.reg.out[r, 'coef.offset.plus.intercept'] 
  intercept <-  d.reg.out[r, vn.coef.train.intercept]   
  
  coef.GRAZ <-  d.reg.out[r, vn.coef.train.GRAZ] 
  coef.EXOT <-  d.reg.out[r, vn.coef.train.EXOT] 
  
  coef.BW.e25 <-  d.reg.out[r, vn.coef.train.bw.e25] 
  coef.BW.sqt <-  d.reg.out[r, vn.coef.train.bw.sqt]
  coef.BW.e75 <-  d.reg.out[r, vn.coef.train.bw.e75]
  coef.BW <-  d.reg.out[r, vn.coef.train.bw]
  coef.BW.sqd <-  d.reg.out[r, vn.coef.train.bw.sqd]
  coef.BW.cbd <-  d.reg.out[r, vn.coef.train.bw.cbd]
  coef.BW.log <-  d.reg.out[r, vn.coef.train.bw.log]
  
  coef.MBW.e25 <-  d.reg.out[r, vn.coef.train.mbw.e25] 
  coef.MBW.sqt <-  d.reg.out[r, vn.coef.train.mbw.sqt]
  coef.MBW.e75 <-  d.reg.out[r, vn.coef.train.mbw.e75]
  coef.MBW <-  d.reg.out[r, vn.coef.train.mbw]
  coef.MBW.sqd <-  d.reg.out[r, vn.coef.train.mbw.sqd]
  coef.MBW.cbd <-  d.reg.out[r, vn.coef.train.mbw.cbd]
  coef.MBW.log <-  d.reg.out[r, vn.coef.train.mbw.log]
  
  coef.BW_fM.e25 <-  d.reg.out[r, vn.coef.train.bw_fM.e25] 
  coef.BW_fM.sqt <-  d.reg.out[r, vn.coef.train.bw_fM.sqt]
  coef.BW_fM.e75 <-  d.reg.out[r, vn.coef.train.bw_fM.e75]
  coef.BW_fM <-  d.reg.out[r, vn.coef.train.bw_fM]
  coef.BW_fM.sqd <-  d.reg.out[r, vn.coef.train.bw_fM.sqd]
  coef.BW_fM.cbd <-  d.reg.out[r, vn.coef.train.bw_fM.cbd]
  coef.BW_fM.log <-  d.reg.out[r, vn.coef.train.bw_fM.log]
  
  coef.ADG.e25 <-  d.reg.out[r, vn.coef.train.ADG.e25] 
  coef.ADG.sqt <-  d.reg.out[r, vn.coef.train.ADG.sqt]
  coef.ADG.e75 <-  d.reg.out[r, vn.coef.train.ADG.e75]
  coef.ADG <-  d.reg.out[r, vn.coef.train.ADG]
  coef.ADG.sqd <-  d.reg.out[r, vn.coef.train.ADG.sqd]
  coef.ADG.cbd <-  d.reg.out[r, vn.coef.train.ADG.cbd]
  coef.ADG.log <-  d.reg.out[r, vn.coef.train.ADG.log]
  
  coef.MY.e25 <-  d.reg.out[r, vn.coef.train.MY.e25] 
  coef.MY.sqt <-  d.reg.out[r, vn.coef.train.MY.sqt]
  coef.MY.e75 <-  d.reg.out[r, vn.coef.train.MY.e75]
  coef.MY <-  d.reg.out[r, vn.coef.train.MY]
  coef.MY.sqd <-  d.reg.out[r, vn.coef.train.MY.sqd]
  coef.MY.cbd <-  d.reg.out[r, vn.coef.train.MY.cbd]
  coef.MY.log <-  d.reg.out[r, vn.coef.train.MY.log]
  
  coef.NDF.e25 <-  d.reg.out[r, vn.coef.train.NDF.e25] 
  coef.NDF.sqt <-  d.reg.out[r, vn.coef.train.NDF.sqt]
  coef.NDF.e75 <-  d.reg.out[r, vn.coef.train.NDF.e75]
  coef.NDF <-  d.reg.out[r, vn.coef.train.NDF]
  coef.NDF.sqd <-  d.reg.out[r, vn.coef.train.NDF.sqd]
  coef.NDF.cbd <-  d.reg.out[r, vn.coef.train.NDF.cbd]
  coef.NDF.log <-  d.reg.out[r, vn.coef.train.NDF.log]
  
  coef.ADF.e25 <-  d.reg.out[r, vn.coef.train.ADF.e25] 
  coef.ADF.sqt <-  d.reg.out[r, vn.coef.train.ADF.sqt]
  coef.ADF.e75 <-  d.reg.out[r, vn.coef.train.ADF.e75]
  coef.ADF <-  d.reg.out[r, vn.coef.train.ADF]
  coef.ADF.sqd <-  d.reg.out[r, vn.coef.train.ADF.sqd]
  coef.ADF.cbd <-  d.reg.out[r, vn.coef.train.ADF.cbd]
  coef.ADF.log <-  d.reg.out[r, vn.coef.train.ADF.log]
  
  coef.CP.e25 <-  d.reg.out[r, vn.coef.train.CP.e25] 
  coef.CP.sqt <-  d.reg.out[r, vn.coef.train.CP.sqt]
  coef.CP.e75 <-  d.reg.out[r, vn.coef.train.CP.e75]
  coef.CP <-  d.reg.out[r, vn.coef.train.CP]
  coef.CP.sqd <-  d.reg.out[r, vn.coef.train.CP.sqd]
  coef.CP.cbd <-  d.reg.out[r, vn.coef.train.CP.cbd]
  coef.CP.log <-  d.reg.out[r, vn.coef.train.CP.log]
  
  coef.EE.e25 <-  d.reg.out[r, vn.coef.train.EE.e25] 
  coef.EE.sqt <-  d.reg.out[r, vn.coef.train.EE.sqt]
  coef.EE.e75 <-  d.reg.out[r, vn.coef.train.EE.e75]
  coef.EE <-  d.reg.out[r, vn.coef.train.EE]
  coef.EE.sqd <-  d.reg.out[r, vn.coef.train.EE.sqd]
  coef.EE.cbd <-  d.reg.out[r, vn.coef.train.EE.cbd]
  coef.EE.log <-  d.reg.out[r, vn.coef.train.EE.log]
  
  coef.Ash.e25 <-  d.reg.out[r, vn.coef.train.Ash.e25] 
  coef.Ash.sqt <-  d.reg.out[r, vn.coef.train.Ash.sqt]
  coef.Ash.e75 <-  d.reg.out[r, vn.coef.train.Ash.e75]
  coef.Ash <-  d.reg.out[r, vn.coef.train.Ash]
  coef.Ash.sqd <-  d.reg.out[r, vn.coef.train.Ash.sqd]
  coef.Ash.cbd <-  d.reg.out[r, vn.coef.train.Ash.cbd]
  coef.Ash.log <-  d.reg.out[r, vn.coef.train.Ash.log]
  
  coef.ADL.e25 <-  d.reg.out[r, vn.coef.train.ADL.e25] 
  coef.ADL.sqt <-  d.reg.out[r, vn.coef.train.ADL.sqt]
  coef.ADL.e75 <-  d.reg.out[r, vn.coef.train.ADL.e75]
  coef.ADL <-  d.reg.out[r, vn.coef.train.ADL]
  coef.ADL.sqd <-  d.reg.out[r, vn.coef.train.ADL.sqd]
  coef.ADL.cbd <-  d.reg.out[r, vn.coef.train.ADL.cbd]
  coef.ADL.log <-  d.reg.out[r, vn.coef.train.ADL.log]
  
  coef.NDF_Dig.e25 <-  d.reg.out[r, vn.coef.train.NDF_Dig.e25] 
  coef.NDF_Dig.sqt <-  d.reg.out[r, vn.coef.train.NDF_Dig.sqt]
  coef.NDF_Dig.e75 <-  d.reg.out[r, vn.coef.train.NDF_Dig.e75]
  coef.NDF_Dig <-  d.reg.out[r, vn.coef.train.NDF_Dig]
  coef.NDF_Dig.sqd <-  d.reg.out[r, vn.coef.train.NDF_Dig.sqd]
  coef.NDF_Dig.cbd <-  d.reg.out[r, vn.coef.train.NDF_Dig.cbd]
  coef.NDF_Dig.log <-  d.reg.out[r, vn.coef.train.NDF_Dig.log]

  coef.DM_Dig.e25 <-  d.reg.out[r, vn.coef.train.DM_Dig.e25] 
  coef.DM_Dig.sqt <-  d.reg.out[r, vn.coef.train.DM_Dig.sqt]
  coef.DM_Dig.e75 <-  d.reg.out[r, vn.coef.train.DM_Dig.e75]
  coef.DM_Dig <-  d.reg.out[r, vn.coef.train.DM_Dig]
  coef.DM_Dig.sqd <-  d.reg.out[r, vn.coef.train.DM_Dig.sqd]
  coef.DM_Dig.cbd <-  d.reg.out[r, vn.coef.train.DM_Dig.cbd]
  coef.DM_Dig.log <-  d.reg.out[r, vn.coef.train.DM_Dig.log]
  
  coef.OM_Dig.e25 <-  d.reg.out[r, vn.coef.train.OM_Dig.e25] 
  coef.OM_Dig.sqt <-  d.reg.out[r, vn.coef.train.OM_Dig.sqt]
  coef.OM_Dig.e75 <-  d.reg.out[r, vn.coef.train.OM_Dig.e75]
  coef.OM_Dig <-  d.reg.out[r, vn.coef.train.OM_Dig]
  coef.OM_Dig.sqd <-  d.reg.out[r, vn.coef.train.OM_Dig.sqd]
  coef.OM_Dig.cbd <-  d.reg.out[r, vn.coef.train.OM_Dig.cbd]
  coef.OM_Dig.log <-  d.reg.out[r, vn.coef.train.OM_Dig.log]
  

  } else if (  data.set.type == 'whole' | data.set.type == 'valid' ){
  
 # intercept.plus.offset <- d.reg.out[r,  vn.coef.ws.offset.plus.intercept] 
    
    intercept <- d.reg.out[r, vn.coef.ws.intercept]
    offset <- d.reg.out[r, vn.coef.ws.offset]
    
    coef.GRAZ <-  d.reg.out[r, vn.coef.ws.GRAZ]  
    coef.EXOT <-  d.reg.out[r, vn.coef.ws.EXOT] 
    
    coef.BW.e25 <-  d.reg.out[r, vn.coef.ws.bw.e25] 
    coef.BW.sqt <-  d.reg.out[r, vn.coef.ws.bw.sqt]
    coef.BW.e75 <-  d.reg.out[r, vn.coef.ws.bw.e75]
    coef.BW <-  d.reg.out[r, vn.coef.ws.bw]
    coef.BW.sqd <-  d.reg.out[r, vn.coef.ws.bw.sqd]
    coef.BW.cbd <-  d.reg.out[r, vn.coef.ws.bw.cbd]
    coef.BW.log <-  d.reg.out[r, vn.coef.ws.bw.log]
    
    coef.MBW.e25 <-  d.reg.out[r, vn.coef.ws.mbw.e25] 
    coef.MBW.sqt <-  d.reg.out[r, vn.coef.ws.mbw.sqt]
    coef.MBW.e75 <-  d.reg.out[r, vn.coef.ws.mbw.e75]
    coef.MBW <-  d.reg.out[r, vn.coef.ws.mbw]
    coef.MBW.sqd <-  d.reg.out[r, vn.coef.ws.mbw.sqd]
    coef.MBW.cbd <-  d.reg.out[r, vn.coef.ws.mbw.cbd]
    coef.MBW.log <-  d.reg.out[r, vn.coef.ws.mbw.log]
    
    coef.BW_fM.e25 <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.e25]   
    coef.BW_fM.sqt <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.sqt]
    coef.BW_fM.e75 <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.e75]
    coef.BW_fM <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat]
    coef.BW_fM.sqd <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.sqd]
    coef.BW_fM.cbd <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.cbd]
    coef.BW_fM.log <-  d.reg.out[r, vn.coef.ws.bw_frac_Mat.log]
    
    
    coef.ADG.e25 <-  d.reg.out[r, vn.coef.ws.ADG.e25] 
    coef.ADG.sqt <-  d.reg.out[r, vn.coef.ws.ADG.sqt]
    coef.ADG.e75 <-  d.reg.out[r, vn.coef.ws.ADG.e75]
    coef.ADG <-  d.reg.out[r, vn.coef.ws.ADG]
    coef.ADG.sqd <-  d.reg.out[r, vn.coef.ws.ADG.sqd]
    coef.ADG.cbd <-  d.reg.out[r, vn.coef.ws.ADG.cbd]
    coef.ADG.log <-  d.reg.out[r, vn.coef.ws.ADG.log]
    
    coef.MY.e25 <-  d.reg.out[r, vn.coef.ws.MY.e25] 
    coef.MY.sqt <-  d.reg.out[r, vn.coef.ws.MY.sqt]
    coef.MY.e75 <-  d.reg.out[r, vn.coef.ws.MY.e75]
    coef.MY <-  d.reg.out[r, vn.coef.ws.MY]
    coef.MY.sqd <-  d.reg.out[r, vn.coef.ws.MY.sqd]
    coef.MY.cbd <-  d.reg.out[r, vn.coef.ws.MY.cbd]
    coef.MY.log <-  d.reg.out[r, vn.coef.ws.MY.log]
    
    coef.NDF.e25 <-  d.reg.out[r, vn.coef.ws.NDF.e25] 
    coef.NDF.sqt <-  d.reg.out[r, vn.coef.ws.NDF.sqt]
    coef.NDF.e75 <-  d.reg.out[r, vn.coef.ws.NDF.e75]
    coef.NDF <-  d.reg.out[r, vn.coef.ws.NDF]
    coef.NDF.sqd <-  d.reg.out[r, vn.coef.ws.NDF.sqd]
    coef.NDF.cbd <-  d.reg.out[r, vn.coef.ws.NDF.cbd]
    coef.NDF.log <-  d.reg.out[r, vn.coef.ws.NDF.log]
    
    coef.ADF.e25 <-  d.reg.out[r, vn.coef.ws.ADF.e25] 
    coef.ADF.sqt <-  d.reg.out[r, vn.coef.ws.ADF.sqt]
    coef.ADF.e75 <-  d.reg.out[r, vn.coef.ws.ADF.e75]
    coef.ADF <-  d.reg.out[r, vn.coef.ws.ADF]
    coef.ADF.sqd <-  d.reg.out[r, vn.coef.ws.ADF.sqd]
    coef.ADF.cbd <-  d.reg.out[r, vn.coef.ws.ADF.cbd]
    coef.ADF.log <-  d.reg.out[r, vn.coef.ws.ADF.log]
    
    coef.CP.e25 <-  d.reg.out[r, vn.coef.ws.CP.e25] 
    coef.CP.sqt <-  d.reg.out[r, vn.coef.ws.CP.sqt]
    coef.CP.e75 <-  d.reg.out[r, vn.coef.ws.CP.e75]
    coef.CP <-  d.reg.out[r, vn.coef.ws.CP]
    coef.CP.sqd <-  d.reg.out[r, vn.coef.ws.CP.sqd]
    coef.CP.cbd <-  d.reg.out[r, vn.coef.ws.CP.cbd]
    coef.CP.log <-  d.reg.out[r, vn.coef.ws.CP.log]
    
    coef.EE.e25 <-  d.reg.out[r, vn.coef.ws.EE.e25] 
    coef.EE.sqt <-  d.reg.out[r, vn.coef.ws.EE.sqt]
    coef.EE.e75 <-  d.reg.out[r, vn.coef.ws.EE.e75]
    coef.EE <-  d.reg.out[r, vn.coef.ws.EE]
    coef.EE.sqd <-  d.reg.out[r, vn.coef.ws.EE.sqd]
    coef.EE.cbd <-  d.reg.out[r, vn.coef.ws.EE.cbd]
    coef.EE.log <-  d.reg.out[r, vn.coef.ws.EE.log]
    
    coef.Ash.e25 <-  d.reg.out[r, vn.coef.ws.Ash.e25] 
    coef.Ash.sqt <-  d.reg.out[r, vn.coef.ws.Ash.sqt]
    coef.Ash.e75 <-  d.reg.out[r, vn.coef.ws.Ash.e75]
    coef.Ash <-  d.reg.out[r, vn.coef.ws.Ash]
    coef.Ash.sqd <-  d.reg.out[r, vn.coef.ws.Ash.sqd]
    coef.Ash.cbd <-  d.reg.out[r, vn.coef.ws.Ash.cbd]
    coef.Ash.log <-  d.reg.out[r, vn.coef.ws.Ash.log]
    
    coef.ADL.e25 <-  d.reg.out[r, vn.coef.ws.ADL.e25] 
    coef.ADL.sqt <-  d.reg.out[r, vn.coef.ws.ADL.sqt]
    coef.ADL.e75 <-  d.reg.out[r, vn.coef.ws.ADL.e75]
    coef.ADL <-  d.reg.out[r, vn.coef.ws.ADL]
    coef.ADL.sqd <-  d.reg.out[r, vn.coef.ws.ADL.sqd]
    coef.ADL.cbd <-  d.reg.out[r, vn.coef.ws.ADL.cbd]
    coef.ADL.log <-  d.reg.out[r, vn.coef.ws.ADL.log]
    
    coef.NDF_Dig.e25 <-  d.reg.out[r, vn.coef.ws.NDF_Dig.e25] 
    coef.NDF_Dig.sqt <-  d.reg.out[r, vn.coef.ws.NDF_Dig.sqt]
    coef.NDF_Dig.e75 <-  d.reg.out[r, vn.coef.ws.NDF_Dig.e75]
    coef.NDF_Dig <-  d.reg.out[r, vn.coef.ws.NDF_Dig]
    coef.NDF_Dig.sqd <-  d.reg.out[r, vn.coef.ws.NDF_Dig.sqd]
    coef.NDF_Dig.cbd <-  d.reg.out[r, vn.coef.ws.NDF_Dig.cbd]
    coef.NDF_Dig.log <-  d.reg.out[r, vn.coef.ws.NDF_Dig.log]
    
    coef.DM_Dig.e25 <-  d.reg.out[r, vn.coef.ws.DM_Dig.e25] 
    coef.DM_Dig.sqt <-  d.reg.out[r, vn.coef.ws.DM_Dig.sqt]
    coef.DM_Dig.e75 <-  d.reg.out[r, vn.coef.ws.DM_Dig.e75]
    coef.DM_Dig <-  d.reg.out[r, vn.coef.ws.DM_Dig]
    coef.DM_Dig.sqd <-  d.reg.out[r, vn.coef.ws.DM_Dig.sqd]
    coef.DM_Dig.cbd <-  d.reg.out[r, vn.coef.ws.DM_Dig.cbd]
    coef.DM_Dig.log <-  d.reg.out[r, vn.coef.ws.DM_Dig.log]
    
    coef.OM_Dig.e25 <-  d.reg.out[r, vn.coef.ws.OM_Dig.e25] 
    coef.OM_Dig.sqt <-  d.reg.out[r, vn.coef.ws.OM_Dig.sqt]
    coef.OM_Dig.e75 <-  d.reg.out[r, vn.coef.ws.OM_Dig.e75]
    coef.OM_Dig <-  d.reg.out[r, vn.coef.ws.OM_Dig]
    coef.OM_Dig.sqd <-  d.reg.out[r, vn.coef.ws.OM_Dig.sqd]
    coef.OM_Dig.cbd <-  d.reg.out[r, vn.coef.ws.OM_Dig.cbd]
    coef.OM_Dig.log <-  d.reg.out[r, vn.coef.ws.OM_Dig.log]
  

  
  } 
  
  x.coefs.list <- c()
  
  if (  !is.na( intercept) ){  x.coefs.list <- c( x.coefs.list ,   intercept )  }
  if (  is.na( intercept) ){  x.coefs.list <- c( x.coefs.list ,   0 )  }
  # if (  !is.na( offset) ){  x.coefs.list <- c( x.coefs.list ,   offset )  }
  
  if (  !is.na( coef.GRAZ ) ){  x.coefs.list <- c( x.coefs.list ,  coef.GRAZ  )  }
  if (  !is.na( coef.EXOT ) ){  x.coefs.list <- c( x.coefs.list ,  coef.EXOT  )  }
  
  if (  !is.na(coef.BW.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.e25 )  }
  if (  !is.na(coef.BW.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.sqt )  }
  if (  !is.na(coef.BW.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.e75 )  }
  if (  !is.na(coef.BW) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW )  }
  if (  !is.na(coef.BW.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.sqd )  }
  if (  !is.na(coef.BW.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.cbd )  }
  if (  !is.na(coef.BW.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW.log )  }
  
  if (  !is.na(coef.MBW.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.e25 )  }
  if (  !is.na(coef.MBW.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.sqt )  }
  if (  !is.na(coef.MBW.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.e75 )  }
  if (  !is.na(coef.MBW) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW )  }
  if (  !is.na(coef.MBW.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.sqd )  }
  if (  !is.na(coef.MBW.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.cbd )  }
  if (  !is.na(coef.MBW.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MBW.log )  }
  
  if (  !is.na(coef.BW_fM.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.e25 )  }
  if (  !is.na(coef.BW_fM.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.sqt )  }
  if (  !is.na(coef.BW_fM.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.e75 )  }
  if (  !is.na(coef.BW_fM) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM )  }
  if (  !is.na(coef.BW_fM.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.sqd )  }
  if (  !is.na(coef.BW_fM.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.cbd )  }
  if (  !is.na(coef.BW_fM.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.BW_fM.log )  }
  
  
  if (  !is.na(coef.ADG.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.e25 )  }
  if (  !is.na(coef.ADG.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.sqt )  }
  if (  !is.na(coef.ADG.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.e75 )  }
  if (  !is.na(coef.ADG) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG )  }
  if (  !is.na(coef.ADG.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.sqd )  }
  if (  !is.na(coef.ADG.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.cbd )  }
  if (  !is.na(coef.ADG.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADG.log )  }
  
  
  
  
  if (  !is.na(coef.MY.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.e25 )  }
  if (  !is.na(coef.MY.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.sqt )  }
  if (  !is.na(coef.MY.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.e75 )  }
  if (  !is.na(coef.MY) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY )  }
  if (  !is.na(coef.MY.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.sqd )  }
  if (  !is.na(coef.MY.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.cbd )  }
  if (  !is.na(coef.MY.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.MY.log )  }
  
  if (  !is.na(coef.NDF.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.e25 )  }
  if (  !is.na(coef.NDF.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.sqt )  }
  if (  !is.na(coef.NDF.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.e75 )  }
  if (  !is.na(coef.NDF) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF )  }
  if (  !is.na(coef.NDF.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.sqd )  }
  if (  !is.na(coef.NDF.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.cbd )  }
  if (  !is.na(coef.NDF.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF.log )  }
  
  
  if (  !is.na(coef.ADF.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.e25 )  }
  if (  !is.na(coef.ADF.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.sqt )  }
  if (  !is.na(coef.ADF.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.e75 )  }
  if (  !is.na(coef.ADF) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF )  }
  if (  !is.na(coef.ADF.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.sqd )  }
  if (  !is.na(coef.ADF.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.cbd )  }
  if (  !is.na(coef.ADF.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADF.log )  }
  
  
  if (  !is.na(coef.CP.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.e25 )  }
  if (  !is.na(coef.CP.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.sqt )  }
  if (  !is.na(coef.CP.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.e75 )  }
  if (  !is.na(coef.CP) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP )  }
  if (  !is.na(coef.CP.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.sqd )  }
  if (  !is.na(coef.CP.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.cbd )  }
  if (  !is.na(coef.CP.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.CP.log )  }
  
  
  if (  !is.na(coef.EE.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.e25 )  }
  if (  !is.na(coef.EE.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.sqt )  }
  if (  !is.na(coef.EE.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.e75 )  }
  if (  !is.na(coef.EE) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE )  }
  if (  !is.na(coef.EE.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.sqd )  }
  if (  !is.na(coef.EE.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.cbd )  }
  if (  !is.na(coef.EE.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.EE.log )  }
  
  
  if (  !is.na(coef.Ash.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.e25 )  }
  if (  !is.na(coef.Ash.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.sqt )  }
  if (  !is.na(coef.Ash.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.e75 )  }
  if (  !is.na(coef.Ash) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash )  }
  if (  !is.na(coef.Ash.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.sqd )  }
  if (  !is.na(coef.Ash.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.cbd )  }
  if (  !is.na(coef.Ash.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.Ash.log )  }
  
  
  if (  !is.na(coef.ADL.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.e25 )  }
  if (  !is.na(coef.ADL.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.sqt )  }
  if (  !is.na(coef.ADL.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.e75 )  }
  if (  !is.na(coef.ADL) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL )  }
  if (  !is.na(coef.ADL.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.sqd )  }
  if (  !is.na(coef.ADL.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.cbd )  }
  if (  !is.na(coef.ADL.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.ADL.log )  }
  
  
  if (  !is.na(coef.NDF_Dig.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.e25 )  }
  if (  !is.na(coef.NDF_Dig.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.sqt )  }
  if (  !is.na(coef.NDF_Dig.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.e75 )  }
  if (  !is.na(coef.NDF_Dig) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig )  }
  if (  !is.na(coef.NDF_Dig.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.sqd )  }
  if (  !is.na(coef.NDF_Dig.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.cbd )  }
  if (  !is.na(coef.NDF_Dig.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.NDF_Dig.log )  }
  
  
  if (  !is.na(coef.DM_Dig.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.e25 )  }
  if (  !is.na(coef.DM_Dig.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.sqt )  }
  if (  !is.na(coef.DM_Dig.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.e75 )  }
  if (  !is.na(coef.DM_Dig) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig )  }
  if (  !is.na(coef.DM_Dig.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.sqd )  }
  if (  !is.na(coef.DM_Dig.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.cbd )  }
  if (  !is.na(coef.DM_Dig.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.DM_Dig.log )  }
  
  
  if (  !is.na(coef.OM_Dig.e25) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.e25 )  }
  if (  !is.na(coef.OM_Dig.sqt) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.sqt )  }
  if (  !is.na(coef.OM_Dig.e75) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.e75 )  }
  if (  !is.na(coef.OM_Dig) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig )  }
  if (  !is.na(coef.OM_Dig.sqd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.sqd )  }
  if (  !is.na(coef.OM_Dig.cbd) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.cbd )  }
  if (  !is.na(coef.OM_Dig.log) ) {  x.coefs.list <- c( x.coefs.list ,  coef.OM_Dig.log )  }
  
  
  # Remove elements of x.vars.list for which no coefficients were estimated
  # if (  is.na(coef.bw)   &  pred.var.BW %in% x.vars.list   ){  x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.BW )  ]  }
 
  
  
  
  
  #   if (  is.na(coef.adg ) & pred.var.ADG %in% x.vars.list  ){    x.vars.list <- x.vars.list[   -which(x.vars.list ==  pred.var.ADG )  ]   }
  # if (  is.na(coef.my ) & pred.var.MY %in% x.vars.list  ){    x.vars.list <- x.vars.list[   -which(x.vars.list ==  pred.var.MY )  ]   }
  
  
  # if (  is.na( coef.ndf )  & pred.var.NDF %in% x.vars.list){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.NDF )  ]}
  # if (  is.na( coef.adf )  & pred.var.ADF %in% x.vars.list){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.ADF )  ]}
  #if (  is.na( coef.adl )  & pred.var.ADL %in% x.vars.list){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.ADL )  ]}
  
  

  # if (  is.na( coef.cp )  & pred.var.CP %in% x.vars.list ){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.CP )  ]}
  #  if (  is.na( coef.ee )  & pred.var.EE %in% x.vars.list ){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.EE )  ]}
  # if (  is.na( coef.ash )  & pred.var.Ash %in% x.vars.list ){    x.vars.list <- x.vars.list[   -which(x.vars.list == pred.var.Ash )  ]}
  
  
  return.object.1 <- listify(    x.vars.list  )
  return.object.2 <- listify(    x.coefs.list )
  return.object.all <- listify( c(return.object.1 ,  return.object.2))
  
  return (  c(return.object.1 ,  return.object.2)  )
}


gen.complete.cases <<- function( id.list , formla ){
  
  # Test function: id.list <-  cur.t.id.list ; formla <- formula 

  formla.list <- all.vars(formla) 

  # Why can this not handle ue.id?
  # all.vars.plus.meta.d <- c(    formla.list , 'ut.id' , 'T.Animals') 
  
  all.vars.plus.meta.d <- c(    
    formla.list 
    , 'ut.id' 
    , 'Sample.size'
    ) 
  
  df.ss <- d.reg.in[  d.reg.in$ut.id %in% id.list , all.vars.plus.meta.d ]
  
  new.id.list <- df.ss[  complete.cases(df.ss)  ,'ut.id' ]
  
  return (  new.id.list  )
  
}


# Export data
reg.d.out <<- function(){ 
  
  cols.not.2.export <- c(
    
    "gbr.model" 
    
    , "all.data"
    ,'r.cond'
   # ,vn.best.tier.w.AIC 
    
  )
  
  cols.fold.sets <- c()

  cols.2.export <- colnames(d.reg.out)[ which( !(colnames(d.reg.out) %in% cols.not.2.export) )  ]
  
  d.export <- d.reg.out[  , cols.2.export ]
  
  
  for (c in 1:ncol(d.export)){
    
    column <- colnames(d.export)[c]
    
    type <- typeof(d.export[,column ])
    
  #  print(paste('',type))
    
    if (type == 'list'){
      
      d.export[,column ] <- as.character(d.export[,column ])
    }
    
    
  }
  
  d.exp.cnd.sp.male <- d.export$species  == "Sheep"  & d.export$sex == 1 
  d.exp.cnd.sp.female <- d.export$species  == "Sheep"  & d.export$sex == 2 
  
  d.exp.cnd.gt.male <- d.export$species  == "Goat"  & d.export$sex == 1 
  d.exp.cnd.gt.female <- d.export$species  == "Goat"  & d.export$sex == 2 
  
  d.exp.cnd.bv.male <- d.export$species  == "Cattle"  & d.export$sex == 1 
  d.exp.cnd.bv.female <- d.export$species  == "Cattle"  & d.export$sex == 2 
  
  
  
  # All data
  d.export.sheep.male.all <- d.export[ d.exp.cnd.sp.male , cols.2.export ]
  d.export.sheep.female.all <- d.export[d.exp.cnd.sp.female  , cols.2.export ]
  
   d.export.goat.male.all <- d.export[   d.exp.cnd.gt.male  , cols.2.export ]
   d.export.goat.female.all <- d.export[   d.exp.cnd.gt.female  , cols.2.export ]
 
  d.export.bv.male.all <- d.export[ d.exp.cnd.bv.male  , cols.2.export ]
  d.export.bv.female.all <- d.export[ d.exp.cnd.bv.female  , cols.2.export ]
    
    
  # Basic performance metrics
  d.export.sheep.male.basic.perf <- d.export.sheep.male.all[ , model.perf.summary.variables.all ]
  d.export.sheep.female.basic.perf <- d.export.sheep.female.all[  , model.perf.summary.variables.all ]
  d.export.goat.male.basic.perf <- d.export.goat.male.all[  , model.perf.summary.variables.all ]
  d.export.goat.female.basic.perf <- d.export.goat.female.all[    , model.perf.summary.variables.all]
  d.export.bv.male.basic.perf <- d.export.bv.male.all[  , model.perf.summary.variables.all ]
  d.export.bv.female.basic.perf <-  d.export.bv.female.all[  , model.perf.summary.variables.all ]
  

  
  # Fold conditions
  d.export.sheep.male.fold.sets <- d.export.sheep.male.all[ ,fold.cond.variables.all ]
  d.export.sheep.female.fold.sets <- d.export.sheep.female.all[ ,fold.cond.variables.all ]
  d.export.goat.male.fold.sets <- d.export.goat.male.all[ ,fold.cond.variables.all ]
  d.export.goat.female.fold.sets <- d.export.goat.female.all[ ,fold.cond.variables.all ]
  d.export.bv.male.fold.sets <- d.export.bv.male.all[ ,fold.cond.variables.all ]
  d.export.bv.female.fold.sets <- d.export.bv.male.all[ ,fold.cond.variables.all ]
  
  # Sub sample conditions
  d.export.sheep.male.sample <- d.export.sheep.male.all[ ,variable.names.sub.sample ]
  d.export.sheep.female.sample <- d.export.sheep.female.all[ ,variable.names.sub.sample ]
  d.export.goat.male.sample <- d.export.goat.male.all[ ,variable.names.sub.sample ]
  d.export.goat.female.sample <- d.export.goat.female.all[ ,variable.names.sub.sample ]
  d.export.bv.male.sample <- d.export.bv.male.all[ ,variable.names.sub.sample ]
  d.export.bv.female.sample <- d.export.bv.female.all[ ,variable.names.sub.sample ]
  
  # Regression coefficients
  d.export.sheep.male.coefs  <- d.export.sheep.male.all[ ,coefficients.variables.all ]
  d.export.sheep.female.coefs <- d.export.sheep.female.all[ ,coefficients.variables.all ]
  d.export.goat.male.coefs  <- d.export.goat.male.all[ ,coefficients.variables.all ]
  d.export.goat.female.coefs <- d.export.goat.female.all[ ,coefficients.variables.all ]
  d.export.bv.male.coefs  <- d.export.bv.male.all[ ,coefficients.variables.all ]
  d.export.bv.female.coefs <- d.export.bv.female.all[ ,coefficients.variables.all ]
  
  # Export to excel
  # All data
  write.xlsx(    d.export.sheep.male.all , str_c(results.out.dir.sp , "reg_out_sheep_male.all.xlsx") )
  write.xlsx( d.export.sheep.female.all , str_c(results.out.dir , "reg_out_sheep_female.all.xlsx"))
  write.xlsx( d.export.goat.male.all, str_c(results.out.dir.gt , "reg_out_goat_male.all.xlsx"))
  write.xlsx( d.export.goat.female.all , str_c(results.out.dir.gt , "reg_out_goat_female.all.xlsx"))
  write.xlsx( d.export.bv.male.all,  str_c(results.out.dir.bv.data ,"reg_out_bv_male.all.xlsx"))
  write.xlsx( d.export.bv.female.all ,  str_c(results.out.dir.bv.data,"reg_out_bv_female.all.xlsx"))
  
  
  # Basic model data
  write.xlsx(    d.export.sheep.male.basic.perf , str_c(results.out.dir.sp , "reg_out_sheep_male_perform_metrics.xlsx") )
  write.xlsx( d.export.sheep.female.basic.perf   , str_c(results.out.dir.sp , "reg_out_sheep_female_perform_metrics.xlsx"))
  write.xlsx(    d.export.goat.male.basic.perf , str_c(results.out.dir.gt , "reg_out_goat_male_perform_metrics.xlsx") )
  write.xlsx( d.export.goat.female.basic.perf    , str_c(results.out.dir.gt , "reg_out_goat_female_perform_metrics.xlsx"))
  write.xlsx(    d.export.bv.male.basic.perf ,  str_c(results.out.dir.bv.data,"reg_out_bv_male_perform_metrics.xlsx") )
  write.xlsx( d.export.bv.female.basic.perf   , str_c(results.out.dir.bv.data,"reg_out_bv_female_perform_metrics.xlsx"))
  
  

  # Fold conditions
  write.xlsx(   d.export.sheep.male.fold.sets , str_c(results.out.dir.sp , "reg_out_sheep_male_fold_sets.xlsx") )
  write.xlsx( d.export.sheep.female.fold.sets , str_c(results.out.dir.sp , "reg_out_sheep_female_fold_sets.xlsx"))
  write.xlsx(   d.export.goat.male.fold.sets , str_c(results.out.dir.gt , "reg_out_goat_male_fold_sets.xlsx") )
  write.xlsx( d.export.goat.female.fold.sets , str_c(results.out.dir.gt , "reg_out_goat_female_fold_sets.xlsx"))
  write.xlsx(   d.export.bv.male.fold.sets ,  str_c(results.out.dir.bv.data,"reg_out_bv_male_fold_sets.xlsx") )
  write.xlsx( d.export.bv.female.fold.sets ,  str_c(results.out.dir.bv.data,"reg_out_bv_female_fold_sets.xlsx"))
  
  # Sample data
  write.xlsx(    d.export.sheep.male.sample  , str_c(results.out.dir.sp , "reg_out_sheep_male_sample.xlsx") )
  write.xlsx( d.export.sheep.female.sample  , str_c(results.out.dir.sp , "reg_out_sheep_female_sample.xlsx"))
  write.xlsx(    d.export.goat.male.sample  , str_c(results.out.dir.gt , "reg_out_goat_male_fsample.xlsx") )
  write.xlsx(  d.export.goat.female.sample , str_c(results.out.dir.gt , "reg_out_goat_female_sample.xlsx"))
  write.xlsx(    d.export.bv.male.sample  ,  str_c(results.out.dir.bv.data,"reg_out_bv_male_sample.xlsx") )
  write.xlsx( d.export.bv.female.sample  ,  str_c(results.out.dir.bv.data,"reg_out_bv_female_sample.xlsx"))
  
  
  
  # Coefficients
  write.xlsx(      d.export.sheep.male.coefs  , str_c(results.out.dir.sp , "reg_out_sheep_male_coefs.xlsx") )
  write.xlsx(  d.export.sheep.female.coefs , str_c(results.out.dir.sp , "reg_out_sheep_female_coefs.xlsx"))
  write.xlsx(    d.export.goat.male.coefs , str_c(results.out.dir.gt , "reg_out_goat_male_coefs.xlsx") )
  write.xlsx(  d.export.goat.female.coefs , str_c(results.out.dir.gt , "reg_out_goat_female_coefs.xlsx"))
  write.xlsx(    d.export.bv.male.coefs , str_c(results.out.dir.bv.data,"reg_out_bv_male_coefs.xlsx") )
  write.xlsx(  d.export.bv.female.coefs ,  str_c(results.out.dir.bv.data,"reg_out_bv_female_coefs.xlsx"))
  
  
  
 
}



gen.var.alias <- function( var ){
  
#  var <- all.x.vars[c(1)]
  
 # print(paste('current var is', var))
  
  if (  str_detect( var , fixed(".")) &  var != 'is.extensive' &  var != 'is.exotic'){
  
  prefx <- substr( var, 1 , (str_length(var)-4)  )
  suffx <- substr( var, (str_length(var)-3) , (str_length(var)) )
  
 
  new.prefx <- form.aliases[ which( all.x.vars == prefx ) ]
  
  if ( suffx %in% c(".e25" ,".sqt"   ,  ".e75" ,".sqd"  , ".cbd", ".mean.s" ,   ".min.max.s" )  ) {
    
  new.suffx <- suffixes.labs[ which(suffixes == suffx ) ]
  new.lab <- str_c(  new.prefx ,  new.suffx )
  
  } else if ( suffx %in% c(".log" )  ) {

    if (suffx == c(".log")){ new.lab <- str_c(  'ln(',  new.prefx,')' ) }
  
  }
  }else { 
    
    new.prefx <- form.aliases[ which( all.x.vars == var ) ]
    
    new.lab <-  new.prefx 
  
  }
  
  return (new.lab)
  
}






assign.best.model.tier <<- function( r.cond  , d.reg.out , tier ){  # Best among all formulae in class
  
  # test: r.cond <-    ss.best.tier.cond  ; tier <- 1

  
  if ( tier == 1 ){   a.cond <- d.reg.out$mod.form == 1  ;  b.cond <- d.reg.out$mod.form == 2 ;  c.cond <- d.reg.out$mod.form == 3    } else {   
    a.cond <- b.cond <-  c.cond <- rep( TRUE, nrow(d.reg.out))  }
  
  
  # Best ranked variant
  rank.1.optim.metric <- max( na.omit(  d.reg.out[   r.cond & a.cond,   optim.metric.ucb ])  )
  rank.1.row.cond <- d.reg.out[,optim.metric.ucb]  ==  rank.1.optim.metric & !is.na( d.reg.out[,optim.metric.ucb]  )  
  
  rank.1.mod.vers <-  d.reg.out[which(  rank.1.row.cond   ) , 'mod.vers']
  rank.1.mod.formula <- d.reg.out[which(  rank.1.row.cond    ) , 'mod.form']
  
  
  # Second best ranked variant
  rank.2.optim.metric  <- max( na.omit(  d.reg.out[ r.cond &   !(d.reg.out$mod.form %in%   rank.1.mod.formula) & b.cond,   optim.metric.ucb ])  )
  rank.2.row.cond <-   r.cond & d.reg.out[,optim.metric.ucb]  ==  rank.2.optim.metric & !is.na( d.reg.out[,optim.metric.ucb]  )   &   !(d.reg.out$mod.form %in%   rank.1.mod.formula)  
  
  rank.2.mod.vers <-  d.reg.out[which(   rank.2.row.cond    ) , 'mod.vers']
  rank.2.mod.formula <- d.reg.out[which(   rank.2.row.cond  ) , 'mod.form']
  
  # Third best ranked variant
  rank.3.optim.metric  <- max( na.omit(  d.reg.out[ r.cond &   !(d.reg.out$mod.form %in%   rank.1.mod.formula)  &  !(d.reg.out$mod.form %in%   rank.2.mod.formula) & c.cond ,   optim.metric.ucb ])  )
  rank.3.row.cond <- d.reg.out[,optim.metric.ucb]  ==  rank.3.optim.metric  & !is.na( d.reg.out[,optim.metric.ucb]  )  
  
  # Assignments
  d.reg.out[    rank.1.row.cond , vn.tier.rank ] <- 1
  d.reg.out[    rank.2.row.cond  , vn.tier.rank ] <- 2
  d.reg.out[    rank.3.row.cond  , vn.tier.rank ] <- 3
  
  
  d.reg.out[rank.1.row.cond , vn.is.best.tier  ] <-  TRUE
  
  d.reg.out[r.cond  , vn.best.tier.w.R2  ] <- d.reg.out[rank.1.row.cond , vn.w.R2.mean ][1] 
  d.reg.out[r.cond , vn.best.tier.w.nRMSE ] <- d.reg.out[rank.1.row.cond , vn.w.nRMSE.mean ][1] 
  d.reg.out[r.cond  , vn.best.tier.w.CCC ] <- d.reg.out[rank.1.row.cond , vn.w.CCC.mean ][1]   
  
  d.reg.out[r.cond  , vn.best.tier.w.R2.ucb  ] <- d.reg.out[rank.1.row.cond , vn.w.R2.ucb][1] 
  
  
  # Add coefficient data here.
  
  return (d.reg.out)
}


assign.best.model <<- function( r.cond  , d.reg.out , optimum.type ){  # Best among all formulae in class
  
  # test: r.cond <- ss.best.glob.cond ; assignment.variable <- vn.best.global ;  optimum.type <- 'formula' 
  
  
  optim.metric <- max( na.omit(  d.reg.out[  r.cond ,   optim.metric.ucb  ] )  )
  
  optim.mod.vers.indx <- which( d.reg.out[,optim.metric.ucb ]  ==  optim.metric    )
  
  optim.mod.vers <-  d.reg.out[optim.mod.vers.indx,  vn.mod.vers ] 
  


  if (  optimum.type == 'global' ) {
    
    best.R2 <- vn.best.global.w.R2
    best.nRMSE <- vn.best.global.w.nRMSE
    best.CCC <- vn.best.global.w.CCC
    best.R2.ucb <- vn.best.global.w.R2.ucb
    
    assignment.label <- vn.best.global
  
  } else if (  optimum.type == 'formula'  ){
    
    best.R2 <- vn.best.hypar.w.R2
    best.nRMSE <- vn.best.hypar.w.nRMSE
    best.CCC <- vn.best.hypar.w.CCC
    best.R2.ucb <- vn.best.hypar.ucb.w.R2
    
    
    assignment.label <- vn.best.in.formula
    
  }
  
  d.reg.out[r.cond, best.R2  ] <- d.reg.out[optim.mod.vers.indx, vn.w.R2.mean ][1] 
  d.reg.out[r.cond,    best.nRMSE] <- d.reg.out[optim.mod.vers.indx, vn.w.nRMSE.mean ][1] 
  d.reg.out[r.cond , best.CCC ] <- d.reg.out[optim.mod.vers.indx, vn.w.CCC.mean ][1]   
  d.reg.out[r.cond,   best.R2.ucb ] <- d.reg.out[optim.mod.vers.indx, vn.w.R2.ucb ][1] 

  
  d.reg.out[optim.mod.vers.indx,  assignment.label ] <-  TRUE
  
  
  return (d.reg.out)
}



xtract.x.vars <<- function( formula   ){
  
  # test: formula <- form 
  
  formula <- Reduce(paste, deparse(   formula))
  
  # typeof(form.obj)
  
  formula <- as.character(   formula  ) 
  
  
 # formula[ which(formula  == "\"")]
  
  
 # form.x.vars  <- formula[ which(formula  != '' & formula  != '+' & formula  !=  y.var & formula  != '~')]
  
#  Reduce(paste, deparse(   form.x.vars))
  
  
  #strsplit(  form.x.vars , "  ")[[1]]
  
  form.list <- strsplit(  formula , " ")[[1]]
  
  form.x.vars <- form.list[ which( form.list  != '' & form.list != '+' & form.list  !=  y.var.reg & form.list  != '~' & form.list  != y.var.reg )]
  
  
 # form.rhs <- form.list[c(3:length(form.list))]
 # form.x.vars <-  form.rhs[ which(form.rhs != '' & form.rhs != '+')]
  
  
  return (form.x.vars)
  
  
}


extract.ordered.vars <<- function( variable , model , mc){
  
  # test: model <- model ; mc <- 1  ; variable <-  "is.extensive"
  
  var.names <- listify.coef.names(model , mc)
  
  var.names.ordered <- c()
  
  var.e25 <-  str_c(variable ,'.e25' )
  var.sqt <-  str_c(variable ,'.sqt' )
  var.e75 <-  str_c(variable ,'.e75' )
  var.sqd <-  str_c(variable ,'.sqd' )
  var.cbd <-  str_c(variable ,'.cbd' )
  var.log <-  str_c(variable ,'.log' )

  if (   any( var.names == variable ) )  { var.names.ordered[1] <- var.names[which(str_detect(var.names , variable ))]
  } else { var.names.ordered[1] <- NA }
  
  if (   any( na.omit(str_detect(var.names ,  var.e25 ) )  )  ){ var.names.ordered[2] <- var.names[which(str_detect(var.names ,  var.e25  ))]
  } else { var.names.ordered[2] <- NA }
  
  if (   any(  na.omit(str_detect(var.names ,   var.sqt))  )  ){ var.names.ordered[3] <- var.names[which(str_detect(var.names ,   var.sqt))]
  } else { var.names.ordered[3] <- NA }
  
  if (   any( na.omit(str_detect(var.names ,   var.e75) )  )  ){ var.names.ordered[4] <- var.names[which(str_detect(var.names ,   var.e75 ))]
  } else { var.names.ordered[4] <- NA }
  
  if (   any( na.omit(str_detect(var.names ,  var.sqd) )  )  ){ var.names.ordered[5] <- var.names[which(str_detect(var.names ,  var.sqd ))]
  } else { var.names.ordered[5] <- NA }
  
  if (   any( na.omit(str_detect(var.names ,  var.cbd) )  )  ){ var.names.ordered[6] <- var.names[which(str_detect(var.names ,  var.cbd ))]
  } else { var.names.ordered[6] <- NA }
  
  if (   any( na.omit(str_detect(var.names ,  var.log) )  )  ){ var.names.ordered[7] <- var.names[which(str_detect(var.names ,  var.log ))]
  } else { var.names.ordered[7] <- NA }
  
  return (    var.names.ordered   )
  
}




gb.boostrap.se <- function(  bs.d.reg.ina , bs.form , mod.vers , mod.vers.form.condition  , anim.samp   , k ){
  
  
if (   !compute.GBR.SEs ){  return ( d.reg.out ) }
  
# Test: bs.d.reg.ina <- all.data  ; bs.form <- formula ; mod.vers <- d.reg.out[r, 'mod.vers'] ; mod.vers.form.condition <- mod.vers.form.condition ; anim.samp <- total.animal.sample

  
num.obsvs <- nrow(bs.d.reg.ina)  
  
for (x in 1 : num.boostraps ){

# test: x <- 1
  
if (x == 1){ bs.dat <-  data.frame(matrix(NA, nrow = num.boostraps) ) ; bs.dat[, c(vns.coef.bs.All) ] <- NA  }

bs.dat[x ,'iter'] <- x 

bs.dat.r.cond <- (bs.dat$iter == x & !is.na(bs.dat$iter ))
x.vars.se <- NULL


# Re-sample
bs.d.reg.ina.resampled <- bs.d.reg.ina[sample(nrow(bs.d.reg.ina), size =  num.obsvs , replace = TRUE), ]

# Run model
bs.model.return <- gen.reg.model(bs.d.reg.ina.resampled  , bs.form , mod.vers ) 

bs.model <- de.listify(  bs.model.return )[[1]]


# Extract coefficients
bs.model.offset <- as.numeric(   bs.model$offset  )  

bs.x.vars <- coef( bs.model  )  

bs.x.vars.re <- x.vars[ which( str_detect( names(  bs.x.vars) , 'ue.'))  ]

# --- Define coefficient values from model output

ordered.var.names.Int <- extract.ordered.vars( pred.var.Intercept ,    bs.model , mc )


intercept.coef <- as.numeric(  bs.x.vars[ ordered.var.names.Int[1] ]  ) 
offset.coef <- as.numeric(   bs.model.offset   )


bs.dat[x ,'intercept'] <-   intercept.coef 
bs.dat[x ,'offset'] <-        offset.coef

bs.dat  <-    extract.coefficients(  bs.dat , 'boot' ,    bs.model , mc , bs.dat.r.cond , bs.x.vars , x.vars.se , NULL , anim.samp )


}



#' Store standard deviation of coefficients in main dataframe, 
#' under standard error variable names

for (main.var in c(  pred.var.GRAZ , pred.var.EXOT , pred.var.BW , pred.var.MBW , pred.var.BW.fM , pred.var.MY , pred.var.ADG , pred.var.NDF , pred.var.ADF , pred.var.CP , pred.var.EE , pred.var.Ash , pred.var.ADL ,   pred.var.NDF_Dig , pred.var.OM_Dig , pred.var.DM_Dig  ,pred.var.DM)) {
  
  
  # test: main.var <- pred.var.GRAZ
  # ordered.var.names <- extract.ordered.vars(  main.var , model, mc)
  
if ( main.var == pred.var.GRAZ) {  var.list <-  vn.coef.bs.GRAZ   ; coef.se.var.list <- vn.coef.se.ws.GRAZ
} else if ( main.var == pred.var.EXOT) {  var.list <-  vn.coef.bs.EXOT   ; coef.se.var.list <- vn.coef.se.ws.EXOT
} else if ( main.var == pred.var.BW) {  var.list <-  vns.coef.bs.BW   ; coef.se.var.list <- vns.coef.se.ws.BW 
} else if(main.var == pred.var.MBW) { var.list <- vns.coef.bs.MBW  ; coef.se.var.list <- vns.coef.se.ws.MBW
} else if(main.var == pred.var.BW.fM) { var.list <- vns.coef.bs.BW_fM  ; coef.se.var.list <- vns.coef.se.ws.BW_fM
} else if(main.var == pred.var.MY ) { var.list <- vns.coef.bs.MY ; coef.se.var.list <- vns.coef.se.ws.MY
} else if(main.var == pred.var.ADG) { var.list <- vns.coef.bs.ADG  ; coef.se.var.list <- vns.coef.se.ws.ADG
} else if(main.var == pred.var.NDF) {var.list <- vns.coef.bs.NDF ; coef.se.var.list <-  vns.coef.se.ws.NDF
} else if(main.var == pred.var.ADF) {var.list <- vns.coef.bs.ADF ; coef.se.var.list <- vns.coef.se.ws.ADF
}else if(main.var == pred.var.CP) {var.list <- vns.coef.bs.CP   ; coef.se.var.list <- vns.coef.se.ws.CP 
}else if(main.var == pred.var.EE) {var.list <- vns.coef.bs.EE ; coef.se.var.list <- vns.coef.se.ws.EE
}else if(main.var == pred.var.Ash) {var.list <- vns.coef.bs.Ash  ;  coef.se.var.list <- vns.coef.se.ws.Ash
}else if(main.var == pred.var.ADL) {var.list <- vns.coef.bs.ADL  ;  coef.se.var.list <- vns.coef.se.ws.ADL


}  else if(main.var == pred.var.NDF_Dig) {var.list <- vns.coef.bs.NDF_Dig;  coef.se.var.list <- vns.coef.se.ws.NDF_Dig
}   else if(main.var == pred.var.OM_Dig) {var.list <- vns.coef.bs.OM_Dig ;  coef.se.var.list <- vns.coef.se.ws.OM_Dig
}   else if(main.var == pred.var.DM_Dig) {var.list <- vns.coef.bs.DM_Dig ;  coef.se.var.list <- vns.coef.se.ws.DM_Dig
}   else if(main.var == pred.var.DM) {var.list <- vns.coef.bs.DM;  coef.se.var.list <- vns.coef.se.ws.DM
}
  
  
  for (  v in  1: ( length(var.list) )  ){
    
    
    
    # v <- 1
    var <-  var.list[v]
    
    if ( str_detect( var , '.recip')){  next    }
    
    sd <-  sd(  na.omit(bs.dat[, var ] )) 
    sd <- round( sd , rd.decs.SEs )
    
    d.reg.out[mod.vers.form.condition , coef.se.var.list[v] ] <-   sd 
  }
}

mean.intercept <- mean(  na.omit( bs.dat$intercept )   )
mean.offset <- mean(  na.omit( bs.dat$offset )   )

sd.intercept <- sd( na.omit(bs.dat$intercept ))
sd.offset <- sd( na.omit( bs.dat$offset ))

if ( !is.na(mean.intercept) & !is.na(sd.intercept)) { sign.intercept <- stat.significance( mean.intercept , sd.intercept , anim.samp  ,  k  , FALSE)  } else {  sign.intercept  <- NA }
if ( !is.na(mean.offset) & !is.na(sd.offset)) { sign.offset <- stat.significance( mean.offset  , sd.offset , anim.samp  ,  k , FALSE)  } else {  sign.offset  <- NA }


d.reg.out[mod.vers.form.condition , vn.coef.se.ws.intercept  ] <- sd.intercept 
d.reg.out[mod.vers.form.condition , vn.coef.se.ws.offset ] <- sd.offset

d.reg.out[mod.vers.form.condition , vn.coef.sign.ws.intercept  ] <- sign.intercept 
d.reg.out[mod.vers.form.condition , vn.coef.sign.ws.offset ] <- sign.offset

return (d.reg.out)


}



stat.significance <<- function( coef, se , anim.samp , k  , omit.ns){
  
  
  test <- function(){
    
    coef <- 3.7
    se <-   .4
    
  }
  
  # range.90.pca <- SE.scalar.90.pci * se
  # range.95.pca <- SE.scalar.95.pci * se
  # range.99.pca <- SE.scalar.99.pci * se
  
  # sign <- ifelse( !between(  0 , ( coef - range.90.pca ) , ( coef + range.90.pca  ) ) , 90 , 0)
  
  
  if (  coef == 0   ) { if ( !omit.ns) {  return ('ns' ) } else { return ('')}}
  
  t.stat <-  abs( coef)  / se 
  
  #   t.stat <-  -6.3	/ 3.9

  df <- anim.samp - k
  
  p.value <- 2 * pt(  abs( t.stat)  , df = df, lower.tail = FALSE)
  
  
  # if (sign == 90){ sign <- ifelse( !between(0, ( coef - range.90.pca ), ( coef + range.90.pca  ) ), 95 , 0) }
  # if (sign == 95){ sign <-  ifelse( !between(0, ( coef - range.90.pca ), ( coef + range.90.pca  ) ), 99 , 0)}
  
  if ( p.value > 0.1000  ){ if( !omit.ns) { stars <- 'ns'  } else { stars <- ''}}
  if (  p.value < 0.1000 ){  stars <- '*'  }
  if (  p.value < 0.05000 ){  stars <- '**'  }
  if (  p.value < 0.0100 ){  stars <- '***'  }
  
  return (  stars  )
  
}

assign.sign <<- function( data , r ){
  
  
  # test: r <- r ; data <- d.reg.out
  
  data$ws.coef.se.bw_kg
  
  
  
  
  
  
  
  
}


gen.gg.model.label <<- function( breed, phys.stat , sex ,rank , cur.mod , mc, omit.mc ){
  
  # test: breed <- 2 ;  sex <- sex.male ; rank <- 3; cur.mod <- 6 ; mc <- 1
  
  # STRATA LABEL
  
  # Breed
  if ( length(breed.indig) > 1){ strata.lab <- ''   
  } else if ( breed == breed.indig){   strata.lab <- 'Bos-i_'   
  } else if ( breed == breed.cbred){   strata.lab <- 'Exot_'   }
  
  # Phys status
  if ( sex == 1 & phys.stat == 1 ){   strata.lab <- str_c(  strata.lab , 'Castr_' )  }
  if ( sex == 1 & phys.stat == 2 ){   strata.lab <- str_c(  strata.lab , 'Intct_' )  }
  
  if ( sex == 2 & phys.stat == 1 ){   strata.lab <- str_c(  strata.lab , 'Lact_' )  }
  if ( sex == 2 & phys.stat == 2 ){   strata.lab <- str_c(  strata.lab , 'Non-lact_' )  }
  

  # Sex
  if ( sex == sex.male ){   strata.lab <- str_c(  strata.lab , 'Ml: ' )  }
  if ( sex == sex.female){   strata.lab <- str_c(  strata.lab , 'Fe: ' )  }
  
  
 
  # Define tier (1 to 3) 
  if (cur.mod %in%  c(1,2,3) ){  mod.lab <- "1" ; tier <- 1  }
  if (cur.mod %in%  c(4,5,6) ){  mod.lab <- "2" ; tier <- 2 }
  if (cur.mod %in%  c(7,8,9) ){  mod.lab <- "3" ; tier <- 3}
  
  if ( tier == 1){
  if ( rank == 1){    mod.lab  <- str_c( mod.lab , "a") }
  if ( rank  == 2){   mod.lab <- str_c( mod.lab , "b") }
  if ( rank == 3){   mod.lab  <- str_c( mod.lab , "c") }
  }
  
  # Add model class as suffix (after dash '-)
  if ( !omit.mc ){
  if (  mc == model.class.GBR ){     mod.lab <- str_c( mod.lab , "-GB")  }
  if (  mc == model.class.ME  ){    mod.lab <- str_c( mod.lab , "-ME")  }
  }
  
  # Define rank within tier (1 to 3)
  
  if ( tier != 1){
  if ( rank == 1){    mod.lab  <- str_c( mod.lab , "***") }
  if ( rank  == 2){   mod.lab <- str_c( mod.lab , "**") }
  if ( rank == 3){   mod.lab  <- str_c( mod.lab , "*") }
  } 
  
  label <- str_c( strata.lab , mod.lab )
  
  return (label)
}

extract.coefficients <<- function( data, sample , model, mc , row.cond , x.vars , x.vars.se , VIF.dat , anim.samp ){
  
  
  if (FALSE){
    
  # sample <- 'whole' ; mc <- 1 ; model <- ws.model ; row.cond <- mod.vers.form.condition ; data <- d.reg.out ; VIF.dat <- VIF.dat  ; anim.samp <- total.animal.sample 
  
  #  data <- bs.dat  ; sample <- 'boot'  ;  model <-  bs.model  ; mc <- mc  ; row.cond <- bs.dat.r.cond  ; x.vars <- bs.x.vars  ; x.vars.se <- x.vars.se  ; VIF.dat  <-  NULL 
  
  #train test
  data <-  d.reg.out ; sample <- 'train' ; model <- model ; mc <- mc ;  row.cond <- mod.vers.form.condition ; x.vars <- x.vars ; x.vars.se <- x.vars.se ; VIF.dat  <- VIF.dat ; anim.samp <- total.animal.sample 
  
  }
  
  k <- length(  x.vars  )
  
  for (  main.var in pred.vars  ) {
    
    # test: main.var <-  pred.vars[3]
    
    # ordered.var.names <- extract.ordered.vars(  main.var , model , mc)
    
    # print(paste('running variable' ,main.var ))
    
    if ( main.var == pred.var.GRAZ ) {  var.list <-  pred.var.GRAZ  ; coef.se.var.list <- vn.coef.se.ws.GRAZ  ; vif.vars <- vn.VIF.GRAZ    ; if (sample == 'whole'){ coef.var.list <- vn.coef.ws.GRAZ  ; sign.var.list <- vn.coef.sign.ws.GRAZ  } else if (sample == "boot"){ coef.var.list <- vn.coef.bs.GRAZ  } else if (sample == "train"){ coef.var.list <- vn.coef.train.GRAZ  }
    } else if ( main.var == pred.var.EXOT ) {  var.list <-  pred.var.EXOT  ; coef.se.var.list <- vn.coef.se.ws.EXOT  ; vif.vars <- vn.VIF.EXOT    ; if (sample == 'whole'){ coef.var.list <- vn.coef.ws.EXOT  ; sign.var.list <- vn.coef.sign.ws.EXOT  } else if (sample == "boot"){ coef.var.list <- vn.coef.bs.EXOT  } else if (sample == "train"){ coef.var.list <- vn.coef.train.EXOT  }
    
    } else if ( main.var == pred.var.BW ) {  var.list <-  v.list.BW ; coef.se.var.list <- vns.coef.se.ws.BW  ; vif.vars <- vn.VIF.bw    ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.BW  ; sign.var.list <- vns.coef.sign.ws.BW  } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.BW  } else if (sample == "train"){ coef.var.list <- vns.coef.train.BW  }
    } else if ( main.var == pred.var.MBW) {  var.list <-  v.list.MBW ; coef.se.var.list <- vns.coef.se.ws.MBW  ; vif.vars <- vn.VIF.mbw    ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.MBW ; sign.var.list <- vns.coef.sign.ws.MBW  } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.MBW  } else if (sample == "train"){ coef.var.list <- vns.coef.train.MBW  }
    } else if ( main.var == pred.var.BW.fM  ) {  var.list <-  v.list.BW.fM ; coef.se.var.list <- vns.coef.se.ws.BW_fM  ; vif.vars <- vn.VIF.bw_fM   ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.BW_fM ; sign.var.list <- vns.coef.sign.ws.BW_frac_Mat  } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.BW_fM  } else if (sample == "train"){ coef.var.list <- vns.coef.train.BW_fM  }
    } else if ( main.var == pred.var.ADG ) { var.list <- v.list.ADG ; coef.se.var.list <- vns.coef.se.ws.ADG  ; vif.vars <- vn.VIF.ADG  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.ADG ; sign.var.list <- vns.coef.sign.ws.ADG } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.ADG } else if (sample == "train"){ coef.var.list <- vns.coef.train.ADG  }
    } else if ( main.var == pred.var.MY ) { var.list <- v.list.MY ; coef.se.var.list <- vns.coef.se.ws.MY ; vif.vars <- vn.VIF.MY  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.MY ; sign.var.list <- vns.coef.sign.ws.MY} else if (sample == "boot"){ coef.var.list <- vns.coef.bs.MY } else if (sample == "train"){ coef.var.list <- vns.coef.train.MY  }
    } else if ( main.var == pred.var.GES ) { var.list <- v.list.GES ; coef.se.var.list <- vns.coef.se.ws.GES  ; vif.vars <- vn.VIF.GES  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.GES ; sign.var.list <- vns.coef.sign.ws.GES } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.GES } else if (sample == "train"){ coef.var.list <- vns.coef.train.GES  }
    } else if ( main.var == pred.var.NDF ) {var.list <- v.list.NDF ;  coef.se.var.list <- vns.coef.se.ws.NDF ; vif.vars <- vn.VIF.NDF  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.NDF ; sign.var.list <- vns.coef.sign.ws.NDF } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.NDF } else if (sample == "train"){ coef.var.list <- vns.coef.train.NDF  }
    } else if ( main.var == pred.var.ADF ) {var.list <- v.list.ADF ; coef.se.var.list <- vns.coef.se.ws.ADF ; vif.vars <- vn.VIF.ADF  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.ADF  ; sign.var.list <- vns.coef.sign.ws.ADF } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.ADF } else if (sample == "train"){ coef.var.list <- vns.coef.train.ADF  }
    }else if ( main.var == pred.var.CP ) {var.list <- v.list.CP ; coef.se.var.list <- vns.coef.se.ws.CP  ; vif.vars <- vn.VIF.CP  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.CP ; sign.var.list <- vns.coef.sign.ws.CP } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.CP } else if (sample == "train"){ coef.var.list <- vns.coef.train.CP  }
    }else if ( main.var == pred.var.EE ) {var.list <- v.list.EE ; coef.se.var.list <- vns.coef.se.ws.EE  ; vif.vars <- vn.VIF.EE  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.EE ; sign.var.list <- vns.coef.sign.ws.EE } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.EE } else if (sample == "train"){ coef.var.list <- vns.coef.train.EE }
    }else if ( main.var == pred.var.Ash ) {var.list <- v.list.Ash ; coef.se.var.list <- vns.coef.se.ws.Ash ; vif.vars <- vn.VIF.Ash  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.Ash  ; sign.var.list <- vns.coef.sign.ws.Ash } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.Ash } else if (sample == "train"){ coef.var.list <- vns.coef.train.Ash  }
    }else if ( main.var == pred.var.ADL ) {var.list <- v.list.ADL ; coef.se.var.list <- vns.coef.se.ws.ADL  ; vif.vars <- vn.VIF.ADL  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.ADL ; sign.var.list <- vns.coef.sign.ws.ADL } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.ADL } else if (sample == "train"){ coef.var.list <- vns.coef.train.ADL  }

    }else if( main.var == pred.var.NDF_Dig) {var.list <- v.list.NDF.dig ; coef.se.var.list <- vns.coef.se.ws.NDF_Dig  ; vif.vars <- vn.VIF.NDF_Dig  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.NDF_Dig } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.NDF_Dig } else if (sample == "train"){ coef.var.list <- vns.coef.train.NDF_Dig  }
    }else if( main.var == pred.var.OM_Dig ) {var.list <- v.list.OM.dig ;  coef.se.var.list <- vns.coef.se.ws.OM_Dig ; vif.vars <- vn.VIF.OM_Dig ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.OM_Digest  } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.OM_Dig } else if (sample == "train"){ coef.var.list <- vns.coef.train.OM_Dig  }
    }else if( main.var == pred.var.DM_Dig ) {var.list <- v.list.DM.dig ;  coef.se.var.list <- vns.coef.se.ws.DM_Dig  ; vif.vars <- vn.VIF.DM_Dig  ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.DM_Digest } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.DM_Dig } else if (sample == "train"){ coef.var.list <- vns.coef.train.DM_Dig  }
    }else if( main.var == pred.var.DM ) { var.list <- v.list.DM  ; coef.se.var.list <- vns.coef.se.ws.DM  ; vif.vars <- vn.VIF.DM ; if (sample == 'whole'){ coef.var.list <- vns.coef.ws.DM } else if (sample == "boot"){ coef.var.list <- vns.coef.bs.DM } else if (sample == "train"){ coef.var.list <- vns.coef.train.DM  }
    } 
    
      
    # Assign VIF value
    if ( length(VIF.dat) > 1 ){
    if (  sample == 'whole' ) {  
      
    # Update the vif vars set below to include variables for all transformations
    if (  mc == model.class.GBR ) { if (main.var %in%   VIF.dat$Variables    ) { data[ row.cond , vif.vars[1]] <-  round( VIF.dat[ VIF.dat$Variables == main.var , 'VIF' ] , rd.decs.VIF  ) }}
    if (   mc == model.class.ME ) { if ( main.var %in%   names(VIF.dat)   ) { data[ row.cond , vif.vars[1]] <-  round( as.numeric(VIF.dat[ main.var ]) , rd.decs.VIF  ) }}
    
    }}  
      
      
    for (  v in  1 : ( length(var.list)  )  ){
      
      
      # v <- 1
      var <-  var.list[v]
      
      if (length(var) == 0){ next}
      if (var == 'offset' | var == 'intercept' |  str_detect( var , 'recip')) { next}
      
      # Assign VIF value
      if ( length(VIF.dat) > 1 ){
        if (  sample == 'whole' ) {  
          
          if (  mc == model.class.GBR ) { if (var %in%   VIF.dat$Variables    ) { data[ row.cond , vif.vars[]] <-  round( VIF.dat[ VIF.dat$Variables == var, 'VIF' ] , rd.decs.VIF  ) }}
          if (   mc == model.class.ME ) { if ( var %in%   names(VIF.dat)   ) { data[ row.cond , vif.vars[]] <-  round( as.numeric(VIF.dat[ main.var ]) , rd.decs.VIF  ) }}
          
        }}
      
      coef <- as.numeric(   x.vars[     var  ]   )[1]
      coef <- round( coef , rd.decs.coefs )

      data[ row.cond  , coef.var.list[v] ] <-  coef
      
      coef.se <- data[  row.cond , coef.se.var.list[v] ][1]
      
  
      if (  mc == model.class.ME  ){
        
        coef.se <- as.numeric(   x.vars.se[   var ]   )[1]
        coef.se <- round( coef.se, rd.decs.SEs )
        
      data[ row.cond  , coef.se.var.list[v] ] <- coef.se
      

      }
      
      
      if (  sample == 'whole' &  !( mc == model.class.GBR   & !compute.GBR.SEs  ) ){ 
        
        
      if (   ( length(coef.se ) > 0 )   )  {
      if ( !( is.na(coef.se)  | is.na(coef) ) ){  
        
        sign <- stat.significance(  coef , coef.se , anim.samp , k , FALSE)
     
       }  else {   sign <- ''  }
      } 
      
      data[ row.cond  , sign.var.list[v] ] <-  sign
      
      }
       
    }
    
   
    
  }
  
  
  return (data)
  
}

list.sample.conds <<- function( phys.stat.merge ){  
  
  conds.all <- c()
  
  if (  phys.stat.merge   ){ 
    

  
  cond.Bind.male <- ( cnd.bv.Bind.castr.male |  cnd.bv.Bind.non.castr.male )
  
  
  conds.all[1] <- listify( cond.Bind.male   )
  
  
  if (n.sexes == 2) { conds.all[length(conds.all) +1 ] <- listify( ( cnd.bv.Bind.lact.female  |  cnd.bv.Bind.non.lact.female )    )
  } 
  
  if (  n.breeds== 2  ) { 
    
    conds.all[length(conds.all) +1 ] <- listify( cnd.bv.Btau.castr.male |  cnd.bv.Btau.non.castr.male   )
    
    if (n.sexes == 2) { conds.all[length(conds.all) +1 ] <- listify( ( cnd.bv.Btau.lact.female  |  cnd.bv.Btau.non.lact.female )  )
    } 
    
  } 
  
  } else {
    
  
    conds.all[1] <- listify( ( cnd.bv.Bind.castr.male   )    )
    
    conds.all[length(conds.all) +1] <- listify( ( cnd.bv.Bind.non.castr.male )    )
    
    
    if (n.sexes == 2) { 
      
      conds.all[length(conds.all) +1 ] <- listify( (  cnd.bv.Bind.lact.female  )    )
      conds.all[length(conds.all) +1 ] <- listify( (   cnd.bv.Bind.non.lact.female  )    )
      
      
        } 
    
    if (  n.breeds == 2  ) { 
      
      
      conds.all[length(conds.all) +1 ] <- listify( ( cnd.bv.Btau.castr.male   )    )
      conds.all[length(conds.all) +1 ] <- listify( (  cnd.bv.Btau.non.castr.male )    )
      
      
      
      if (n.sexes == 2) { 
        
        conds.all[length(conds.all) +1 ] <- listify( ( cnd.bv.Btau.lact.female )    )
        conds.all[length(conds.all) +1 ] <- listify( (  cnd.bv.Btau.non.lact.female )    )
        
        
        
          } 
      
    } 
    
    
  }
  
  return ( conds.all )
  
}

get_lower_tri <<- function(cormat){
  cormat[upper.tri(cormat)] <- NA
  return(cormat)
}

gen.dat.out <<- function(){
  dat.out <-  data.frame(
    species = NA
  )
  return (dat.out)}



duplicate.formulae <<- function(  ){
  
  
ME.mod.1.bv.Bind.castr.male <<-  GBR.mod.1.bv.Bind.castr.male <<- as.formula(   feed_intake_kg_d ~ bw_kg   )
ME.mod.2.bv.Bind.castr.male <<- GBR.mod.2.bv.Bind.castr.male <<- as.formula(   feed_intake_kg_d ~  bw_kg   + adg_kg_day      )
ME.mod.3.bv.Bind.castr.male <<- GBR.mod.3.bv.Bind.castr.male <<- as.formula(  feed_intake_kg_d  ~  bw_kg   + BW_frac_Mat  + adg_kg_day     )



GBR.mod.1.bv.Btau.castr.male  <<- GBR.mod.1.bv.Btau.non.castr.male  <<- GBR.mod.1.bv.Bind.non.castr.male  <<- GBR.mod.1.bv.Bind.castr.male  
GBR.mod.2.bv.Btau.castr.male  <<- GBR.mod.2.bv.Btau.non.castr.male  <<- GBR.mod.2.bv.Bind.non.castr.male  <<- GBR.mod.2.bv.Bind.castr.male 
GBR.mod.3.bv.Btau.castr.male  <<- GBR.mod.3.bv.Btau.non.castr.male  <<- GBR.mod.3.bv.Bind.non.castr.male  <<- GBR.mod.3.bv.Bind.castr.male 

ME.mod.1.bv.Btau.castr.male  <<- ME.mod.1.bv.Btau.non.castr.male  <<- ME.mod.1.bv.Bind.non.castr.male  <<- GBR.mod.1.bv.Bind.castr.male  
ME.mod.2.bv.Btau.castr.male  <<- ME.mod.2.bv.Btau.non.castr.male  <<- ME.mod.2.bv.Bind.non.castr.male  <<- GBR.mod.2.bv.Bind.castr.male 
ME.mod.3.bv.Btau.castr.male  <<- ME.mod.3.bv.Btau.non.castr.male  <<- ME.mod.3.bv.Bind.non.castr.male  <<- GBR.mod.3.bv.Bind.castr.male 

ME.mod.1.bv.Btau.lact.female    <<- ME.mod.1.bv.Bind.lact.female <<- GBR.mod.1.bv.Btau.lact.female    <<- GBR.mod.1.bv.Bind.lact.female  <<-  GBR.mod.1.bv.Bind.castr.male 
ME.mod.2.bv.Btau.lact.female    <<- ME.mod.2.bv.Bind.lact.female <<- GBR.mod.2.bv.Btau.lact.female    <<- GBR.mod.2.bv.Bind.lact.female <<-  GBR.mod.2.bv.Bind.castr.male 
ME.mod.3.bv.Btau.lact.female    <<- ME.mod.3.bv.Bind.lact.female <<- GBR.mod.3.bv.Btau.lact.female      <<- GBR.mod.3.bv.Bind.lact.female  <<-  GBR.mod.3.bv.Bind.castr.male 

ME.mod.1.bv.Btau.non.lact.female  <<- ME.mod.1.bv.Bind.non.lact.female <<- GBR.mod.1.bv.Btau.non.lact.female  <<- GBR.mod.1.bv.Bind.non.lact.female <<-  GBR.mod.1.bv.Bind.castr.male 
ME.mod.2.bv.Btau.non.lact.female  <<- ME.mod.2.bv.Bind.non.lact.female <<- GBR.mod.2.bv.Btau.non.lact.female  <<- GBR.mod.2.bv.Bind.non.lact.female  <<-  GBR.mod.2.bv.Bind.castr.male 
ME.mod.3.bv.Btau.non.lact.female  <<- ME.mod.3.bv.Bind.non.lact.female <<- GBR.mod.3.bv.Btau.non.lact.female  <<- GBR.mod.3.bv.Bind.non.lact.female  <<-  GBR.mod.3.bv.Bind.castr.male 


if ( formulae.duplicate ) { 



GBR.mod.4.bv.Btau.castr.male  <<- GBR.mod.4.bv.Btau.non.castr.male  <<- GBR.mod.4.bv.Bind.non.castr.male  <<- GBR.mod.4.bv.Bind.castr.male 
GBR.mod.5.bv.Btau.castr.male  <<- GBR.mod.5.bv.Btau.non.castr.male  <<- GBR.mod.5.bv.Bind.non.castr.male  <<- GBR.mod.5.bv.Bind.castr.male 
GBR.mod.6.bv.Btau.castr.male  <<- GBR.mod.6.bv.Btau.non.castr.male  <<- GBR.mod.6.bv.Bind.non.castr.male  <<- GBR.mod.6.bv.Bind.castr.male 
GBR.mod.7.bv.Btau.castr.male  <<- GBR.mod.7.bv.Btau.non.castr.male  <<- GBR.mod.7.bv.Bind.non.castr.male  <<- GBR.mod.7.bv.Bind.castr.male 
GBR.mod.8.bv.Btau.castr.male  <<- GBR.mod.8.bv.Btau.non.castr.male  <<- GBR.mod.8.bv.Bind.non.castr.male  <<- GBR.mod.8.bv.Bind.castr.male 
GBR.mod.9.bv.Btau.castr.male  <<- GBR.mod.9.bv.Btau.non.castr.male  <<- GBR.mod.9.bv.Bind.non.castr.male  <<- GBR.mod.9.bv.Bind.castr.male 
  
ME.mod.4.bv.Btau.castr.male  <<- ME.mod.4.bv.Btau.non.castr.male  <<- ME.mod.4.bv.Bind.non.castr.male  <<- GBR.mod.4.bv.Bind.castr.male 
ME.mod.5.bv.Btau.castr.male  <<- ME.mod.5.bv.Btau.non.castr.male  <<- ME.mod.5.bv.Bind.non.castr.male  <<- GBR.mod.5.bv.Bind.castr.male 
ME.mod.6.bv.Btau.castr.male  <<- ME.mod.6.bv.Btau.non.castr.male  <<- ME.mod.6.bv.Bind.non.castr.male  <<- GBR.mod.6.bv.Bind.castr.male 
ME.mod.7.bv.Btau.castr.male  <<- ME.mod.7.bv.Btau.non.castr.male  <<- ME.mod.7.bv.Bind.non.castr.male  <<- GBR.mod.7.bv.Bind.castr.male 
ME.mod.8.bv.Btau.castr.male  <<- ME.mod.8.bv.Btau.non.castr.male  <<- ME.mod.8.bv.Bind.non.castr.male  <<- GBR.mod.8.bv.Bind.castr.male 
ME.mod.9.bv.Btau.castr.male  <<- ME.mod.9.bv.Btau.non.castr.male  <<- ME.mod.9.bv.Bind.non.castr.male  <<- GBR.mod.9.bv.Bind.castr.male 

# Lactating female
ME.mod.4.bv.Btau.lact.female    <<- ME.mod.4.bv.Bind.lact.female <<- GBR.mod.4.bv.Btau.lact.female      <<- GBR.mod.4.bv.Bind.lact.female 
ME.mod.5.bv.Btau.lact.female    <<- ME.mod.5.bv.Bind.lact.female <<- GBR.mod.5.bv.Btau.lact.female     <<- GBR.mod.5.bv.Bind.lact.female 
ME.mod.6.bv.Btau.lact.female    <<- ME.mod.6.bv.Bind.lact.female <<- GBR.mod.6.bv.Btau.lact.female     <<- GBR.mod.6.bv.Bind.lact.female 
ME.mod.7.bv.Btau.lact.female    <<- ME.mod.7.bv.Bind.lact.female <<- GBR.mod.7.bv.Btau.lact.female     <<- GBR.mod.7.bv.Bind.lact.female 
ME.mod.8.bv.Btau.lact.female    <<- ME.mod.8.bv.Bind.lact.female <<- GBR.mod.8.bv.Btau.lact.female     <<- GBR.mod.8.bv.Bind.lact.female 
ME.mod.9.bv.Btau.lact.female    <<- ME.mod.9.bv.Bind.lact.female <<- GBR.mod.9.bv.Btau.lact.female     <<- GBR.mod.9.bv.Bind.lact.female 

# Non - lactating female
ME.mod.4.bv.Btau.non.lact.female  <<- ME.mod.4.bv.Bind.non.lact.female <<- GBR.mod.4.bv.Btau.non.lact.female  <<- GBR.mod.4.bv.Bind.non.lact.female  
ME.mod.5.bv.Btau.non.lact.female  <<- ME.mod.5.bv.Bind.non.lact.female <<- GBR.mod.5.bv.Btau.non.lact.female  <<- GBR.mod.5.bv.Bind.non.lact.female   
ME.mod.6.bv.Btau.non.lact.female  <<- ME.mod.6.bv.Bind.non.lact.female <<- GBR.mod.6.bv.Btau.non.lact.female  <<- GBR.mod.6.bv.Bind.non.lact.female  
ME.mod.7.bv.Btau.non.lact.female  <<- ME.mod.7.bv.Bind.non.lact.female <<- GBR.mod.7.bv.Btau.non.lact.female  <<- GBR.mod.7.bv.Bind.non.lact.female   
ME.mod.8.bv.Btau.non.lact.female  <<- ME.mod.8.bv.Bind.non.lact.female <<- GBR.mod.8.bv.Btau.non.lact.female  <<- GBR.mod.8.bv.Bind.non.lact.female   
ME.mod.9.bv.Btau.non.lact.female  <<- ME.mod.9.bv.Bind.non.lact.female <<- GBR.mod.9.bv.Btau.non.lact.female  <<- GBR.mod.9.bv.Bind.non.lact.female 

}

}
