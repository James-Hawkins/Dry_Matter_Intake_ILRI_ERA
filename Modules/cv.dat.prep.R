
# source(str_c(  modules.dir  ,'cv.dat.prep.R')  )


{ 
  
  
{
  
d.reg.in.min.vars <-  ( !is.na(d.reg.in$feed_intake_g_d) & !is.na(d.reg.in$bw_kg)  &  !is.na(d.reg.in$Sample.size)  & !is.na(d.reg.in$is.extensive )  & !is.na(d.reg.in$is.exotic))
  

d.reg.in.dont.exclude <- ( d.reg.in.min.vars )
  
  # handle outliers
  cnd.sp.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.sheep  & d.reg.in$sex %in% sex.male &  d.reg.in.dont.exclude ) 
  cnd.sp.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.sheep  & d.reg.in$sex %in% sex.female &  d.reg.in.dont.exclude ) 
  
  cnd.gt.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.goat & d.reg.in$sex %in% sex.male  &  d.reg.in.dont.exclude ) 
  cnd.gt.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.goat & d.reg.in$sex %in% sex.female & d.reg.in.dont.exclude) 
  
  # Bovines
  cnd.bv.Bind.castr.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.male  &  d.reg.in$is_castrate  & d.reg.in$breed.type %in% breed.indig & d.reg.in.dont.exclude ) 
  cnd.bv.Bind.non.castr.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.male  &  !d.reg.in$is_castrate  & d.reg.in$breed.type %in% breed.indig & d.reg.in.dont.exclude ) 
  
  cnd.bv.Btau.castr.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.male  &  d.reg.in$is_castrate  &  d.reg.in$breed.type %in% breed.cbred & d.reg.in.dont.exclude ) 
  cnd.bv.Btau.non.castr.male.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.male  &  !d.reg.in$is_castrate  &  d.reg.in$breed.type %in% breed.cbred & d.reg.in.dont.exclude ) 
  
  
  cnd.bv.Bind.lact.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.female & d.reg.in$is_lactating    &  d.reg.in$breed.type  %in% breed.indig & d.reg.in.dont.exclude ) 
  cnd.bv.Bind.non.lact.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.female & !d.reg.in$is_lactating   & d.reg.in$breed.type  %in% breed.indig & d.reg.in.dont.exclude ) 
  
  cnd.bv.Btau.lact.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.female  & d.reg.in$is_lactating  & d.reg.in$breed.type  %in% breed.cbred & d.reg.in.dont.exclude ) 
  cnd.bv.Btau.non.lact.female.pre.ol <- (d.reg.in.min.vars & d.reg.in$Species == species.cattle & d.reg.in$sex %in% sex.female & !d.reg.in$is_lactating   & d.reg.in$breed.type  %in% breed.cbred & d.reg.in.dont.exclude ) 
  

  #  ~ ~ - - - - - - Outlier control --
  d.reg.in[,ol.status.residual.method.var.name] <- FALSE
  d.reg.in[,ol.status.range.method.var.name ] <- FALSE

  # Categorize rows according to outlier method -- regression residual method
  if (  remove.outliers & remove.outliers.residual.method  ) { 
    
  d.reg.in <- ols.status.residual.method( cnd.sp.male.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.sp.female.pre.ol )
  
  d.reg.in <- ols.status.residual.method( cnd.gt.male.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.gt.female.pre.ol )
  
  
  # Bovines 
  d.reg.in <- ols.status.residual.method( cnd.bv.Bind.castr.male.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.bv.Bind.non.castr.male.pre.ol )
  
  d.reg.in <- ols.status.residual.method( cnd.bv.Btau.castr.male.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.bv.Btau.non.castr.male.pre.ol )
  
  d.reg.in <- ols.status.residual.method( cnd.bv.Bind.lact.female.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.bv.Bind.non.lact.female.pre.ol )
  
  d.reg.in <- ols.status.residual.method( cnd.bv.Btau.lact.female.pre.ol )
  d.reg.in <- ols.status.residual.method( cnd.bv.Btau.non.lact.female.pre.ol )
  
  }
  
  # Categorize rows according to outlier method -- absolute variable range method
  
  if (  remove.outliers & remove.outliers.range.method ){ 
    
  d.reg.in <- ols.status.variable.range.method( cnd.sp.male.pre.ol )
  d.reg.in <- ols.status.variable.range.method( cnd.sp.female.pre.ol )
  
  d.reg.in <- ols.status.variable.range.method( cnd.gt.male.pre.ol )
  d.reg.in <- ols.status.variable.range.method( cnd.gt.female.pre.ol )
  
  
  # Bovines 
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Bind.castr.male.pre.ol)
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Bind.non.castr.male.pre.ol)
  
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Btau.castr.male.pre.ol )
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Btau.non.castr.male.pre.ol )
  
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Bind.lact.female.pre.ol )
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Bind.non.lact.female.pre.ol )
  
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Btau.lact.female.pre.ol )
  d.reg.in <- ols.status.variable.range.method( cnd.bv.Btau.non.lact.female.pre.ol )
  
  
  }
  
  d.reg.in.variable.redfd <<- ( d.reg.in$NDF_digest.redf | d.reg.in$NDF_nutrition.redf ) 
  
  cnd.sp.male <- (cnd.sp.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.sp.female <- (cnd.sp.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  
  cnd.gt.male <- (cnd.gt.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.gt.female <- (cnd.gt.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  
  # Bovines
  cnd.bv.Bind.castr.male <- (cnd.bv.Bind.castr.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.bv.Bind.non.castr.male <- (cnd.bv.Bind.non.castr.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  
  cnd.bv.Btau.castr.male <- (cnd.bv.Btau.castr.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.bv.Btau.non.castr.male <- (cnd.bv.Btau.non.castr.male.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  
  
  cnd.bv.Bind.lact.female <- (cnd.bv.Bind.lact.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.bv.Bind.non.lact.female <- (cnd.bv.Bind.non.lact.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  
  cnd.bv.Btau.lact.female <- (cnd.bv.Btau.lact.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  cnd.bv.Btau.non.lact.female <- (cnd.bv.Btau.non.lact.female.pre.ol &  !(d.reg.in[,ol.status.range.method.var.name]  |  d.reg.in[,ol.status.residual.method.var.name] )  )
  

  if ( include.redf ){
    
    cnd.sp.male <- (cnd.sp.male  & !d.reg.in.variable.redfd)
    cnd.sp.female <- (cnd.sp.female  & !d.reg.in.variable.redfd)
    
    cnd.gt.male <- (cnd.gt.male  & !d.reg.in.variable.redfd)
    cnd.gt.female <- (cnd.gt.female  & !d.reg.in.variable.redfd)
    
    cnd.bv.Bind.castr.male <- ( cnd.bv.Bind.castr.male & !d.reg.in.variable.redfd)
    cnd.bv.Bind.non.castr.male <- ( cnd.bv.Bind.non.castr.male & !d.reg.in.variable.redfd)
    
    cnd.bv.Btau.castr.male <- ( cnd.bv.Btau.castr.male & !d.reg.in.variable.redfd)
    cnd.bv.Btau.non.castr.male <- ( cnd.bv.Btau.non.castr.male & !d.reg.in.variable.redfd)
    
    cnd.bv.Bind.lact.female <- ( cnd.bv.Bind.lact.female & !d.reg.in.variable.redfd)
    cnd.bv.Bind.non.lact.female <- ( cnd.bv.Bind.non.lact.female & !d.reg.in.variable.redfd)
    
    cnd.bv.Btau.lact.female <- ( cnd.bv.Btau.lact.female & !d.reg.in.variable.redfd)
    cnd.bv.Btau.non.lact.female <- ( cnd.bv.Btau.non.lact.female & !d.reg.in.variable.redfd)

    
  }
  


} # OUTLIER CONTROL
  
  
{
    
    
    # Quantity of regression formats (independent of breed/ndf/sex etc samples being tested)
    n.mod.vers <-  n.mod.classes * n.mod.v.family * n.mod.v.boost.control.mstop * n.mod.v.boost.control.nu  
    
    n.mod.v.ids <- c()
    
    # Model class - e.g. mixed effect, linear gradient boosting , etc.
    # Model family - solver used , e.g gausiaan, Laplace, etc.
    # Mboost and nu - hyperparameters (GBR only)
    # Sexes - male or female
    
    count <- 1
    type.count <<- 1
    family.count <<- 1
    mstop.count <<- 1
    nu.count <<- 1
    sex.count <<- 1
    breed.count <<- 1
    
    str.filler <- '.'
    
# Model version ID: class-family-mstop-nu
for (t in 1  : n.mod.classes) { 
for (f in 1  :  n.mod.v.family) { 
for (m in 1  :  n.mod.v.boost.control.mstop) { 
for (n in 1 :   n.mod.v.boost.control.nu) {
for (s in 1 :   n.sexes) {
for (b in 1 :   n.breeds) {


          n.mod.v.ids[ count   ] <- str_c( t ,str.filler , f,  str.filler , m  , str.filler , n , str.filler , s , str.filler , b)
          
          count <- count + 1
          
          breed.count <- breed.count + 1}
          sex.count <- sex.count + 1}
          nu.count <- nu.count + 1}
          mstop.count <- mstop.count + 1}
          family.count <- family.count + 1 }
  
     }
    
  } # Define iterations for hyper parameter tuning
  
  
  
{
    n.rows <- n.folds  * n.phys.stat * n.sexes * n.breeds * n.mod.vers * n.mod.form  * n.species 
    
    
    col.k <- c(  rep ( seq(1,n.folds,by=1), n.phys.stat * n.sexes * n.breeds * n.species * n.mod.vers * n.mod.form  ))
    col.phys.stat <- c(  rep ( c( rep(phys.levs[1] , n.folds  )  , rep(phys.levs[2], n.folds  )) , n.species * n.mod.vers  * n.mod.form * n.sexes * n.breeds ))
    
    col.sexes <- rep ( c(rep( sex.levels[1]   , n.folds * n.phys.stat ) , rep( sex.levels[2]   , n.folds * n.phys.stat ))  , n.species * n.mod.vers * n.mod.form * n.breeds ) 
    col.breeds <- rep ( c(rep( breed.levels[1]  , n.folds * n.phys.stat * n.sexes ) , rep( breed.levels[2]   , n.folds * n.phys.stat * n.sexes  ))  , n.species * n.mod.vers * n.mod.form  ) 
    
    
    # If merging Physio statuses,, default to level 1 
    if ( n.phys.stat == 1 ){  col.phys.stat <-   col.phys.stat[ which( col.phys.stat == phys.levs[1]) ]  } 
    
    # If merging sexes, default to just sex == 1
    if ( merge.sexes ){ col.sexes <-  col.sexes[ which(col.sexes != 2) ]  } 
    
    # If merging breeeds, default to just sex == 1
    if ( merge.breeds ){ col.breeds <-  col.breeds[ which(col.breeds != 2) ]  } 
    
    
    col.mf <-  rep(1,   n.folds * n.phys.stat * n.sexes * n.breeds * n.mod.vers  ) 
    
    if (n.mod.form >1){ col.mf <- c(col.mf, rep(2,   n.folds * n.phys.stat * n.mod.vers  * n.sexes * n.breeds )  ) }
    if (n.mod.form >2){ col.mf <- c(col.mf, rep(3,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >3){ col.mf <- c(col.mf, rep(4,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >4){ col.mf <- c(col.mf, rep(5,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >5){ col.mf <- c(col.mf, rep(6,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >6){ col.mf <- c(col.mf, rep(7,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >7){ col.mf <- c(col.mf, rep(8,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >8){ col.mf <- c(col.mf, rep(9,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    if (n.mod.form >9){ col.mf <- c(col.mf, rep(10,   n.folds * n.phys.stat * n.mod.vers * n.sexes * n.breeds )  ) }
    
    col.mf <- c( rep(col.mf ,n.species) )
    
    
    if ( !LR.only ){ # If small ruminants
      
      col.species <- c( rep(species.sheep , n.rows/n.species )  )
      
      if (n.species == 2){ col.species <- c( col.species , rep(species.goat, n.rows/n.species) ) } 
      
    } else { # If large ruminants
      
      col.species <- c( rep(species.cattle , n.rows/n.species )  )
      
    }
    
    # Check to confirm that all columns are equal length
    length(  col.k  )
    length(  col.phys.stat   )
    length(  col.mf  )
    length(  col.species  )
    length(  col.sexes )
    length(  col.breeds )
    
    # Define column of model version IDs
    col.mod.vers <- c()
    seq.start.indx <- 1
    
    for (mv in 1:length(n.mod.v.ids)){
      
      #  mv <- 1
      
      sequence.2.add <- rep(n.mod.v.ids[mv], times = (n.folds * n.phys.stat ) )
      
      seq.end.indx <-  seq.start.indx + length( sequence.2.add  ) - 1
      
      col.mod.vers[ seq(from = seq.start.indx , to = (seq.end.indx ) )  ] <- sequence.2.add
      
      seq.start.indx <- seq.end.indx +1 
      
    }
    
    col.mod.vers <<- c( rep (col.mod.vers , n.mod.form  * n.species ) )
    col.mod.class <-  as.numeric(substr( col.mod.vers , start = 1, stop = 1))
    
    
    length(col.species)
    length(col.breeds)
    length(col.phys.stat )
    length(col.k)
    length(col.mod.vers)
    
    
    d.reg.out <- data.frame( matrix(NA, nrow = n.rows, ncol = 1) )
    
    
    for (r in 1:length( model.variables.all  )){
      
      var.name <- model.variables.all[r]
      
      d.reg.out[  ,  var.name  ] <- NA
      
    }
    
    d.reg.out[ , vn.iter.is.NULL ] <- FALSE
    
    d.reg.out[, vn.species ] <- col.species
    d.reg.out[, vn.breed ] <- col.breeds
    d.reg.out[, vn.phys.stat ] <- col.phys.stat
    
    d.reg.out[, vn.mod.vers  ] <- col.mod.vers
    d.reg.out[, vn.mod.class ] <- col.mod.class
    d.reg.out[, vn.mod.form ] <- col.mf
    d.reg.out[, vn.k ] <- col.k
    d.reg.out[, vn.sex ] <- col.sexes
    
    d.reg.out[ ,  vn.is.best.tier ] <- FALSE
    d.reg.out[ ,  vn.best.global ] <- FALSE
    d.reg.out[ ,  vn.best.in.formula] <- FALSE
    d.reg.out[ ,  vn.best.in.class] <- FALSE
    
    
    
    # For model class = 3 --> Mixed effect model, omit duplicates since there are no hyperparameters to tune
    
    
    for (s in c(species.sheep , species.goat , species.cattle)){
      for ( f in seq(1,n.mod.form)  ){
        for (k in 1:n.folds ){
          for (p in c(1 ,2) ){
            for (s in c(1 , 2) ){
              
              print(paste(k))
              
              # test: f <- 1; k <- 1; s <- 'Sheep'
              
              cond <- (d.reg.out$mod.class == 3 & d.reg.out$mod.form == f & d.reg.out$fold == k & d.reg.out$species == s & d.reg.out$phys.stat == p & d.reg.out$sex == s)
              
              d.reg.out <- d.reg.out[!(cond & duplicated(cond)), ]
              
              
            }}}}}
    
    
    
} # Generate regression out dataframe
  
 
  
  
  
  # Define row conditions for regression dataframe
  reg.out.cond.shp.male <- (d.reg.out$species == species.sheep & d.reg.out$sex %in% sex.male  )
  reg.out.cond.shp.female <- (d.reg.out$species == species.sheep & d.reg.out$sex %in% sex.female )
  
  reg.out.cond.gt.male <- (d.reg.out$species == species.goat & d.reg.out$sex %in% sex.male )
  reg.out.cond.gt.female <- (d.reg.out$species == species.goat &  d.reg.out$sex %in% sex.female)
  

  
  # Bovines
  reg.out.cond.bv.Bind.castr.male <- (d.reg.out$species == species.cattle & d.reg.out$sex %in% sex.male & d.reg.out$phys.stat == 1  & d.reg.out$breed %in% breed.indig & !is.na(d.reg.out$breed) ) 
  reg.out.cond.bv.Bind.non.castr.male <- (d.reg.out$species == species.cattle & d.reg.out$sex %in% sex.male & d.reg.out$phys.stat == 2  & d.reg.out$breed %in% breed.indig & !is.na(d.reg.out$breed) ) 
  
  reg.out.cond.bv.Btau.castr.male <- (d.reg.out$species == species.cattle & d.reg.out$phys.stat == 1 &  d.reg.out$sex %in% sex.male & d.reg.out$breed %in% breed.cbred & !is.na(d.reg.out$breed))
  reg.out.cond.bv.Btau.non.castr.male <- (d.reg.out$species == species.cattle & d.reg.out$phys.stat == 2 &  d.reg.out$sex %in% sex.male & d.reg.out$breed %in% breed.cbred & !is.na(d.reg.out$breed))
  
  reg.out.cond.bv.Bind.lact.female <- (d.reg.out$species == species.cattle &  d.reg.out$sex %in% sex.female & d.reg.out$phys.stat == 1 &  d.reg.out$breed %in% breed.indig & !is.na(d.reg.out$breed) )
  reg.out.cond.bv.Bind.non.lact.female <- (d.reg.out$species == species.cattle &  d.reg.out$sex %in% sex.female & d.reg.out$phys.stat == 2 & d.reg.out$breed %in% breed.indig & !is.na(d.reg.out$breed))
  
  reg.out.cond.bv.Btau.lact.female <- (d.reg.out$species == species.cattle &  d.reg.out$sex %in% sex.female & d.reg.out$phys.stat == 1 & d.reg.out$breed %in% breed.cbred & !is.na(d.reg.out$breed))
  reg.out.cond.bv.Btau.non.lact.female <- (d.reg.out$species == species.cattle &  d.reg.out$sex %in% sex.female & d.reg.out$phys.stat == 2 & d.reg.out$breed %in% breed.cbred & !is.na(d.reg.out$breed))
  
  
  # Reg out row conditions
  d.reg.out[ reg.out.cond.shp.male , 'r.cond'] <- listify( cnd.sp.male)
  d.reg.out[ reg.out.cond.shp.female , 'r.cond'] <- listify( cnd.sp.female)
  
  d.reg.out[ reg.out.cond.gt.male , 'r.cond'] <- listify( cnd.sp.male)
  d.reg.out[ reg.out.cond.gt.female , 'r.cond'] <- listify( cnd.sp.female)
  
  # Bovines
  d.reg.out[ reg.out.cond.bv.Bind.castr.male, 'r.cond'] <-  listify( cnd.bv.Bind.castr.male  )
  d.reg.out[ reg.out.cond.bv.Bind.non.castr.male, 'r.cond'] <-  listify( cnd.bv.Bind.non.castr.male  )
  
  d.reg.out[ reg.out.cond.bv.Btau.castr.male, 'r.cond'] <-  listify( cnd.bv.Btau.castr.male  )
  d.reg.out[ reg.out.cond.bv.Btau.non.castr.male, 'r.cond'] <-  listify( cnd.bv.Btau.non.castr.male  )
  
  d.reg.out[ reg.out.cond.bv.Bind.lact.female , 'r.cond'] <-  listify( cnd.bv.Bind.lact.female  )
  d.reg.out[ reg.out.cond.bv.Bind.non.lact.female , 'r.cond'] <-  listify( cnd.bv.Bind.non.lact.female  )
  
  d.reg.out[ reg.out.cond.bv.Btau.lact.female, 'r.cond'] <-  listify( cnd.bv.Btau.lact.female  )
  d.reg.out[ reg.out.cond.bv.Btau.non.lact.female, 'r.cond'] <-  listify( cnd.bv.Btau.non.lact.female  )
  


  
  ue.ids.sp.male <- unique(d.reg.in[ cnd.sp.male , 'ue.id'])
  ue.ids.sp.female <- unique(d.reg.in[ cnd.sp.female , 'ue.id'])
  
  ue.ids.gt.male <- unique(d.reg.in[ cnd.gt.male , 'ue.id'])
  ue.ids.gt.female <- unique(d.reg.in[ cnd.gt.female , 'ue.id'])
  
  ue.ids.bv.Bind.castr.male <- unique(d.reg.in[ cnd.bv.Bind.castr.male , 'ue.id'])
  ue.ids.bv.Bind.non.castr.male <- unique(d.reg.in[ cnd.bv.Bind.non.castr.male , 'ue.id'])
  
  ue.ids.bv.Btau.castr.male <- unique(d.reg.in[ cnd.bv.Btau.castr.male , 'ue.id'])
  ue.ids.bv.Btau.non.castr.male <- unique(d.reg.in[ cnd.bv.Btau.non.castr.male , 'ue.id'])
  
  ue.ids.bv.Bind.lact.female <- unique(d.reg.in[ cnd.bv.Bind.lact.female , 'ue.id'])
  ue.ids.bv.Bind.non.lact.female <- unique(d.reg.in[ cnd.bv.Bind.non.lact.female , 'ue.id'])
  
  ue.ids.bv.Btau.lact.female <- unique(d.reg.in[ cnd.bv.Btau.lact.female , 'ue.id'])
  ue.ids.bv.Btau.non.lact.female <- unique(d.reg.in[ cnd.bv.Btau.non.lact.female , 'ue.id'])

  
  # Treatment Id lists
  d.reg.out[reg.out.cond.shp.male  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.sp.male , 'ut.id'])  )
  d.reg.out[reg.out.cond.shp.female  ,vn.all.treatment.IDs] <- listify( unique(d.reg.in[ cnd.sp.female , 'ut.id'])  )
  
  d.reg.out[reg.out.cond.gt.male  , vn.all.treatment.IDs] <- listify( unique(d.reg.in[ cnd.gt.male , 'ut.id'])  )
  d.reg.out[reg.out.cond.gt.female  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.gt.female , 'ut.id'])  )
  

  # Bovines
  d.reg.out[reg.out.cond.bv.Bind.castr.male  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Bind.castr.male , 'ut.id'])  )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Bind.non.castr.male , 'ut.id'])  )
  
  d.reg.out[reg.out.cond.bv.Btau.castr.male  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Btau.castr.male , 'ut.id'])  )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Btau.non.castr.male , 'ut.id'])  )
  
  d.reg.out[reg.out.cond.bv.Bind.lact.female  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Bind.lact.female , 'ut.id'])  )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Bind.lact.female , 'ut.id'])  )
  
  d.reg.out[reg.out.cond.bv.Btau.lact.female  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Btau.lact.female , 'ut.id'])  )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female  , vn.all.treatment.IDs] <- listify(  unique(d.reg.in[ cnd.bv.Btau.non.lact.female , 'ut.id'])  )
  
 
  # Experiment Id lists
  d.reg.out[reg.out.cond.shp.male  , vn.all.experiment.IDs] <- listify(unique(d.reg.in[ cnd.sp.male , 'ue.id'])  )
  d.reg.out[reg.out.cond.shp.female  , vn.all.experiment.IDs] <- listify(unique(d.reg.in[ cnd.sp.female , 'ue.id'])  )
  
  d.reg.out[reg.out.cond.gt.male  , vn.all.experiment.IDs] <- listify(unique(d.reg.in[ cnd.gt.male , 'ue.id'])  )
  d.reg.out[reg.out.cond.gt.female  , vn.all.experiment.IDs] <- listify(unique(d.reg.in[ cnd.gt.female , 'ue.id'])  )
  
  # BOVINES
  d.reg.out[reg.out.cond.bv.Bind.castr.male  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Bind.castr.male , 'ue.id'])  )
  d.reg.out[reg.out.cond.bv.Bind.non.castr.male  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Bind.non.castr.male , 'ue.id'])  )
  
  d.reg.out[reg.out.cond.bv.Btau.castr.male  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Btau.castr.male , 'ue.id'])  )
  d.reg.out[reg.out.cond.bv.Btau.non.castr.male  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Btau.non.castr.male , 'ue.id'])  )
  
  d.reg.out[reg.out.cond.bv.Bind.lact.female  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Bind.lact.female , 'ue.id'])  )
  d.reg.out[reg.out.cond.bv.Bind.non.lact.female  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Bind.non.lact.female , 'ue.id'])  )
  
  d.reg.out[reg.out.cond.bv.Btau.lact.female  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Btau.lact.female , 'ue.id'])  )
  d.reg.out[reg.out.cond.bv.Btau.non.lact.female  , vn.all.experiment.IDs ] <- listify(  unique(d.reg.in[ cnd.bv.Btau.non.lact.female , 'ue.id'])  )
  

  
  # treatment/control groups per species-ndf level
  d.reg.out[ reg.out.cond.shp.male , vn.total.trt.sample.size    ] <- length(unique(d.reg.in[ cnd.sp.male , 'ut.id']))
  d.reg.out[ reg.out.cond.shp.female , vn.total.trt.sample.size   ] <- length(unique(d.reg.in[ cnd.sp.female , 'ut.id']))
  
  d.reg.out[ reg.out.cond.gt.male , vn.total.trt.sample.size   ] <- length(unique(d.reg.in[ cnd.gt.male , 'ut.id']))
  d.reg.out[ reg.out.cond.gt.female , vn.total.trt.sample.size   ] <- length(unique(d.reg.in[ cnd.gt.female , 'ut.id']))
  
  
  # Bovines
  d.reg.out[ reg.out.cond.bv.Bind.castr.male , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Bind.castr.male , 'ut.id']))
  d.reg.out[ reg.out.cond.bv.Bind.non.castr.male , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Bind.non.castr.male , 'ut.id']))
  
  d.reg.out[ reg.out.cond.bv.Btau.castr.male , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Btau.castr.male , 'ut.id']))
  d.reg.out[ reg.out.cond.bv.Btau.non.castr.male , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Btau.non.castr.male , 'ut.id']))
  
  
  d.reg.out[ reg.out.cond.bv.Bind.lact.female , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Bind.lact.female , 'ut.id']))
  d.reg.out[ reg.out.cond.bv.Bind.non.lact.female , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Bind.non.lact.female , 'ut.id']))
  
  d.reg.out[ reg.out.cond.bv.Btau.lact.female , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Btau.lact.female , 'ut.id']))
  d.reg.out[ reg.out.cond.bv.Btau.non.lact.female , vn.total.trt.sample.size ] <- length(unique(d.reg.in[ cnd.bv.Btau.non.lact.female , 'ut.id']))
  
  
 # Define fraction of mature bodyweight based on 95% percentile bodyweight per strata
  d.reg.in[  cnd.bv.Bind.castr.male , 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Bind.castr.male , 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Bind.castr.male , 'bw_kg'], probs = 0.95) )
  d.reg.in[  cnd.bv.Bind.non.castr.male , 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Bind.non.castr.male , 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Bind.non.castr.male , 'bw_kg'], probs = 0.95) )
  
  
  d.reg.in[  cnd.bv.Btau.castr.male , 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Btau.castr.male , 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Btau.castr.male , 'bw_kg'], probs = 0.95) )
  d.reg.in[  cnd.bv.Btau.non.castr.male , 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Btau.non.castr.male , 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Btau.non.castr.male , 'bw_kg'], probs = 0.95) )
  
  d.reg.in[  cnd.bv.Bind.lact.female , 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Bind.lact.female , 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Bind.lact.female , 'bw_kg'], probs = 0.95) )
  d.reg.in[  cnd.bv.Bind.non.lact.female, 'BW_frac_Mat'] <- d.reg.in[  cnd.bv.Bind.non.lact.female, 'bw_kg']  /  as.numeric( quantile(d.reg.in[  cnd.bv.Bind.non.lact.female , 'bw_kg'], probs = 0.95) )
  
  
  d.reg.in[   cnd.bv.Btau.lact.female , 'BW_frac_Mat'] <- d.reg.in[   cnd.bv.Btau.lact.female, 'bw_kg']  /  as.numeric( quantile(d.reg.in[   cnd.bv.Btau.lact.female , 'bw_kg'], probs = 0.95) )
  d.reg.in[    cnd.bv.Btau.non.lact.female , 'BW_frac_Mat'] <- d.reg.in[    cnd.bv.Btau.non.lact.female , 'bw_kg']  /  as.numeric( quantile(d.reg.in[    cnd.bv.Btau.non.lact.female , 'bw_kg'], probs = 0.95) )
  

  
  
  # Sample sizes
  for ( r in 1:nrow(d.reg.out)) {
    
    ids <- de.listify( d.reg.out[r, 'experiment.IDs'] ) 
    
    weight.list <- 0
    
    for (id in ids) { 
      
      weight <- unique(d.reg.in[ d.reg.in$ue.id == id, 'Sample.size'])
      
      weight.list <- append (weight.list , weight )
      
    }
    
    weight.list <- weight.list[-c(1)]
    
    d.reg.out[ r, 'weight.list'] <- listify(weight.list)
    
    
    
  }
  
 # for (r in 1:nrow(d.reg.out)) { d.reg.out[ r, 'IDs.remaining'] <- list(list( d.reg.out[ r, 'treatment.IDs'])) }

  
  
  
  
if (reg.wt.method.null) { d.reg.in$reg.weight <- d.reg.in$reg.wt.null } 
if (reg.wt.method.cubed.root) { d.reg.in$reg.weight <- d.reg.in$reg.wt.cubed.root } 
if (reg.wt.method.log) { d.reg.in$reg.weight <- d.reg.in$reg.wt.log } 
if (reg.wt.method.sqrt) { d.reg.in$reg.weight <- d.reg.in$reg.wt.sqr } 
if (reg.wt.method.quartic.root) { d.reg.in$reg.weight <- d.reg.in$reg.wt.quartic.root } 
  
  
  d.reg.out$tier <- NA
  
  d.reg.out[d.reg.out$mod.form %in% mod.tier.1 , 'tier'] <- 1
  d.reg.out[d.reg.out$mod.form %in% mod.tier.2 , 'tier'] <- 2
  d.reg.out[d.reg.out$mod.form %in% mod.tier.3 , 'tier'] <- 3
  
  
  d.reg.out <- d.reg.out[ , -c(1)]
  
  d.reg.out[, 'loop.iter' ] <- seq(1, nrow(  d.reg.out))

  d.reg.out <<-  d.reg.out
  
  d.reg.out.null <<- d.reg.out
  
  error.msgs <<- list()
  
} # Data pre processing


