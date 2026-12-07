
# source(str_c(  results.dir ,'table.coefs.R')  )


print('GENERATING SUMMARY RESULTS TABLE')


r.count <- 1

if ( LR.only ){ species <- species.cattle } else {   species <- species.srs }



for (s in species){
  
for (b in breeds ) {
  
for (sx in sexes  ){
  
for (p in c(1,2) ){
  
for ( t in 1 : n.tiers){ 
  
for ( r in 1 : 3){  # Rankings among tier (1 to 3)


if (   FALSE   ){  
        
 s <-  species[1] ; p <- 1 ; t <- 1; r <- 2 ; mc <- 1 ;  b <- breeds[1] ;  sx <- sexes[1] 
      

 r.count <- 43
 
 
 
      }
  
if (   r.count == 1   ){    dat.out <- gen.dat.out()        }
  
  
 # if (r.count == 43) { break }
  
      print(paste(r.count))
      
      print(paste('Species, breed, sex, ndf, formula are: ' ,s , b , sx, n , mf))
    
    
      dat.out[ r.count  , 'species'  ] <- s
      dat.out[ r.count  , 'breed'  ] <- b
      dat.out[ r.count  , 'sex'  ] <- sx
      dat.out[ r.count   , 'phys.stat'  ] <- p
      
      

{
        
      dat.row <- d.reg.out[ 
        
        ( 
          d.reg.out$species ==  s 
          &  d.reg.out$breed == b
         &  d.reg.out$phys.stat ==  p
            &  d.reg.out$sex == sx
          # & d.reg.out$mod.form == mf
          #  & d.reg.out$is.best.model.in.formula
         
         & d.reg.out$tier == t
         & d.reg.out$rank.among.tier == r
         & !is.na(d.reg.out$rank.among.tier )
         
         
         
             & d.reg.out$fold == 1
         #   & d.reg.out$mod.class == mc
        
        )
      
        ,    ]
     
     
    
      
      if (  nrow(  dat.row ) == 0 ) { next}
      
     dat.row <-    dat.row[1,]
      
     
      mc <- dat.row$mod.class
      formula <- de.listify(   dat.row$form  )
      
      cur.mod <- dat.row$mod.form
      tier.rank <- dat.row$rank.among.tier
      
      
      
      dat.out[ r.count  ,'mod.id'] <- gen.gg.model.label(  b , p, sx ,    tier.rank , cur.mod , mc , TRUE)
      dat.out[ r.count  , 'mod.class'  ] <-  dat.row$mod.class
      
      dat.out[ r.count  , 'expmnt.samp.size'  ] <- dat.row[, 'Total.exp.sample']
      dat.out[ r.count  , 'treatment.samp.size'  ] <-dat.row[,'Total.trt.sample']
      dat.out[ r.count  , 'animal.samp.size'  ] <- dat.row[, 'Total.animal.sample']
      
      
      
      anim.samp <- dat.row$Total.animal.sample
      num.rhs.vars <- length(attr(terms( formula), "term.labels"))
      
      num.transfs <- 7

        # Coefficient values
        intercept <- round( dat.row[,vn.coef.ws.intercept ] , rd.decs.int)
        offset <- round( dat.row[,vn.coef.ws.offset] , rd.decs.offs)
        
        
        
        coef.GRAZ <- get.rounded.char(  dat.row[,  vn.coef.ws.GRAZ  ] ,rd.decs.coefs )
        coef.EXOT <- get.rounded.char(  dat.row[,  vn.coef.ws.EXOT  ] ,rd.decs.coefs )
        
        
   
        # extract coefs by variable category
        coefs.BW <-  get.rounded.char(  dat.row[,  vns.coef.ws.BW[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.MBW <-  get.rounded.char(  dat.row[,  vns.coef.ws.MBW[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.ADG <-  get.rounded.char(  dat.row[,  vns.coef.ws.ADG[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.BW_fM <-  get.rounded.char(  dat.row[,  vns.coef.ws.BW_fM[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.MY <-  get.rounded.char(  dat.row[,  vns.coef.ws.MY[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        
        
        coefs.NDF <-    get.rounded.char(  dat.row[,  vns.coef.ws.NDF[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.ADF <-  get.rounded.char(  dat.row[,  vns.coef.ws.ADF[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.CP <-  get.rounded.char(  dat.row[,  vns.coef.ws.CP[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.EE <- get.rounded.char(  dat.row[,  vns.coef.ws.EE[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.Ash <-  get.rounded.char(  dat.row[,  vns.coef.ws.Ash[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.ADL <-  get.rounded.char(  dat.row[,  vns.coef.ws.ADL[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        

        coefs.NDF.d <-  get.rounded.char(  dat.row[,  vns.coef.ws.NDF_Dig[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.OM.d <-  get.rounded.char(  dat.row[,  vns.coef.ws.OM_Digest[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        coefs.DM.d <-  get.rounded.char(  dat.row[,  vns.coef.ws.DM_Digest[c(1:num.transfs)]   ]  ,rd.decs.coefs )
        
        
        # extract standard errors by variable category
        intercept.se <- get.rounded.char(  dat.row[,  vn.coef.se.ws.intercept]    ,rd.decs.int )
        offset.se <- get.rounded.char(  dat.row[,  vn.coef.se.ws.offset]    ,rd.decs.offs )
        
        coef.se.GRAZ <- get.rounded.char(  dat.row[,  vn.coef.se.ws.GRAZ]    ,rd.decs.offs )
        
        coef.se.EXOT <- get.rounded.char(  dat.row[,  vn.coef.se.ws.EXOT]    ,rd.decs.offs )
        
        
        coefs.se.BW <-  get.rounded.char(  dat.row[, vns.coef.se.ws.BW[c(1:num.transfs)] ]     ,rd.decs.offs )
        
        coefs.se.MBW <-  get.rounded.char(  dat.row[,vns.coef.se.ws.MBW[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.ADG <- get.rounded.char(  dat.row[,vns.coef.se.ws.ADG[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.BW_fM <- get.rounded.char( dat.row[, vns.coef.se.ws.BW_fM[c(1:num.transfs)] ]      ,rd.decs.offs )
        coefs.se.MY <- get.rounded.char(  dat.row[,vns.coef.se.ws.MY[c(1:num.transfs)]  ]     ,rd.decs.offs )
        
        coefs.se.NDF <- get.rounded.char(  dat.row[,vns.coef.se.ws.NDF[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.ADF <- get.rounded.char(  dat.row[,vns.coef.se.ws.ADF[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.CP <- get.rounded.char(  dat.row[,vns.coef.se.ws.CP[c(1:num.transfs)]   ]    ,rd.decs.offs )
        coefs.se.EE <- get.rounded.char(  dat.row[,vns.coef.se.ws.EE[c(1:num.transfs)]   ]    ,rd.decs.offs )
        coefs.se.Ash <- get.rounded.char( dat.row[, vns.coef.se.ws.Ash[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.ADL <- get.rounded.char( dat.row[, vns.coef.se.ws.ADL[c(1:num.transfs)]  ]     ,rd.decs.offs )
        
        
        coefs.se.NDF.d <- get.rounded.char(  dat.row[,vns.coef.se.ws.NDF_Dig[c(1:num.transfs)]  ]     ,rd.decs.offs )
        coefs.se.OM.d <- get.rounded.char(  dat.row[,vns.coef.se.ws.OM_Dig[c(1:num.transfs)]   ]    ,rd.decs.offs )
        coefs.se.DM.d <- get.rounded.char( dat.row[, vns.coef.se.ws.DM_Dig[c(1:num.transfs)]  ]     ,rd.decs.offs )
        
        # EXTRACT SIGNIFICANCE BY VARIABLE CATEGORY
        intercept.sign <- dat.row[,vn.coef.sign.ws.intercept] 
        offset.sign <-  dat.row[,vn.coef.sign.ws.offset ] 
        
        coef.sign.GRAZ <- dat.row[,  vn.coef.sign.ws.GRAZ  ] 
        coef.sign.EXOT <- dat.row[,  vn.coef.sign.ws.EXOT  ] 
        
        coefs.sign.BW <- dat.row[,  vns.coef.sign.ws.BW[c(1:num.transfs)]   ] 
        coefs.sign.MBW <- dat.row[,  vns.coef.sign.ws.MBW[c(1:num.transfs)]   ] 
        coefs.sign.ADG <-  dat.row[,  vns.coef.sign.ws.ADG[c(1:num.transfs)]   ] 
        coefs.sign.BW_fM <-  dat.row[,  vns.coef.sign.ws.BW_frac_Mat[c(1:num.transfs)]   ] 
        coefs.sign.MY <- dat.row[,  vns.coef.sign.ws.MY[c(1:num.transfs)]   ] 
        
        coefs.sign.NDF <- dat.row[,  vns.coef.sign.ws.NDF[c(1:num.transfs)]   ] 
        coefs.sign.ADF <- dat.row[,  vns.coef.sign.ws.ADF[c(1:num.transfs)]   ] 
        coefs.sign.CP <- dat.row[,  vns.coef.sign.ws.CP[c(1:num.transfs)]   ] 
        coefs.sign.EE <-  dat.row[,  vns.coef.sign.ws.EE[c(1:num.transfs)]   ] 
        coefs.sign.Ash <- dat.row[,  vns.coef.sign.ws.Ash[c(1:num.transfs)]   ] 
        coefs.sign.ADL <-  dat.row[,  vns.coef.sign.ws.ADL[c(1:num.transfs)]   ] 
        
        
        coefs.sign.NDF.d <-  dat.row[,  vns.coef.sign.ws.NDF_Dig[c(1:num.transfs)]   ] 
        coefs.sign.OM.d <- dat.row[,  vns.coef.sign.ws.OM_Dig[c(1:num.transfs)]   ]
        coefs.sign.DM.d <- dat.row[,  vns.coef.sign.ws.DM_Dig[c(1:num.transfs)]   ] 
        
        
        # Standard error of coefficients
        if (   mc == model.class.GBR & report.GBR.stability  ){  # If model class is GBR, then estimate coefficient SEs from confint command
          
          
          
          
          #   gbr.mod.obj <- de.listify(dat.row[, vn.mod.object.ws]) ; gbr.m.stop <- dat.row[, vn.m.stop]   # }
          
          #   gbr.SEs <- confint( gbr.mod.obj , B = 100, level = 0.6827)
          
          #   gbr.SEs <- gbr.SEs$confint 
          
          
          stabsel.q.value <- num.rhs.vars - 1 
          
          # Compute model stability metrics
          stab <- stabsel(  gbr.mod.obj  , q = stabsel.q.value , cutoff = stabsel.cutoff.value )
          
          stab.probs <- stab$max 
          
          
    
            # Stability metrics
            intercept.stability <-  stab.probs['(Intercept)']
            
            BW.stability <-  stab.probs[  pred.var.BW]
            ADG.stability <-  stab.probs[  pred.var.ADG]
            MY.stability <-  stab.probs[ pred.var.MY]
            
            NDF.stability <-  stab.probs[ pred.var.NDF]
            ADF.stability <-  stab.probs[  pred.var.ADF]
            ADL.stability <-  stab.probs[  pred.var.ADL ]
            
            CP.stability <-  stab.probs[  pred.var.CP ]
            EE.stability <-  stab.probs[  pred.var.EE ]
            Ash.stability <-  stab.probs[  pred.var.Ash ]
            
            NDF.d.stability <-  stab.probs[  pred.var.NDF_Dig ]
            OM.d.stability <-  stab.probs[  pred.var.OM_Dig ]
            DM.d.stability <-  stab.probs[  pred.var.DM_Dig ]
            
            
          
            } else{
            
            
            intercept.stability <-  0
            
            BW.stability <-  0
            ADG.stability <-  0
            MY.stability <-  0
            
            NDF.stability <-  0
            ADF.stability <-  0
            ADL.stability <-  0
            
            CP.stability <-  0
            EE.stability <-  0
            Ash.stability <-  0
            
            NDF.d.stability <-  0
            OM.d.stability <-  0
            DM.d.stability <-  0
            
          }
          
        
        # Add significance levels right after the coefficient
        if (  !is.na( intercept ) & !is.na(intercept.se) )  {  intercept <- str_c(  intercept,   stat.significance( as.numeric(intercept) ,  as.numeric(intercept.se) , anim.samp ,  num.rhs.vars  , TRUE ))  }
        if (  !is.na( offset ) & !is.na( offset.se) )  {  offset <- str_c(  offset,   stat.significance( as.numeric( offset ) ,  as.numeric( offset.se ) , anim.samp ,  num.rhs.vars  , TRUE ))  }
        
        
        
        if (  !is.na( coef.GRAZ ) & !is.na(coef.se.GRAZ) )  {  coef.GRAZ <- str_c(  coef.GRAZ ,   stat.significance( as.numeric(coef.GRAZ) ,  as.numeric(coef.se.GRAZ) , anim.samp ,  num.rhs.vars  , TRUE ))  }
        if (  !is.na( coef.EXOT ) & !is.na(coef.se.EXOT) )  {  coef.EXOT <- str_c(  coef.EXOT ,   stat.significance( as.numeric(coef.EXOT) ,  as.numeric(coef.se.EXOT) , anim.samp ,  num.rhs.vars  , TRUE ))  }
        
        
         for (v in 1 : num.transfs ){  if (  is.na( coefs.BW[v] ) | is.na(coefs.se.BW[v])) {   next } else {  coefs.BW[v] <- str_c(  coefs.BW[v] ,   stat.significance( as.numeric(coefs.BW[v]) ,  as.numeric(coefs.se.BW[v]) , anim.samp ,  num.rhs.vars  , TRUE ))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.BW_fM[v]) | is.na(coefs.se.BW_fM[v])) {   next } else {  coefs.BW_fM[v] <- str_c(  coefs.BW_fM[v] ,   stat.significance( as.numeric(coefs.BW_fM[v]) ,  as.numeric(coefs.se.BW_fM[v]) , anim.samp ,  num.rhs.vars  , TRUE ))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.MBW[v] ) | is.na(coefs.se.MBW[v])) {   next } else {  coefs.MBW[v] <- str_c(  coefs.MBW[v] ,   stat.significance( as.numeric(coefs.MBW[v]) ,  as.numeric(coefs.se.MBW[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.ADG[v]) | is.na(coefs.se.ADG[v]) )  {   next } else {  coefs.ADG[v] <- str_c(  coefs.ADG[v] ,   stat.significance( as.numeric(coefs.ADG[v]) ,  as.numeric(coefs.se.ADG[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.MY[v] ) | is.na(coefs.se.MY[v])) {   next } else {  coefs.MY[v] <- str_c(  coefs.MY[v] ,   stat.significance( as.numeric(coefs.MY[v]) ,  as.numeric(coefs.se.MY[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
   
          for (v in 1 : num.transfs ){  if (  is.na( coefs.NDF[v] ) | is.na(coefs.se.NDF[v])  ) {   next } else {  coefs.NDF[v] <- str_c(  coefs.NDF[v] ,   stat.significance( as.numeric(coefs.NDF[v]) ,  as.numeric(coefs.se.NDF[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.ADF[v] ) | is.na(coefs.se.ADF[v])  ) {   next } else {  coefs.ADF[v] <- str_c(  coefs.ADF[v] ,   stat.significance( as.numeric(coefs.ADF[v]) ,  as.numeric(coefs.se.ADF[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.CP[v] ) | is.na(coefs.se.CP[v]) ) {   next } else {  coefs.CP[v] <- str_c(  coefs.CP[v] ,   stat.significance( as.numeric(coefs.CP[v]) ,  as.numeric(coefs.se.CP[v]) , anim.samp ,  num.rhs.vars  , TRUE ))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.EE[v] ) | is.na(coefs.se.EE[v]) ) {   next } else {  coefs.EE[v] <- str_c(  coefs.EE[v] ,   stat.significance( as.numeric(coefs.EE[v]) ,  as.numeric(coefs.se.EE[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.Ash[v]) | is.na(coefs.se.Ash[v] ) ) {   next } else {  coefs.Ash[v] <- str_c(  coefs.Ash[v] ,   stat.significance( as.numeric(coefs.Ash[v]) ,  as.numeric(coefs.se.Ash[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.ADL[v] ) | is.na(coefs.se.ADL[v]) ) {   next } else {  coefs.ADL[v] <- str_c(  coefs.ADL[v] ,   stat.significance( as.numeric(coefs.ADL[v]) ,  as.numeric(coefs.se.ADL[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        
        
        for (v in 1 : num.transfs ){  if (  is.na( coefs.NDF.d[v] ) | is.na(coefs.se.NDF.d[v]) ) {   next } else {  coefs.NDF.d[v] <- str_c(  coefs.NDF.d[v] ,   stat.significance( as.numeric(coefs.NDF.d[v]) ,  as.numeric(coefs.se.NDF.d[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
        for (v in 1 : num.transfs ){  if (  is.na( coefs.OM.d[v] ) | is.na(coefs.se.OM.d[v]) ) {   next } else {  coefs.OM.d[v] <- str_c(  coefs.OM.d[v] ,   stat.significance( as.numeric(coefs.OM.d[v]) ,  as.numeric(coefs.se.OM.d[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}

        for (v in 1 : num.transfs ){  if (  is.na( coefs.DM.d[v] ) | is.na(coefs.se.DM.d[v]) ) {   next } else {  coefs.DM.d[v] <- str_c(  coefs.DM.d[v] ,   stat.significance( as.numeric(coefs.DM.d[v]) ,  as.numeric(coefs.se.DM.d[v]) , anim.samp ,  num.rhs.vars  , TRUE))  }}
       
        
         
        
        form.GRAZ <- coef.GRAZ
        form.EXOT <- coef.EXOT
        forms.BW <- coefs.BW
        forms.BW_fM <- coefs.BW_fM
        forms.MBW <- coefs.MBW
        
        forms.ADG <- coefs.ADG
        forms.MY <- coefs.MY
        
        forms.NDF <- coefs.NDF
        forms.ADF <- coefs.ADF
        forms.CP <- coefs.CP
        forms.EE <- coefs.EE
        forms.Ash <- coefs.Ash
        forms.ADL <- coefs.ADL
        
        forms.NDF.d <- coefs.NDF.d
        forms.OM.d <- coefs.OM.d
        forms.DM.d <- coefs.DM.d
        
        cl.brck <- ') '  ; op.brck <- '('
        
        if (  !is.na( form.GRAZ ) ) {    form.GRAZ <- str_c( form.GRAZ ,   op.brck , coef.se.GRAZ , cl.brck ,   gen.var.alias( GRAZ.var )  )    }   
        if (  !is.na( form.EXOT ) ) {    form.EXOT <- str_c( form.EXOT ,   op.brck , coef.se.EXOT , cl.brck ,   gen.var.alias( EXOT.var )  )    }   
        
        
for (v in 1 : num.transfs ){  if (  is.na( coefs.BW[v] ) ) {   next } else {  forms.BW[v] <- str_c( coefs.BW[v] ,   op.brck , coefs.se.BW[v] , cl.brck ,   gen.var.alias(all.BW.vars[v]  )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.MBW[v] ) ) {   next } else {  forms.MBW[v] <- str_c( coefs.MBW[v] ,  op.brck , coefs.se.MBW[v] , cl.brck ,   gen.var.alias(all.MBW.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.BW_fM[v] ) ) {   next } else {  forms.BW_fM[v] <- str_c( coefs.BW_fM[v] ,   op.brck , coefs.se.BW_fM[v] , cl.brck ,   gen.var.alias(all.BW_frac_Mat.vars[v] )  )    }   }

for (v in 1 : num.transfs ){  if (  is.na( coefs.ADG[v] ) ) {   next } else {  forms.ADG[v] <- str_c( coefs.ADG[v] ,   op.brck , coefs.se.ADG[v] , cl.brck ,   gen.var.alias(all.ADG.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.MY[v] ) ) {   next } else {  forms.MY[v] <- str_c( coefs.MY[v] ,  op.brck , coefs.se.MY[v] , cl.brck ,   gen.var.alias(all.MY.vars[v] )  )    }   }

for (v in 1 : num.transfs ){  if (  is.na( coefs.NDF[v] ) ) {   next } else {  forms.NDF[v] <- str_c( coefs.NDF[v] ,   op.brck , coefs.se.NDF[v] , cl.brck ,   gen.var.alias(all.NDF.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.ADF[v] ) ) {   next } else {  forms.ADF[v] <- str_c( coefs.ADF[v] ,   op.brck , coefs.se.ADF[v] , cl.brck ,   gen.var.alias(all.ADF.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.CP[v] ) ) {   next } else {  forms.CP[v] <- str_c( coefs.CP[v] ,   op.brck , coefs.se.CP[v] , cl.brck ,   gen.var.alias(all.CP.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.EE[v] ) ) {   next } else {  forms.EE[v] <- str_c( coefs.EE[v] ,   op.brck , coefs.se.EE[v] , cl.brck ,   gen.var.alias(all.EE.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.Ash[v] ) ) {   next } else {  forms.Ash[v] <- str_c( coefs.Ash[v] ,   op.brck , coefs.se.Ash[v] , cl.brck ,   gen.var.alias(all.Ash.vars[v] )  )    }   }

        
for (v in 1 : num.transfs ){  if (  is.na( coefs.NDF.d[v] ) ) {   next } else {  forms.NDF.d[v] <- str_c( coefs.NDF.d[v] ,  op.brck , coefs.se.NDF.d[v] , cl.brck ,   gen.var.alias(all.NDF_digest.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.OM.d[v] ) ) {   next } else {  forms.OM.d[v] <- str_c( coefs.OM.d[v] ,   op.brck , coefs.se.OM.d[v] , cl.brck ,   gen.var.alias(all.OM_digest.vars[v] )  )    }   }
for (v in 1 : num.transfs ){  if (  is.na( coefs.DM.d[v] ) ) {   next } else {  forms.DM.d[v] <- str_c( coefs.DM.d[v] ,  op.brck , coefs.se.DM.d[v] , cl.brck ,   gen.var.alias(all.DM_digest.vars[v] )  )    }   }


        # R form.GRAZ <- coef.GRAZ
        
        # Remove NA elements
        forms.BW <- forms.BW[ which( !is.na(forms.BW)  )    ]
        forms.BW_fM <- forms.BW_fM[ which( !is.na(forms.BW_fM)  )    ]
        forms.MBW <- forms.MBW[ which( !is.na(forms.MBW)  )    ]
        
        forms.ADG <- forms.ADG[ which( !is.na(forms.ADG)  )    ]
        forms.MY <- forms.MY[ which( !is.na(forms.MY)  )    ]
        
        
        forms.NDF <- forms.NDF[ which( !is.na(forms.NDF)  )    ]
        forms.ADF <- forms.ADF[ which( !is.na(forms.ADF)  )    ]
        forms.CP <- forms.CP[ which( !is.na(forms.CP)  )    ]
        forms.EE <- forms.EE[ which( !is.na(forms.EE)  )    ]
        forms.Ash <- forms.Ash[ which( !is.na(forms.Ash)  )    ]
        forms.ADL <- forms.ADL[ which( !is.na(forms.ADL)  )    ]
        
        forms.NDF.d <- forms.MY[ which( !is.na(forms.NDF.d)  )    ]
        forms.OM.d <- forms.MY[ which( !is.na(forms.OM.d)  )    ]
        forms.DM.d <- forms.MY[ which( !is.na(forms.DM.d)  )    ]
        
        
        # FORMULA STRING CONCATENATION
        pls <- ' + ' ; space <- ' '
        
        if (  !is.na(intercept) & !is.na(intercept.se ) )   { form.intercept <- str_c( intercept , '(', intercept.se , ')'  )  } else { form.intercept  <- ''}
        
        form.str <- str_c( 'DMI = ' , form.intercept   )
        
        if ( mc  ==  model.class.GBR ){ 
          
          if (  !is.na( offset ) & !is.na( offset.se ) )   {  
            
            if (  !is.na(intercept) & !is.na(intercept.se ) )   {  form.offset <- str_c( ' + ' , offset , '(', offset.se , ')'  )    } 
            if (  is.na(intercept) | is.na(intercept.se ) )   { form.offset <- str_c( offset , '(', offset.se , ')'  )    } 
            
          } else { form.offset  <- ''}
          
          
          form.str <- str_c( form.str ,    form.offset   ) 
          }
           

            
           
         
        
        # If element 1 == -1 ; add a space
        if ( !is.na(form.GRAZ) & str_sub(form.GRAZ, 1, 1) == '-' ){     form.GRAZ <- str_c('- ' , str_sub(form.GRAZ, start = 2, end = nchar(form.GRAZ))   )        }
        if ( !is.na(form.EXOT) & str_sub(form.EXOT, 1, 1) == '-' ){     form.EXOT <- str_c('- ' , str_sub(form.EXOT, start = 2, end = nchar(form.EXOT))   )        }
        
        if (  any(!is.na(forms.BW))  ) { for (e in forms.BW){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.BW[which(forms.BW == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
          if (  any(!is.na(forms.MBW))  ) { for (e in forms.MBW){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.MBW[which(forms.MBW == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
            if (  any(!is.na(forms.BW_fM))  ) { for (e in forms.BW_fM){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.BW_fM[ which(forms.BW_fM == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
              if (  any(!is.na(forms.MY))  ) { for (e in forms.MY){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.MY[which(forms.MY == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
                if (  any(!is.na(forms.ADG))  ) { for (e in forms.ADG){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.ADG[which(forms.ADG == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                  if (  any(!is.na(forms.NDF))  ) { for (e in forms.NDF){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.NDF[which(forms.NDF == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
                    if (  any(!is.na(forms.ADF))  ) { for (e in forms.ADF){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.ADF[which(forms.ADF == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                      if (  any(!is.na(forms.CP))  ) { for (e in forms.CP){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.CP[which(forms.CP == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
                        if (  any(!is.na(forms.EE))  ) { for (e in forms.EE){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.EE[which(forms.EE == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
                          if (  any(!is.na(forms.Ash))  ) { for (e in forms.Ash){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.Ash[which(forms.Ash == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )        }}}
                            if (  any(!is.na(forms.ADL))  ) { for (e in forms.ADL){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.ADL[which(forms.ADL == e)]  <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                              if (  any(!is.na(forms.NDF.d))  ) { for (e in forms.NDF.d){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.NDF.d[which(forms.NDF.d == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                                if (  any(!is.na(forms.OM.d))  ) { for (e in forms.OM.d){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.OM.d[which(forms.OM.d == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                                  if (  any(!is.na(forms.DM.d))  ) { for (e in forms.DM.d){ if ( str_sub(e, 1, 1) == '-'   ) {  forms.DM.d[ which(forms.DM.d == e)] <- str_c('- ' , str_sub( e, start = 2, end = nchar(e))   )         }}}
                                    
        
      
      
       if (  !is.na(form.GRAZ)  ) { if ( str_sub(form.GRAZ, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   form.GRAZ   )  } else { form.str <- str_c( form.str , space ,  form.GRAZ   )} }
        if (  !is.na(form.EXOT)  ) { if ( str_sub(form.EXOT, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   form.EXOT   )  } else { form.str <- str_c( form.str , space ,  form.EXOT   )} }
        
        
        if (  any(!is.na(forms.BW))  ) { for (e in forms.BW){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.BW_fM))  ) { for (e in forms.BW_fM){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.MBW))  ) { for (e in forms.MBW){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        
        if (  any(!is.na(forms.MY))  ) { for (e in forms.MY){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.ADG))  ) { for (e in forms.ADG){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        
        if (  any(!is.na(forms.NDF))  ) { for (e in forms.NDF){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.ADF))  ) { for (e in forms.ADF){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.CP))  ) { for (e in forms.CP){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        
        if (  any(!is.na(forms.EE))  ) { for (e in forms.EE){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.Ash))  ) { for (e in forms.Ash){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.ADL))  ) { for (e in forms.ADL){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        
        if (  any(!is.na(forms.NDF.d))  ) { for (e in forms.NDF.d){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.OM.d))  ) { for (e in forms.OM.d){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        if (  any(!is.na(forms.DM.d))  ) { for (e in forms.DM.d){ if ( str_sub(e, 1, 1) != '-'   ) {  form.str <- str_c( form.str ,  pls ,   e   )  } else { form.str <- str_c( form.str , space ,   e   )} }}
        
        
      
        dat.out[ r.count  , 'mod.class'  ] <- model.classes.labels.abbv[ mc ]
        dat.out[ r.count  , 'formula'  ] <- form.str 
        
        # Numeric performance metrics

        dat.out[ r.count   , 'ccc' ] <-      sprintf("%.2f",dat.row[,vn.ws.w.CCC] )
        dat.out[ r.count   , 'adj.r2' ] <-      sprintf("%.2f",dat.row[,vn.ws.w.R2] )
        dat.out[ r.count   , 'adj.r2.ucb' ] <-      sprintf("%.2f",dat.row[,vn.R2.ucb ] )
        dat.out[ r.count   , 'rmse' ] <-     sprintf("%.2f",dat.row[,vn.ws.w.RMSE]  )
        dat.out[ r.count   , 'nrmse' ] <-     sprintf("%.1f",dat.row[,vn.ws.w.nRMSE]  )
        dat.out[ r.count   , 'loop.iter' ] <-    r.count
        
      if (FALSE){
      # stability selection metrics
      dat.out[ r.count  , 'intercept.stability'  ] <-     intercept.stability 
      
      dat.out[ r.count  , 'BW.stability'  ]        <-     BW.stability 
      dat.out[ r.count , 'ADG.stability'  ]       <-     ADG.stability 
      dat.out[ r.count , 'MY.stability'  ]       <-     MY.stability 
      
      dat.out[ r.count , 'NDF.stability'  ] <-     NDF.stability 
      dat.out[ r.count , 'ADF.stability'  ] <-     ADF.stability 
      dat.out[ r.count , 'ADL.stability'  ] <-     ADL.stability 
      
      
      dat.out[ r.count  , 'CP.stability'  ] <-     CP.stability 
      dat.out[ r.count  , 'EE.stability'  ] <-     EE.stability 
      dat.out[ r.count  , 'Ash.stability'  ] <-     Ash.stability 
      
      }
      
        #   if (  mc == model.class.ME ) { break}
        
      if ( mc == model.class.ME & FALSE ){
        
      me.mod.obj <- de.listify(dat.row[, vn.mod.object.ws ]) 
      
      
      sum.table <- coef(summary(me.mod.obj))  # Method 1 - Satterthwaite
      sum.table <- coef(summary(me.mod.obj, ddf = "Kenward-Roger")) # Method 2
      
      # Extract just the t-values
      t.vals <- sum.table[,"t value"]
      p.vals <- sum.table[,"Pr(>|t|)"]
      
     # p.vals.summd <- 
      
      
      
      t.val.intercept <- round(t.vals['(Intercept)'], 2)
      
      t.val.BW <- round(t.vals[  pred.var.BW], 2)
      t.val.ADG <- round(t.vals[  pred.var.ADG], 2)
      t.val.MY <- round(t.vals[  pred.var.MY], 2)
      
      
      t.val.NDF <- round(t.vals[  pred.var.NDF ], 2)
      t.val.ADF <- round(t.vals[  pred.var.ADF ], 2)
      t.val.ADL <- round(t.vals[   pred.var.ADL ], 2)
      
      
      t.val.CP <- round(t.vals[  pred.var.CP ], 2)
      t.val.EE <- round(t.vals[  pred.var.EE ], 2)
      t.val.Ash <- round(t.vals[  pred.var.Ash ], 2)
      
      
      t.val.NDF.d <- round(t.vals[  pred.var.NDF_Dig ], 2)
      t.val.OM.d <- round(t.vals[  pred.var.OM_Dig ], 2)
      t.val.DM.d <- round(t.vals[  pred.var.DM_Dig ], 2)
      
      p.val.intercept <- round(p.vals['(Intercept)'] , 3)
      
      p.val.BW <- round(p.vals[ pred.var.BW], 3)
      p.val.ADG <- round(p.vals[pred.var.ADG], 3)
      p.val.MY <- round(p.vals[pred.var.MY], 3)
      
      
      p.val.NDF <- round(p.vals[  pred.var.NDF], 3)
      p.val.ADF  <- round(p.vals[  pred.var.ADF], 3)
      p.val.ADL <- round(p.vals[  pred.var.ADL], 3)
      
      
      p.val.CP <- round(p.vals[pred.var.CP],3)
      p.val.EE <- round(p.vals[pred.var.EE],3)
      p.val.Ash <- round(p.vals[pred.var.Ash],3)
      
      p.val.NDF.d <- round(p.vals[pred.var.NDF_Dig],3)
      p.val.OM.d <- round(p.vals[pred.var.OM_Dig],3)
      p.val.DM.d <- round(p.vals[pred.var.DM_Dig],3)
      
      
      
      # stability selection metrics
      dat.out[ r.count  , 't.stat.intercept'  ] <- t.val.intercept 
      
      dat.out[ r.count , 't.stat.BW'  ] <- t.val.BW
      dat.out[ r.count  , 't.stat.ADG'  ] <- t.val.ADG
      dat.out[ r.count  , 't.stat.MY'  ] <- t.val.MY
      
      
      dat.out[ r.count , 't.stat.NDF'  ] <- t.val.NDF
      dat.out[ r.count , 't.stat.ADF'  ] <- t.val.ADF
      dat.out[ r.count , 't.stat.ADL'  ] <- t.val.ADL
      
      
      dat.out[ r.count , 't.stat.CP'  ] <- t.val.CP
      dat.out[ r.count , 't.stat.EE'  ] <- t.val.EE
      dat.out[ r.count , 't.stat.Ash'  ] <- t.val.Ash
      
      dat.out[ r.count , 't.stat.NDF.d'  ] <- t.val.NDF.d
      dat.out[ r.count , 't.stat.OM.d'  ] <- t.val.OM.d
      dat.out[ r.count , 't.stat.DM.d'  ] <- t.val.DM.d
      
    #  dat.out[ r.count , 'p.stat.intercept'  ] <- p.val.intercept 
    #  dat.out[ r.count  , 'p.stat.BW'  ] <- p.val.BW
    #  dat.out[ r.count  , 'p.stat.ADG'  ] <- p.val.ADG
     # dat.out[ r.count  , 'p.stat.NDF'  ] <- p.val.NDF
    #  dat.out[ r.count  , 'p.stat.CP'  ] <- p.val.CP
      
      
      }
      
      }  # Data tabulation

      r.count <- r.count + 1
      
    }}}}}}


#  nrow(dat.out)
#  colnames( dat.out)
#  View(dat.out)
colnames( dat.out )


# Sub-divide dataframe by breed/sex
dat.out.Bind.fe <- dat.out[  dat.out$breed ==  1 & dat.out$sex == 2 , -c(which(colnames(dat.out) %in% c('species', 'breed' , 'sex' , 'phys.stat')))  ]
dat.out.ml <- dat.out[  dat.out$sex == 1 , -c(which(colnames(dat.out) %in% c('species', 'breed' , 'sex' , 'phys.stat')))  ]
dat.out.Exot.fe <- dat.out[  dat.out$breed ==  2 & dat.out$sex == 2 , -c(which(colnames(dat.out) %in% c('species', 'breed' , 'sex' , 'phys.stat')))  ]




write.xlsx(   dat.out.Bind.fe , str_c(results.out.dir.bv.data, "results.summary.table.Bind.female.xlsx") )
write.xlsx(   dat.out.ml , str_c(results.out.dir.bv.data, "results.summary.table.male.all.xlsx") )
write.xlsx(   dat.out.Exot.fe , str_c(results.out.dir.bv.data, "results.summary.table.Exot.female.xlsx") )


