# Gradient tree boosting and mixed-effects gradient tree boosting (BoostMERT)
#
# The functions in this file were written by Marie Salditt, Sarah Humberg and
# Steffen Nestler and published with the following article at
# https://osf.io/kuzf6 (files gtb.R and MEM_Boosting_VersionMERT.R).
#
#   Salditt, M., Humberg, S., & Nestler, S. (2023). Gradient tree boosting for
#   hierarchical data. Multivariate Behavioral Research, 58(5), 911-937.
#   https://doi.org/10.1080/00273171.2022.2146638
#
# The two files are joined here. The line that loads gtb.R from the second
# file was removed and this header was added. The code is otherwise unchanged.
# Please cite the article above when you use these functions.
#
# In this repository, fit_boostmert() in R/models.R calls mem_boost_mert() and
# predict.gtb().


################################################################################
# Function for gradient tree boosting
################################################################################

library(rpart)


gtb <- function( formula, data = NULL,
                 loss = c( "L2", "L1", "Huber" ),
                 n.trees = 100,
                 shrinkage = 0.1,
                 interaction.depth = 1,
                 bag.fraction = 0.5,
                 minsplit = 20, 
                 cp = 0.01,
                 seed = NULL ) 
{ 
  
  if (missing(loss)) {
    stop('A loss function needs to be specified')
  }
  
  if (loss != "L1" & loss != "L2" & loss != "Huber") {
    stop('undefined loss function')
  }
  
  #-----------------------------------------------------------------------------
  # Some preparations
  #-----------------------------------------------------------------------------
  #- get X
  PredNames <- attr( stats::terms( formula ), "term.labels" )
  X <- model.frame(terms(reformulate(PredNames)), data = data)
  
  #- get y
  OutcomeName <- formula[[2]]
  y <- data[ , toString( OutcomeName )]
  
  #- get subsample size
  n <- nrow(X)
  subsample.n <- floor(n * bag.fraction)
  
  #- things for saving
  trees <- vector( "list", n.trees )
  inbag <- matrix(0, ncol = n.trees, nrow = n)
  outcome <-  matrix(NA, ncol = n.trees, nrow = n)
  preds <- matrix( NA, ncol = n.trees, nrow = n )
  leaves <-  matrix(NA, ncol = n.trees, nrow = n)
  
  #- create a vector of seeds
  if (!is.null( seed )) {
    seeds <- seq(from = seed, to = seed + n.trees - 1, by = 1)
  }
  
  #-----------------------------------------------------------------------------
  # Step 1: Initialize f
  #-----------------------------------------------------------------------------
  if (loss == "L2") {
    f <- rep( mean(y), n )
  } else {
    f <- rep( median(y), n )
  }
  
  f0 <- unique(f) # save initializing value
  
  #-----------------------------------------------------------------------------
  # Step 2
  #-----------------------------------------------------------------------------
  # Loop over a total of n.trees iterations
  for (m in 1:n.trees) {
    
    #- a: Get a subsample:
    if (!is.null( seed )) {
      set.seed( seeds[m] )
    }
    inbag.idx <- sample( n, replace = F, size = subsample.n )
    ysub <- y[ inbag.idx ]
    Xsub <- data.frame( X[ inbag.idx, ] )
    colnames(Xsub) <- colnames(X) # to make sure that variables are found when
    # using rpart:::pred.rpart( fit, rpart:::rpart.matrix( X ) )
    inbag[ inbag.idx, m ] <- 1 
    
    #- b: Compute the negative gradient of L at predictions of function f_m-1
    #  for squared error loss, the negative gradient is just the residual
    fsub <- f[ inbag.idx ]
    dsub <- ysub - fsub
    if (loss == "L2") {
      r <- dsub
    } else if (loss == "L1") {
      r <- sign( dsub )
    } else {
      delta <- 1.345 * mad( dsub, constant = 1 ) # as in Lutz et al (2008)
      abs_e <- abs(dsub)
      r <- ifelse( abs_e <= delta, dsub, delta * sign( dsub ) ) 
    }
    outcome[ inbag.idx, m ] <- r
    
    #- c: Fit a regression tree to the target r
    fit <- rpart::rpart( r ~ ., data = Xsub, method = "anova", 
                         control = list( cp = cp, xval = 0, 
                                         maxdepth = interaction.depth,
                                         minsplit = minsplit) )
    
    # save leave indices for full training sample 
    leaves[, m ] <- rpart:::pred.rpart( fit, rpart:::rpart.matrix( X ) )
    
    #- d: Compute new predictions per region
    if (loss == "L2") {
      gamma <- as.vector( predict( fit, newdata = X ) )
      
    } else if (loss == "L1") {
      
      # save median per leaf and replace the leaf predictions in the tree
      # by the median values
      inbagLeaves <- factor( leaves[ inbag.idx, m] )
      leavesPreds <- cbind.data.frame( leaves = inbagLeaves,
                                       median = ave( dsub, inbagLeaves, FUN = median ) )
      # use cbind.data.frame instead of data.frame to stop cbind from
      # converting factor values into numerics
      
      adjPreds <- unique(leavesPreds)
      adjPreds[, 1] <- as.numeric(levels(adjPreds[, 1]))[adjPreds[, 1]]
      # transform leaves (factor) to a numeric using the factor values as numbers
      # (factor values correspond to rows in the tree frame)
      
      # replace the predictions in the fit object
      fit$frame[adjPreds[, 1], ]$yval <- adjPreds[,2]
      
      # now get leaf predictions for the full training sample
      gamma <- as.vector( predict( fit, newdata = X ) )
      leaves[, m ] <- rpart:::pred.rpart( fit, rpart:::rpart.matrix( X ) )
      
    } else {
      
      # compute the Huber loss leaf predictions as in Friedman (2001)
      inbagLeaves <- factor( leaves[ inbag.idx, m] )
      leavesPreds <- cbind.data.frame( leaves = inbagLeaves,
                                       predsTMP1 = ave( dsub, inbagLeaves, FUN = median ),
                                       leaveN = ave( dsub, inbagLeaves, FUN = length ) )
      leavesPreds$predsTMP2 <-  sign( dsub - leavesPreds$predsTMP1 ) *
        pmin( delta, abs( dsub - leavesPreds$predsTMP1 ) )
      leavesPreds <- merge( leavesPreds[, 1:3],
                            aggregate( predsTMP2 ~ leaves, data = leavesPreds, FUN = sum) )
      leavesPreds$preds <- with(leavesPreds, 
                                predsTMP1 + 1/leaveN * predsTMP2 ) 
      
      adjPreds <- unique( leavesPreds[, c("leaves", "preds")])  
      adjPreds[, 1] <- as.numeric(levels(adjPreds[, 1]))[adjPreds[, 1]]
      
      # replace the predictions in the fit object
      fit$frame[adjPreds[, 1], ]$yval <- adjPreds[,2]
      
      # get leaf predictions for the full training sample
      gamma <- as.vector( predict( fit, newdata = X ) )
      leaves[, m ] <- rpart:::pred.rpart( fit, rpart:::rpart.matrix( X ) )
    }
    
    trees[[m]] <- fit
    
    #- e: Update overall prediction
    f <- f + shrinkage * gamma
    
    #- some additional output:
    preds[,m] <- shrinkage * gamma
    
  }
  out <- list( trees = trees, fhat = f, initF = f0,
               preds = preds,
               inbag = inbag, outcome = outcome, leaves = leaves,
               loss = loss, mean.y = mean(y), median.y = median(y),
               shrinkage = shrinkage, formula = formula, n.trees = n.trees )
  class(out) <- "gtb"
  return(out)
} 


#===============================================================================
# function for generating predictions from a gtb or MEMBoost object 
# (In case of MEMboost objects, random effect predictions have to be added
# separately)

predict.gtb <- function(object, X, n.trees){
  
  #- check whether object is a MEM boosting or a standard gtb object
  if( class(object) == "MEMBoost" ){
    modification <- object$modification # extract modification argument
    object <- object$boosting_ensemble  # now use only the boosting object to generate predictions 
  } else {
    modification <- FALSE # for not getting an error in the if statement below when class is "gtb"
  }
  
  if (missing(n.trees)) { # per default use all trees in the ensemble for prediction
    n.trees <- object$n.trees
  }
  
  #- get X 
  PredNames <- attr( stats::terms( object$formula ), "term.labels" )
  X <- model.frame(terms(reformulate(PredNames)), data = X)

  shrinkage <- object$shrinkage
  
  #- get predictions from the ntree base learners and multiply with learning rate
  fit_pred_trees <- sapply( 1:n.trees, function(i) {
    shrinkage * predict(object$trees[[i]],
                               newdata = X,
                               type = "vector") } )
  
  #- sum all the predictions
  # the initializing predictions need to be added separately
  f0 <- object$initF
  if (modification == "beta") { # add the estimated intercept to the predictions
    estIntercept <- object$fixeffs[1, ]
    f0 <- f0 + as.vector( estIntercept )
    } 

  
  if ( is.null( dim(fit_pred_trees) ) ){ 
    fit_pred <- f0 + sum(fit_pred_trees)
  } else { 
    fit_pred <- f0 + apply( fit_pred_trees, 1, sum )
  }
  
  
  return(fit_pred)
}


################################################################################
# MEM boosting - Version MERT
################################################################################




#===============================================================================
# function for checking convergence

mem_boost_gll <- function( Z = NULL, ID = NULL, bhat = NULL,
                           ehat = NULL, UniqueID = NULL, NID = NULL,
                           D = NULL, Sigma2 = NULL )
{
  #- define ll:
  ll <- 0
  #- compute inverse and determinant of D:
  invD <- solve( D )
  logD <- as.numeric( determinant( D, log = TRUE )$modulus )
  #- let's go:
  for ( ii in 1:NID ) {
    #- get index variable:
    idx <- which( ID == UniqueID[ii] ) 
    #- get person data:
    ei <- ehat[idx]
    Zi <- Z[idx,,drop = FALSE]
    ni <- dim( Zi )[1]
    Ri <- diag( as.numeric( Sigma2 ), ni )
    #- compute inverse matrix and determinant:
    InvRi <- solve( Ri )
    logR <- as.numeric( determinant( Ri, log = TRUE )$modulus )
    #- compute ll:
    ll <- ll + logD + logR + t(ei)%*%InvRi%*%(ei) + t(bhat[ii,])%*%invD%*%bhat[ii,]
  }
  return(-ll)
}


#===============================================================================

# MERT Boosting

mem_boost_mert <- function( formula, data = NULL, random = NULL,
                            conv_memboost = 0.001, 
                            maxIter_memboost = 100, minIter_memboost = 0,
                            verbose_memboost = FALSE,
                            n.trees = 100, interaction.depth = 1,
                            shrinkage = 0.1, loss = c( "L2", "L1", "Huber" ),
                            modification = c( "none", "beta"), 
                            minsplit = 20, 
                            bag.fraction = 0.5, 
                            seed = NULL,
                            cp = 0.01 ){
  
  
  if(missing(modification)) { modification <- "none" }

  
  if (loss == "L2" & modification != "none") {
    stop('modification only used for L1 or Huber loss')
  }
  
  #===============================================================================
  # STEP 0: PREPARATION
  #===============================================================================
 
  #- Get X
  PredNames <- attr( stats::terms( formula ), "term.labels" )
  X <- model.frame(terms(reformulate(PredNames)), data = data)
  
  #- Get Y
  OutcomeName <- formula[[2]]
  if( length( OutcomeName ) > 1 ) { OutcomeName <- OutcomeName[3] } 
  Y <- data[ , toString( OutcomeName )]
  
  #- Get ID and Z
  FormulaRandom <- random
  NamesRandom <- attr( stats::terms( FormulaRandom ), "term.labels" )
  NamesRandom <- gsub("\\s", "", NamesRandom ) # delete all spaces 
  HasBar <- grepl("|", NamesRandom, fixed=TRUE) 
  if ( any( !HasBar ) ) { stop("'random' must contain a grouping variable after the | symbol.") }
  FormulaRandomSplit <- strsplit( NamesRandom, "\\|", perl = FALSE )[[1]]
  IdVar <- FormulaRandomSplit[2]
  if ( !( IdVar %in% colnames( data ) ) ) { stop("Level-2 identifier not found.") }
  ID <- data[ , toString( IdVar )]    
  FormulaRandom <- stats::formula( paste0("~", FormulaRandomSplit[1], collapse="") ) 
  Z <- model.matrix( FormulaRandom, data )
  
  #- Some initial specifications
  TotalObs <- dim( data )[1]
  UniqueID <- unique( ID )
  NID <- length( UniqueID )
  p <- dim(Z)[2]
  Dhat <- diag( 1, p ) 
  Sigma2hat <- 1  
  bhat <- matrix( 0, nrow = NID , ncol = p )    
  ehat <- rep( 0, TotalObs )
  
  # Some preparations for saving the means of the transformed outcome,
  # of the random intercept and of the boosting ensemble predictions
  # as well as the estimated covariance matrix of the random effects
  # and the estimated error variance per iteration 
  means.Ystar <- NULL
  means.fhat <- NULL
  means.ranint <- NULL
  DhatList <- list()
  errorVarList <- list()
  
  # Dataframe and initializations for the while-loop:
  newdata <- data
  toIterate <- TRUE
  convWarning <- FALSE 
  noIterations <- 0
  llnew <- 0
  
  #- step 5: Start the while loop    
  while ( toIterate ) {
    
    #- Count number of iterations
    noIterations <- noIterations + 1
    llold <- llnew
    
    #===============================================================================
    # STEP 1a: Get an estimate f
    #===============================================================================
    #----------------------------------------------------
    #- (i): compute the transformed outcome Ystar 
    #----------------------------------------------------
    Ystar <- rep( 0, TotalObs )
    for ( ii in 1:NID ) {
      #- get index variable:
      idx <- which( ID == UniqueID[ii] )
      #- get relevant matrices and vectors:
      Yi <- Y[idx]
      Zi <- Z[idx,,drop = FALSE]
      bi <- bhat[ii,]
      Ystar[idx] <- Yi - Zi%*%bi 
    }
    
    meanYstar <- mean(Ystar)
    means.Ystar <- rbind(means.Ystar, meanYstar)
    
    #----------------------------------------------------
    #- (ii): estimate f via gradient tree boosting 
    #----------------------------------------------------
    newdata[,"Ystar"] <- Ystar
    formula <- update.formula(formula, as.formula('Ystar ~ .'))
    tmpGTB <- gtb( formula, data = newdata,
                   n.trees = n.trees, interaction.depth = interaction.depth,
                   loss = loss,
                   shrinkage = shrinkage, minsplit = minsplit,
                   bag.fraction = bag.fraction, seed = seed, cp = cp )
    
    #- get the boosting ensemble predictions
    fhat <- predict.gtb( tmpGTB, newdata[, PredNames], n.trees = n.trees )
    
    means.fhat <- rbind( means.fhat, mean(fhat) )
    
    
    #===============================================================================
    # STEP 1b and STEP 2: Update the random effects and variance components
    #===============================================================================
    
    if (modification == "beta") { # in case of Huber and L1 loss, use modified updating 
      
      #----------------------------------------------------
      #- (iii): compute fixed effects
      #----------------------------------------------------

      XTmp <- model.matrix(X, data = dfsTrain) 
      
      #- to compute new betahat:
      betahat_sum1 <- 0
      betahat_sum2 <- 0
      #- let's go:
      for ( ii in 1:NID ) {
        #- get index variable:
        idx <- which( ID == UniqueID[ii] ) 
        #- get person data:
        Yi <- Y[idx]
        fhati <- fhat[idx]
        ei <- Yi - fhati
        Zi <- Z[idx,,drop = FALSE]
        Xi <- XTmp[idx,,drop = FALSE]
        ni <- dim( Zi )[1]
        Ri <- diag( as.numeric( Sigma2hat ), ni )
        Vi <- Zi%*%Dhat%*%t(Zi) + Ri
        InvVi <- solve( Vi )
        #- compute beta:
        betahat_sum1 <- betahat_sum1 + t(Xi)%*%InvVi%*%Xi 
        betahat_sum2 <- betahat_sum2 + t(Xi)%*%InvVi%*%ei
      }
      betahat <- solve( betahat_sum1 ) %*% betahat_sum2
      
      #----------------------------------------------------
      #- (iv): compute random effects and new epsilon
      # and update Dhat and Sigma2hat
      #----------------------------------------------------
      
      DhatNew <- diag( 0, p ) 
      Sigma2hatNew <- 0
      for ( ii in 1:NID ) {
        idx <- which( ID == UniqueID[ii] ) 
        #- get person data:
        Yi <- Y[idx]
        fhati <- fhat[idx]
        ei <- Yi - fhati
        Zi <- Z[idx,,drop = FALSE]
        Xi <- XTmp[idx,,drop = FALSE]
        ni <- dim( Zi )[1]
        Ri <- diag( as.numeric( Sigma2hat ), ni )
        Vi <- Zi%*%Dhat%*%t(Zi) + Ri
        InvVi <- solve( Vi )
        
        #- compute bhat:
        bhat[ii, ] <- Dhat%*%t(Zi)%*%InvVi %*% (ei - Xi %*% betahat)
        
        #- compute new epsilon:
        ehat[idx] <- ei - Zi%*%bhat[ii,]
        
        #- compute new variance components:
        DhatNew <- DhatNew + ( bhat[ii,]%*%t(bhat[ii,]) + ( Dhat - Dhat%*%t(Zi)%*%InvVi%*%Zi%*%Dhat ) )
        tmpSigma <- as.numeric( Sigma2hat )*( ni - as.numeric( Sigma2hat )*sum( diag( InvVi ) ) ) 
        Sigma2hatNew <- Sigma2hatNew + ( t(ehat[idx])%*%ehat[idx] + tmpSigma )  
      }
      
      #- update matrices:
      Dhat <- DhatNew/NID
      Sigma2hat <- Sigma2hatNew/TotalObs  
      
    } else {
      
      #----------------------------------------------------
      #- (iii): compute new bs and new epsilons
      #----------------------------------------------------
      for ( ii in 1:NID ) {
        #- get index variable:
        idx <- which( ID == UniqueID[ii] )
        #- get relevant matrices and vectors:
        Yi <- Y[idx]
        fhati <- fhat[idx]
        Zi <- Z[idx,,drop = FALSE]
        ni <- dim( Zi )[1]
        Ri <- diag( as.numeric( Sigma2hat ), ni )
        Vi <- Zi%*%Dhat%*%t(Zi) + Ri
        InvVi <- solve( Vi )
        #- compute new bhati and new epsilons:
        bhat[ii,] <- Dhat%*%t(Zi)%*%(InvVi%*%( Yi - fhati ))  
        ehat[idx] <- Yi - fhati - Zi%*%bhat[ii,]
      }
      
      #----------------------------------------------------
      #- (iv): update Dhat and Sigma2hat
      #----------------------------------------------------
      DhatNew <- diag( 0, p ) 
      Sigma2hatNew <- 0
      for ( ii in 1:NID ) {
        #- get index variable:
        idx <- which( ID == UniqueID[ii] )
        #- get relevant matrices and vectors:
        Yi <- Y[idx]
        Zi <- Z[idx,,drop = FALSE]
        ni <- dim( Zi )[1]
        Ri <- diag( as.numeric( Sigma2hat ), ni )
        Vi <- Zi%*%Dhat%*%t(Zi) + Ri
        InvVi <- solve( Vi )
        #- compute new variance components:
        DhatNew <- DhatNew + ( bhat[ii,]%*%t(bhat[ii,]) + ( Dhat - Dhat%*%t(Zi)%*%InvVi%*%Zi%*%Dhat ) )
        tmpSigma <- as.numeric( Sigma2hat )*( ni - as.numeric( Sigma2hat )*sum( diag( InvVi ) ) ) 
        Sigma2hatNew <- Sigma2hatNew + ( t(ehat[idx])%*%ehat[idx] + tmpSigma )     
      }
      #- update matrices:
      Dhat <- DhatNew/NID
      Sigma2hat <- Sigma2hatNew/TotalObs  
      
    }
    
    means.ranint <- rbind( means.ranint, mean(bhat[, 1]) )
    errorVarList[[noIterations]] <- Sigma2hat
    DhatList[[noIterations]] <- Dhat
    
    #- Compute GLLnew
    llnew <- mem_boost_gll( Z = Z, ID = ID, bhat = bhat, ehat = ehat, UniqueID = UniqueID, 
                            NID = NID, D = Dhat, Sigma2 = Sigma2hat )
    
    #- Verbose output:
    if( verbose_memboost ) {
      h1 <- paste0("Loglikelihood: ", round( llnew, 2),
                   " | No. iteration: ", noIterations )
      cat(h1, "\n")
      utils::flush.console()    
    }
    #- Leaving the while loop? 
    absDiffLogLik <- abs( (llold - llnew)/llold )
    
    if (  noIterations > minIter_memboost &
          ( absDiffLogLik < conv_memboost | noIterations >= maxIter_memboost )  ) {   
      toIterate <- FALSE
    }      
  } # while
  
  if(absDiffLogLik >= conv_memboost) {
    warning("EM algorithm did not converge")
    convWarning <- TRUE
  }
  
  if( modification != "beta" ){
    betahat <- NULL
  } else {
    betahat <- as.data.frame(betahat)
    colnames(betahat) <- "betahat"
    rownames(betahat)[1] <- "(Intercept)"
  }
  
  
  #- output:
  out <- list( boosting_ensemble = tmpGTB, 
               var_random_effects = Dhat,
               errorVar = Sigma2hat,
               logLik = llnew,
               raneffs = bhat,
               fhat = fhat,
               noIterations = noIterations,
               convWarning = convWarning,
               means.Ystar = means.Ystar, means.fhat = means.fhat,
               means.ranint = means.ranint, DhatList = DhatList,
               errorVarList = errorVarList,
               modification = modification, 
               fixeffs = betahat )
  class(out) <- "MEMBoost"
  return( out )
}
