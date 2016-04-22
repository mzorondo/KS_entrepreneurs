#*******************************************************************************
#
# --------------------- LSD interface functions for DoE -----------------------
#
#	Required files:
#		folder/basename_XX_YY.csv   		: DoE specification from LSD (1 file)
#		folder/basename_ZZ.res[.gz]]	  : Results files from LSD (YY-XX+1 files)
#		folder/basename.lsd				      : LSD configuration with default values
#		folder/basename_sens.txt		    : factor sensitivity test ranges from LSD
#
# Output files:
#   folder/basename_xx_YY_WWW.csv   : DoE response data file for chosen variable
#
#*******************************************************************************

require( LSDinterface, warn.conflicts = FALSE, quietly = TRUE )
require( abind, warn.conflicts = FALSE, quietly = TRUE )
require( sensitivity, warn.conflicts = FALSE, quietly = TRUE )
require( randtoolbox, warn.conflicts = FALSE, quietly = TRUE )
require( rgenoud, warn.conflicts = FALSE, quietly = TRUE )
require( DiceKriging, warn.conflicts = FALSE, quietly = TRUE )
require( DiceOptim, warn.conflicts = FALSE, quietly = TRUE )
require( DiceEval, warn.conflicts = FALSE, quietly = TRUE )


# ==== Create random experiments ====

# Create random experiment using Sobol low-discrepancy quasi-random sequences
sobolInit <- TRUE
sobol.rnd.exp <- function( n, factors, lwr.bound = 0, upr.bound = 1 ) {

  x <- randtoolbox::sobol( n, length( factors ), scrambling = 1, init = sobolInit )
  x <- as.data.frame( t( t( x ) * ( upr.bound - lwr.bound ) + lwr.bound ) )
  colnames( x ) <- factors
  sobolInit <<- FALSE

  return( x )
}


# ==== Calculate polynomial regression goodness-of-fit ====

# Compute the root mean square error for a polynomial model m
rmse.poly <- function( m, y, x ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = "response", se.fit = FALSE )
  return( sqrt( mean( ( y - pred ) ^ 2, na.rm = TRUE ) ) )
}

# Compute the mean absolute error for a polynomial model m
mae.poly <- function( m, y, x ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = "response", se.fit = FALSE )
  return( mean( abs( y - pred ), na.rm = TRUE ) )
}

# Compute the relative maximal absolute criterion for a polynomial model m
rma.poly <- function( m, y, x ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = "response", se.fit = FALSE )
  return( max( abs( y - pred ) / sd( y, na.rm = TRUE ),
               na.rm = TRUE ) )
}


# ==== Calculate Kriging goodness-of-fit ====

# Compute the Q2 coefficient for a kriging model m without noise
Q2.kriging <- function ( m, type = "UK", trend.reestim = TRUE ) {
  error <- ( m@y - leaveOneOut.km( m, type = type, trend.reestim = trend.reestim )$mean ) ^ 2
  deviation <- ( m@y - mean( m@y ) ) ^ 2
  return( min( max( 1 - sum( error ) / sum( deviation ), 0 ), 1 ) )
}

# Compute the root mean square error for a kriging model m
rmse.kriging <- function( m, y, x, type = "UK" ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = type )$mean
  return( sqrt( mean( ( y - pred ) ^ 2, na.rm = TRUE ) ) )
}

# Compute the mean absolute error for a kriging model m
mae.kriging <- function( m, y, x, type = "UK" ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = type )$mean
  return( mean( abs( y - pred ), na.rm = TRUE ) )
}

# Compute the relative maximal absolute criterion for a kriging model m
rma.kriging <- function( m, y, x, type = "UK" ) {
  if( length( y ) != nrow( x ) )
    stop( "Vectors must have the same size" )
  pred <- predict( m, newdata = x, type = type )$mean
  return( max( abs( y - pred ) / sd( y, na.rm = TRUE ), na.rm = TRUE ) )
}


# ==== Fit Polynomial meta-model to response surface ====

fit.poly <- function( response, doe, resp.noise = NULL,
                      order = 1, interaction = 0 ) {
  maxOrder <- 2
  if( order > maxOrder || interaction > 2 )
    stop( "Invalid polynomial specification" )

  y <- response
  formulas <- matrix( list( y ~ ., y ~ . * ., NA, NA ), ncol = 2, byrow = TRUE,
                      dimnames = list( c( "Order 1", "Order 2" ),
                                       c( "No interact.", "Interacts." ) ) )

  regr <- colnames( doe )                     # regressor list
  inter <- ""
  for( j in 1 : ( ncol( doe ) - 1 ) )                 # create interaction terms
    for( k in ( j + 1 ) : ncol( doe ) ) {
      inter <- paste( inter, paste0( "I(", regr[ j ], "*", regr[ k ] , ")" ) )
      if( j < ( ncol( doe ) - 1 ) )
        inter <- paste( inter, "+" )
    }

  form <- "y ~"
  for( i in 1 : maxOrder ) {                  # create higher order terms
    for( j in 1 : ncol( doe ) ) {
      if( i == 1 ) {
        form <- paste( form, regr[ j ] )
      } else
        form <- paste( form, paste0( "I(", regr[ j ], "^", i , ")" ) )
      if( j < ncol( doe ) )
        form <- paste( form, "+" )
    }
    formulas[[ i, 1 ]] <- as.formula( form )
    formulas[[ i, 2 ]] <- as.formula( paste( form, "+", inter ) )
    form <- paste( form, "+" )
  }

  if( is.null( resp.noise ) ) {               # less noisy points have higher weight
    weigths <- rep( 1, nrow( doe ) )
  } else {
    weigths <- 1 / resp.noise
  }
  # fit bot using the normal and standardized vars
  fit <- lm( formula = formulas[[ order, interaction + 1 ]],
             data = doe, weights = 1 / resp.noise )
  y <- scale( response )
  fit.std <- lm( formula = formulas[[ order, interaction + 1 ]],
                 data = as.data.frame( scale( doe ) ), weights = 1 / resp.noise )

  return( list( model = fit, R2 = summary( fit )$adj.r.squared,
                f = summary( fit )$fstatistic,
                std.coeff = data.frame( summary( fit.std )$coefficients ) ) )
}


# ==== Fit Kriging meta-model to response surface ====

fit.kriging <- function( response, doe, resp.noise = NULL, trend.func = ~1,
                         cov.func = "matern5_2", trials = 1 ) {

  # Multiplicative noise scaling factor for variance/noise
  scaleFactor <- 0.5

  # Cross validation - don't use noise info because of Q2 doesn't support it
  fit <- km( design = doe, response = response, formula = trend.func, covtype = cov.func )
  Q2 <- Q2.kriging( fit )

  # External validation - reestimate the model using noise information
  # Because of a bug in km under certain noise configurations, the code
  # below downscale the variance vector up to 5 times to try to fix the problem
  trial <- 0                  # max trial control (when optimizer crashes)
  ok <- FALSE
  while( ! is.null( resp.noise ) && ! ok && trial < trials ) {
    ok <- TRUE
    tryCatch( fit <- km( design = doe, response = response, formula = trend.func,
                         covtype = cov.func, noise.var = resp.noise * ( scaleFactor ^ trial ) ),
              error = function( ex ) {
                warning( "Model search: Problem in function 'km', trying to scale down noise..." )
                trial <<- trial + 1
                ok <<- FALSE
              } )
  }
  if( trial == trials )
    stop( "Selected model: Can't fit a model using function 'km', try removing outliers" )

  return( list( model = fit, Q2 = Q2 ) )
}


# ==== Read LSD parameter limits file and check consistency and number order ====

read.sens.lsd <- function( folder, baseName ) {

  if( ! file.exists( paste0( folder, "/", baseName, "_sens.txt" ) ) )
    stop( "Sensitivity file does not exist!" )
  limits <- read.table( paste0( folder, "/", baseName, "_sens.txt" ),
                        stringsAsFactors = FALSE )
  limits <- limits[ -2 : -3 ]
  if( length( limits[ 1, ] ) > 3 ) {
    warning( "Too many (>2) sensitivity values for a single parameter, using the first two only!" )
    limits <- limits[ -4 : - length( limits[ 1, ] ) ]
  }

  dimnames( limits )[[ 2 ]] <- c( "Par", "Min", "Max" )
  for( i in 1 : length( limits[ , 1 ] ) )
    if( limits[ i, "Min" ] > limits[ i, "Max" ] ) {
      temp <- limits[ "Min", i ]
      limits[ "Min", i ] <- limits[ "Max", i ]
      limits[ "Max", i ] <- temp
    }

  return( limits )
}


# ==== Read LSD default parameter configuration from base .lsd file ====

read.config.lsd <- function( folder, baseName ) {

  if( ! file.exists( paste0( folder, "/", baseName, ".lsd" ) ) )
    stop( "Sensitivity file does not exist!" )

  lsd <- readLines( paste0( folder, "/", baseName, ".lsd" ) )
  config <- data.frame( stringsAsFactors = FALSE )
  i <- 1
  while( lsd[ i ] != "DATA" )
    i <- i + 1                # jump lines until DATA section

  while( lsd[ i ] != "DESCRIPTION" ) {
    tok <- unlist( strsplit( lsd[ i ], split = " " ) )
    if( length( tok ) > 0 && ( tok[ 1 ] == "Param:" || tok[ 1 ] == "Var:" ) ) {
      endtok <- unlist( strsplit( tok[ length( tok ) ], split = "\t" ) )
      if( length( endtok ) > 1 ) {    # there is a value
        param <- as.data.frame( list( tok[2], as.numeric( endtok[ 2 ] ) ),
                                stringsAsFactors = FALSE )
        colnames( param ) <- c( "Par", "Val" )
        config <- rbind( config, param )
      }
    }
    i <- i + 1                # jump lines until DESCRIPTION section
  }

  return( config )
}


# ==== Get LSD Design of Experiments (DoE) files names without the .csv extension ====

files.doe.lsd <- function( folder, baseName ) {

  doeFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+_[0-9]+.csv" ) )

  if( length( doeFiles ) < 1 )
    stop( "Valid DoE .csv file(s) required! ")

  for( i in 1 : length( doeFiles ) )
    doeFiles[ i ] <- unlist( strsplit( doeFiles[ i ], split = ".", fixed = TRUE ) )[ 1 ]

  return( doeFiles )
}


# ==== Read LSD Design of Experiments (DoE) size ====

size.doe.lsd <- function( doeFile ) {

  # Remove extension if present
  doeFile <- unlist( strsplit( doeFile, ".", fixed = TRUE ) )[ 1 ]

  # First file must be the a DoE (baseName_xx_yy)
  split <- strsplit( doeFile, "_" )[[ 1 ]]
  if( is.na( as.integer( split[ length( split ) ] ) ) ||
      is.na( as.integer( split[ length( split ) - 1 ] ) ) )
    stop( "Invalid DoE .csv file naming/numbering (must be baseName_XX_YY)")

  doe <- c( as.integer( split[ length( split ) - 1 ] ),
            as.integer( split[ length( split ) ] ) -
              as.integer( split[ length( split ) - 1 ] ) + 1 )
  names( doe ) <- c( "ini", "n" )
  if( doe[ "n" ] < 1 )
    stop( "Invalid DoE .csv file numbering (must have at least 1 experiment)")

  return( doe )
}

# ==== Create DoE response file ====

write.response.lsd <- function( folder, baseName, iniExp = 1, nExp = 1, outVar = "",
                                merge = TRUE, iniDrop = 0, nKeep = -1, na.rm = FALSE,
                                conf = 0.95, saveVars = c(  ), addVars = c(  ),
                                varIdx = 1, eval.vars = NULL, eval.run = NULL,
                                rm.temp = TRUE ) {

  # test if data files exit
  for( k in 1 : nExp ) {
    myFiles <- list.files( path = folder, full.names = TRUE,
                           pattern = paste0( baseName, "_", iniExp + k - 1, "_[0-9]+.res") )
    if( length( myFiles ) < 2 )
    stop( "Not enough data files (baseName_XX_YY.res[.gz]) found" )
  }

  # evaluate new variables (not in LSD files) names
  nVarNew <- length( addVars )           # number of new variables to add
  newNameVar <- append( name.nice.lsd( saveVars ), addVars ) # new label set
  nVar <- length( newNameVar )          # total number of variables

  # first check if extraction was interrupted and continue with partial files if appropriate
  noTemp <- TRUE
  tempFile <- paste0( folder, "/", baseName, "_", iniExp,
                      "_", iniExp + nExp - 1, ".RData" )
  if( file.exists( tempFile ) && ( ! file.exists( myFiles[ 1 ] ) ||
                                   file.info( tempFile )$mtime >
                                   file.info( myFiles[ 1 ] )$mtime ) ) {
    temp <- new.env( )
    load( tempFile, envir = temp )

    if( all( temp$newNameVar == newNameVar ) ) {
      cat( "Previously processed data found, not reading data files...\n\n" )
      noTemp <- FALSE
      load( tempFile )
    }

    rm( temp )
  }

  # if no temporary data, start from zero
  if( noTemp ) {

    for( k in 1 : nExp ) {
      # Experiment k
      cat( "\nExperiment #", iniExp + k - 1, "\n---------------\n" )

      # ---- Read data files ----

      # Get file names
      myFiles <- list.files( path = folder, full.names = TRUE,
                             pattern = paste0( baseName, "_", iniExp + k - 1, "_[0-9]+.res") )

      cat( "\n Data files: ", myFiles, "\n\n" )

      # Determine the DoE sample size (repetitions on the same DoE point)
      nSize  <- length( myFiles )
      # Get data set details from first file
      dimData <- info.dimensions.lsd( myFiles[ 1 ] )
      nTsteps <- dimData$tSteps
      origNvar <- dimData$nVars

      cat( " Number of MC cases: ", nSize, "\n" )
      cat( " Number of periods: ", nTsteps, "\n" )
      nTsteps <- nTsteps - iniDrop
      if( nKeep != -1 )
        nTsteps <- min( nKeep, nTsteps )
      cat( " Number of used periods: ", nTsteps, "\n" )
      cat( " Number of variable instances: ", origNvar, "\n\n" )

      cat( "Reading data from files...\n\n" )

      if( merge ) {

        # Create simpler array, pooling all non-NA values from a single run
        if( k == 1 )                  # do just once
          poolData <- array( list( ), dim= c( nExp, nVar, nSize ),
                             dimnames = list( NULL, newNameVar, NULL ) )
        nSampl <- 0

        # Read data one file at a time to restrict memory usage
        for( j in 1 : nSize ) {

          dataSet <- read.raw.lsd( myFiles[ j ], nrows = nKeep, skip = iniDrop )

          # Increase array size to allow for new variables
          oldNameVar <- colnames( dataSet )
          dataSet <- abind( dataSet, array( as.numeric(NA),
                                            dim = c( nTsteps, nVarNew ) ),
                            along = 2, use.first.dimnames = TRUE )
          colnames( dataSet ) <- append( name.var.lsd( oldNameVar ), addVars )

          # Call function to fill new variables with data or reevaluate old ones
          if( ! is.null( eval.vars ) )
            dataSet <- eval.vars( dataSet, newNameVar )

          # Extract the requested variables (columns)
          for( i in 1 : nVar ) {
            x <- dataSet[ , make.names( newNameVar[ i ] ) ]
            if( na.rm ) {
              poolData[[ k, i, j ]] <- x[ !is.na( x ) ]  # remove NAs
            } else
              poolData[[ k, i, j ]] <- x

            nSampl <- nSampl + length( poolData[[ k, i, j ]] )
          }
        }

        nInsts <- 1                     # single instanced after merge

      } else {

        if( length( saveVars ) == 0 )
          saveVars <- NULL

        # Read data from text files and format it as 4D array with labels
        dataSet <- read.4d.lsd( myFiles, col.names = saveVars, nrows = nKeep, skip = iniDrop )
        nInsts <- dim( dataSet )[ 3 ]         # total number of instances

        # ------ Add new variables to data set ------

        # Increase array size to allow for new variables
        dataSet <- abind( dataSet, array( as.numeric(NA),
                                          dim = c( nTsteps, nVarNew,
                                                   nInsts, nSize ) ),
                          along = 2, use.first.dimnames = TRUE )
        dimnames( dataSet )[[ 2 ]] <- newNameVar

        # Call function to fill new variables with data or reevaluate old ones
        if( ! is.null( eval.vars ) )
          dataSet <- eval.vars( dataSet, newNameVar )

        # ---- Reorganize and save data ----

        # Create simpler array, pooling all non-NA values from a single run
        if( k == 1 )                    # do just once
          poolData <- array( list( ), dim= c( nExp, nVar, nSize ),
                             dimnames = list( NULL, newNameVar, NULL ) )
        nSampl<- 0

        for( j in 1 : nSize )
          for( i in 1 : nVar ){
            x <- as.vector( dataSet[ , newNameVar[ i ], , j ] )
            if( na.rm ) {
              poolData[[ k, i, j ]] <- x[ !is.na( x ) ]  # remove NAs
            } else
              poolData[[ k, i, j ]] <- x

            nSampl <- nSampl + length( poolData[[ k, i, j ]] )
          }
      }

      cat( " Number of variables selected: ", nVar, "\n" )
      cat( " Number of merged samples: ", nSampl, "\n\n" )

      # Clean temp variables
      rm( dataSet, x )
    }

    # Save data list to disk
    save( nExp, nVar, nSize, nInsts, newNameVar, poolData,
          compress = TRUE, file = tempFile )
  }


  # ====== Process data in each experiment (nSize points) ======

  cat( "Processing cases and saving data...\n\n")

  if( length( outVar ) == 0 ) {         # no output var?
    outVar <- newNameVar[ 1 ]           # use first var
    varIdx <- 1
  } else
    if( outVar %in% newNameVar ) {
      varIdx <- match( outVar, newNameVar )
    } else
      stop( "Invalid output variable selected" )

  cat( "Design of Experiments response processing...\n\n" )

  # Process the DoE experiments
  respAvg <- respVar <- vector( "numeric" )
  tobs <- tdiscards <- 0

  for( k in 1 : nExp ) {

    # Call function to evaluate each experiment
    if( ! is.null( eval.run ) ) {

      resp <- eval.run( poolData, run = k, varIdx = varIdx, conf = conf  )

    } else {                            # default processing - just calculate
      # the average of all runs
      mAc <- vAc <- obs <- 0
      for( i in 1 : nSize ) {
        data <- poolData[[ k, varIdx, i ]]
        mAc <- mAc + mean( data, na.rm = TRUE )
        vAc <- vAc + var( data, na.rm = TRUE )
        obs <- obs + length( data[ ! is.na( data ) ] )
      }

      resp <- list( mAc / nSize, vAc / nSize, obs / nSize, 0 )
      rm( data )
    }

    respAvg[ k ] <- resp[[ 1 ]]
    respVar[ k ] <- resp[[ 2 ]]
    tobs <- tobs + resp[[ 3 ]]
    tdiscards <- tdiscards + resp[[ 4 ]]
  }

  # Write table to the disk as CSV file for Excel
  tresp <- as.data.frame( cbind( respAvg, respVar ) )
  colnames( tresp ) <- c( "Mean", "Variance" )
  respFile <- paste0( folder, "/", baseName, "_", iniExp, "_",
                      iniExp + nExp - 1, "_", outVar, ".csv" )
  write.csv( tresp, respFile, row.names = FALSE )

  cat( "\nDoE response file saved:", respFile, "\n" )
  cat( " Doe points =", k, "\n" )
  cat( " Total observations =", tobs, "\n" )
  cat( " Discarded observations =", tdiscards, "\n\n" )

  rm( poolData, resp, tresp )
  if( rm.temp )
    unlink( tempFile )
}


########### SAMPLE CODE FOR ADDING A NEW VARIABLE TO LSD DATASET ###########

# ---- 2D data array version (merge = TRUE) ----

eval.vars <- function( data, vars ) {
  tsteps <- nrow( data )
  nvars <- ncol( data )

  # ---- Compute values for new/existing variables ----
  for( var in vars ) {

    if( var %in% c( "var1", "var2" ) ) {   # Consider the log values of fast growing variables

      data[ , var ] <- log( data[ , var ] )

    } else if( var == "vu" ) {   # add the v/u (log detrended) variable to data set

      require( mFilter, warn.conflicts = FALSE, quietly = TRUE )
      if( ! exists( "smoothing" ) )
        smoothing <- 1e5    # HP filter smoothing factor (lambda)

      laborForce <- data[ , "LS" ]
      uvGap <- 0

      # Calculates (detrended) log unemployment and vacancies
      u <- log( ( data[ , "U" ] + uvGap ) * laborForce + 1 )
      u <- u - hpfilter( u, smoothing ) $ trend
      v <- log( data[ , "V" ] * laborForce + 1 )
      v <- v - hpfilter( v, smoothing ) $ trend

      # Save the log ratio
      data[ , var ] <- v - u

    }
  }
  return( data )
}

# ---- 4D data frame version (when merge = FALSE) ----

eval.vars <- function( data, vars ) {
  tsteps <- length( data [ , 1, 1, 1 ] )
  nvars <- length( data [ 1, , 1, 1 ] )
  insts <- length( data [ 1, 1, , 1 ] )
  samples <- length( data [ 1, 1, 1, ] )

  # ---- Compute values for new variables, preventing infinite values ----
  for( m in 1 : samples )               # for all MC samples (files)
    for( j in 1 : insts )               # all instances
      for( i in 1 : tsteps )            # all time steps
        for( var in vars ) {            # and all variables

          if( var == "ngrowth" ) {      # Example handling a new column
            # Normalization of key variables using the period average size
            mean <- mean( data[ i, "growth", , m ], rm.na = TRUE )
            if( is.finite ( mean ) && mean != 0 )
              data[ i, var, j, m ] <- data[ i,"growth", j, m ] / mean
            else
              data[ i, var, j, m ] <- NA
          }
        }
  return( data )
}


########### SAMPLE CODE FOR LSD RUN EVALUATION ###########

eval.run <- function( data, run = 1, varIdx = 1, conf = 0.95 ) {

  if( ! exists( "fit_subbotin", mode = "function" ) )     # already loaded?
    source( "StatFuncs.R" )

  obs <- discards <- 0

  # ------ Compute Subbotin fits for each run ------

  bSubbo <- vector( "numeric" )
  for( i in 1 : dim( data )[ 3 ] ) {
    res <- fit_subbotin( data[[ run, varIdx, i ]] )
    # remove non significant results at the selected confidence%
    if( res[ 1 ] / res[ 4 ] < qt( ( 1 - conf ) / 2, length( data[[ run, varIdx, i ]] ),
                                  lower.tail = FALSE ) ) {
      discards <- discards + 1
      bSubbo[ i ] <- NA
    } else {
      obs <- obs + 1
      bSubbo[ i ] <- res[ 1 ]
    }
  }

  return( list( mean( bSubbo, na.rm = TRUE ), var( bSubbo, na.rm = TRUE ), obs, discards ) )
}
