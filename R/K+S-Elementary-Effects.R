#*******************************************************************************
#
# --------------- Elementary Effects DoE analysis (Morris 1991) ---------------
#
#	Several files are required to run:
#		folder/basename_XX_YY.csv		  : DoE specification from LSD
#		folder/basename_XX_YY_WWW.csv	  : DoE response from from R
#		folder/basename.lsd				    : LSD configuration with default values
#		folder/basename_sens.txt		  : factor sensitivity test ranges from LSD
#
#*******************************************************************************

if( exists( "folder" ) )				        # check for previous run (interactive mode)
  rm( list = ls( all.names = TRUE ) )   # clear the R environment


# ====== User parameters ======

# Database files / time steps to use
folder   <- "data/EE/Competitive-test" #"data"                    # data files folder
baseName <- "Competitive" #"Sim1"                   # data files base name (same as .lsd file)
varName <- "vu" #""						              # analysis variable name
iniDrop <- 100 #0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)

# Flags for removing outliers from DoE & validation samples (use with care!)
remOutl <- FALSE                      # remove outliers from DoE & validation samples?
limOutl <- 10                         # limit deviation (number of standard deviations)
p <- 4                                # number of levels of the design
jump <- 2                             # number of levels jumps when calculating EE
conf <- 0.95                          # confidence level to use
smoothing <- 1e5                      # HP filter smoothing factor (lambda)

# Report output configuration
raster <- FALSE  					            # raster or vector plots
res <- 600       					            # resolution of raster mode (in dpi)
plotRows <- 1   					            # number of plots per row in a page
plotCols <- 2  	 					            # number of plots per column in a page
plotW <- 12      					            # plot window width
plotH <- 8       					            # plot window height

# 3D surfaces visualization control
surf3d <- FALSE                       # ask the user to adjust a 3D perspective of response surface
theta3d <- 130                        # horizontal view angle
phi3d <- 30                           # vertical view angle


# ==== Random number generator

set.seed( 1, kind = "default" )       # set the random number generator


# ==== Log start mark ====

cat( "\nEE DoE analysis\n===============\n" )
cat( "\n", as.character( Sys.time( ) ), "-> Start processing...\n\n" )
startTime <- proc.time( )       # register current time


# ==== Read command line parameters (if any) ====

args <- commandArgs( trailingOnly = TRUE )
cat( "Command line arguments: ", args, "\n" )

if( length ( args ) > 0 ){  # first parameter has to be the folder
  folder <- args [1]
}
if( length ( args ) > 1 ){  # second parameter has to be the base name
  baseName <- args [2]
}
if( length ( args ) > 2 ){  # third parameter has to be the variable to analyze name
  varName <- args [3]
}
if( length ( args ) > 3 ){  # fourth parameter has to be outlier removal flag
  remOutl <- as.logical( args [4] )
}
if( length ( args ) > 4 ){  # fifth parameter has to be the number of levels of DoE
  p <- as.numeric( args [5] )
}
if( length ( args ) > 5 ){  # sixth parameter has to be the jump size in # of levels
  jump <- as.numeric( args [6] )
}
if( length ( args ) > 6 ){  # seventh parameter has to be the raster output flag (TRUE)
  raster <- as.logical( args [7] )
}
if( length ( args ) > 7 ){  # eigth parameter has to be the initial time period ( 0 is all )
  iniDrop <- as.integer( args [8] )
}
if( length ( args ) > 8 ){  # ninth parameter has to be the end periods to remove ( -1 is all )
  nKeep <- as.integer( args [9] )
}

cat( " Folder =", folder, "\n" )
cat( " Base name =", baseName, "\n" )
cat( " Variable name =", varName, "\n" )
cat( " Remove outliers =", remOutl, "\n" )
cat( " Number of levels in DoE =", p, "\n" )
cat( " Jump size in DoE =", jump, "\n" )
cat( " Raster =", raster, "\n" )
cat( " Initial time steps to drop =", iniDrop, "\n" )
cat( " Time steps to keep =", nKeep, "\n\n" )


# ====== External support functions & definitions ======

library( gplots, verbose = FALSE, quietly = TRUE )
library( sensitivity, verbose = FALSE, quietly = TRUE )

if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-LSD-Support-functions.R" )
if( ! exists( "save.response.lsd", mode = "function" ) )     # already loaded?
  source( "LSDsensitivity.R" )

# remove warnings for support functions
# !diagnostics suppress = fit_subbotin, textplot, remove_outliers, log0, fmt
# !diagnostics suppress = size.doe.lsd, write.response.lsd, read.sens.lsd
# !diagnostics suppress = read.config.lsd, files.doe.lsd
# !diagnostics suppress = fit.poly, rmse.poly, mae.poly, rma.poly


# ==== Aggregated variables to use ====

logVars <- c( "GDP", "EItot", "SItot", "Ntot", "dNtot", "Qtot1", "Qtot2",
              "Creal", "Ir", "Debtot1", "Debtot2", "Pitot1", "Pitot2",
              "Wtot1", "Wtot2","w", "rw", "wMaxEmp", "wMinEmp", "wMinPolicy",
              "woAvg2", "wrAvg", "wsAvg", "wSD", "diff_w", "Am", "Am1",
              "Am2", "G", "Tax", "Def", "Deb", "Stot1", "Stot2" )
aggrVars <- append( logVars, c( "diff_GDP", "LD", "LS", "LD1tot", "LD2tot", "LD1dtot",
                                "LD2dtot", "V", "Lentry", "Lexit", "tenure",
                                "U", "Ushort", "wGini", "wSD", "diff_w", "ppi",
                                "cpi", "diff_cpi", "d_Am", "A_sd", "next1",
                                "next2", "Mutot", "DefonGDP", "DebonGDP", "H1",
                                "H2", "N2lI", "N2hI", "N2lEI", "N2hEI", "DF1",
                                "DF2" ) )
newVars <- c( "vu", "freq_FE", "GDP_sd", "cris_llh" )

# ---- Make sure selected variable is available ----

if( ! ( varName %in% aggrVars ) && ! ( varName %in% newVars ) )
  stop( "Invalid variable selected" )


# ====== Function to evaluate the selected variables to 2D dataset (merge = TRUE) ======

eval.vars <- function( data, vars ) {
  tsteps <- nrow( data )
  nvars <- ncol( data )
  temp <- vector( "numeric" )

  # ---- Compute values for new/existing variables ----

  for( var in vars ) {

    if( var %in% logVars ) {   # Consider the log values of fast growing variables

      data[ , var ] <- log0( data[ , var ] )

    } else if( var == "vu" ) {   # add the v/u (log detrended) variable to data set

      # require( mFilter, warn.conflicts = FALSE, quietly = TRUE )
      # if( ! exists( "smoothing" ) )
      #   smoothing <- 1e5    # HP filter smoothing factor (lambda)

      laborForce <- data[ , "LS" ]
      uvGap <- 0

      # Find the gaps (in level) between unemployment and vacancy
      # This is used to force the average unemployment to be the same as
      # the average vacancy and so on, so the standard deviations of logs can be
      # compared (I guess this was the same trick Shimer used to have SDs compared)
      # For the analysis, this have a scale effect only
      # uvGap <- data[ , "V" ] - data[ , "U" ]

      # Calculates (detrended?) log unemployment and vacancies
      u <- log( ( data[ , "U" ] + uvGap ) * laborForce + 1 )
      # u <- u - hpfilter( u, smoothing ) $ trend
      v <- log( data[ , "V" ] * laborForce + 1 )
      # v <- v - hpfilter( v, smoothing ) $ trend

      # Save the log ratio
      data[ , var ] <- v - u

    } else if( var == "freq_FE" ) {   # add the frequency of crises variable to data set

      # Format full employment series (1 = full employment, 0 = otherwise)
      for( i in 1 : tsteps ) {
        if( data[ i, "U" ] == 0 ) temp[ i ] <- 1 else temp[ i ] <- 0
      }
      data[ , var ] <- mean( temp )

    } else if( var == "cris_llh" ) {   # add the crises likelihood variable to data set

      # Mark crises periods (= 1) when GDP growth is less than -3%
      temp[ 1 ] <- 0;
      for( i in 2 : tsteps ) {
        if( data[ i, "diff_GDP" ] < -0.03 ) temp[ i ] <- 1 else temp[ i ] <- 0
      }
      data[ , var ] <- mean( temp )

    } else if( var == "GDP_sd" ) {   # add the GDP std. dev. variable to data set

      data[ , var ] <- sd( data[ , "diff_GDP" ], na.rm = TRUE )

    }
  }
  return( data )
}


# ==== Process LSD result files ====

# Get available DoE and response file names
doeFiles <- files.doe.lsd( folder, baseName )
if( length( doeFiles ) > 2 )
  warning( "More than 2 experiments (.csv) files, using first only" )

doeFile <- paste0( folder, "/", doeFiles[ 1 ], ".csv" )
respFile <- paste0( folder, "/", doeFiles[ 1 ], "_", varName, ".csv" )

# If response files don't exist, try to create them
if( ! file.exists( respFile ) ) {
  write.response.lsd( folder, baseName, outVar = varName,
                      iniDrop = iniDrop, nKeep = nKeep, rm.temp = FALSE,
                      iniExp = size.doe.lsd( doeFiles[ 1 ] )[ 1 ],
                      nExp = size.doe.lsd( doeFiles[ 1 ] )[ 2 ],
                      addVars = newVars, eval.vars = eval.vars,
                      saveVars = aggrVars )
} else
  cat( "Using existing response file...\n\n" )

# Read design of experiments definition & response
doe <- read.csv( doeFile )
resp <- read.csv( respFile )

# Read LSD default parameter configuration from base .lsd file
config <- read.config.lsd( folder, baseName )

# Read LSD parameter limits file and join with default configuration
limits <- read.sens.lsd( folder, baseName )
limits$Def <- NA                          # add new column to param table
for( i in 1 : nrow( limits ) ) {
  j <- which( config$Par == limits$Par[ i ], arr.ind = TRUE )
  if( length( j ) == 1 )                  # param/var is in limits df?
    limits$Def[ i ] <- config$Val[ j ]
}


# ==== Preprocess data ====

# Create min/max/def lists for parameters in the same order as the DoE
facLim <- list( )
facLimLo <- facLimUp <- facDef <- vector( "numeric" )
for( i in 1 : length( colnames( doe ) ) ) {
  j <- which( limits$Par == colnames( doe )[ i ], arr.ind = TRUE )
  if( j == 0 )
    stop( "Parameter not found in LSD sensitivity file!" )
  facLim[[ i ]] <- list( min = limits$Min[ j ], max = limits$Max[ j ] )
  facLimLo[ i ] <- limits$Min[ j ]
  facLimUp[ i ] <- limits$Max[ j ]
  facDef[ i ] <- limits$Def[ j ]
}
names( facLim ) <- names( facLimLo ) <- names( facLimUp ) <- names( facDef ) <-
  colnames( doe )

# Remove outliers, if appropriate
if( remOutl ) {
  clean <- remove_outliers( doe, resp, limit = limOutl )
  doe <- clean[[ 1 ]]
  resp <- clean[[ 2 ]]
}


# ====== Analysis & report generation start ======

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # Select type of output
  if( raster ) {
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", baseName, "_EE_", varName, "_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", baseName, "_EE_", varName, ".pdf" ),
         width = plotW, height = plotH )
    par( mfrow = c( plotRows, plotCols ) )             # define plots per page
  }
  options( scipen = 5 )                               # max 5 digits


  #
  # ====== Do Elementary Effects analysis ======
  #

  cat( "\nEstimating Elementary Effects and generating reports...\n\n")

  #
  # X = doe is in data.frame format, and contains the DoE (n rows, k columns)
  # y = resp$Mean is in data.frame format, and contains the values of the response
  # y at the n points of the DoE, averaged over the nSize replications (column is
  # named totDist, n rows)
  # sigma = resp$Variance is a column of n rows, with contains the variance of the
  # response y over the nSize replications of each n experiments.
  #

  # ------ Sensitivity analysis for the EE model ------

  if( nrow( doe ) < ( ncol( doe ) + 1 ) || nrow( doe ) %% ( ncol( doe ) + 1 ) != 0 )
    stop( "Invalid DoE size for Elementary Effects analysis" )

  # Create object of class "morris" to use standard sensitivity package
  SA <- list( model = NULL, factors = colnames( doe ),
              r = nrow( doe ) / ( ncol( doe ) + 1 ),
              design = list( type = "oat", levels = p, grid.jump = jump ),
              binf = facLimLo, bsup = facLimUp, scale = TRUE,
              call = match.call( ) )
  class( SA ) <- "morris"

  # Scale all factors to the range [0,1]
  Binf <- matrix( SA$binf, nrow = nrow( doe ), ncol = length( SA$binf ), byrow = TRUE )
  Bsup <- matrix( SA$bsup, nrow = nrow( doe ), ncol = length( SA$bsup ), byrow = TRUE )
  SA$X <- ( doe - Binf ) / ( Bsup - Binf )
  SA$y <- resp$Mean
  rm( Binf, Bsup )

  # Call elementary effects analysis from sensitivity package
  SA$ee <- sensitivity:::ee.oat( SA$X, SA$y )

  # add the standard error to the statistics
  ee <- as.data.frame( print( SA ) )
  ee$se <- ee$sigma / sqrt( SA$r )
  ee$p.value <- pt( ee$mu.star / ee$se, df = SA$r - 1, lower.tail = FALSE )

  textplot( fmt( ee, 3 ), cex = 1.0 )
  title( main = paste0( "Elementary effects distributions statistics ( ", varName, " )" ),
         sub = paste0( "All variables rescaled to [ 0, 1 ] / H0: mu.star = 0\nLevels (p) = ", p,
                       ", delta = ", fmt( jump / ( p - 1 ) , 3 ),
                       ", trajectories (r) = ", SA$r,
                       ", samples = ", nrow( doe ) ) )

  plot( SA )
  title( main = paste0( "Elementary effects composition ( ", varName, " )" ),
         sub = "mu.star: overall effects / sigma: non-linear/non-additive effects" )

  if( surf3d ) {                                    # 3D GL model
    library( rgl, verbose = FALSE, quietly = TRUE )
    plot3d.morris( SA )
    readline( "Go to RGL window, resize it, adjust plot perspective and press enter when done" )
    if( raster ) {
      rgl.snapshot( paste0( folder, "/", baseName, "_kriging_%d.png" ) )
    } else {
      rgl.snapshot( paste0( folder, "/", baseName, "_kriging_3d.png" ) )
    }
    rgl.close( )
  }

  # Save results to file
  write.csv( ee, paste0( folder, "/", baseName, "_EE_", varName, ".csv" ) )


  cat( "\nDone...\n" )

  #******************************************************************
  #
  # ------------- Exception handling code (tryCatch) -------------
  #
  #******************************************************************

}, interrupt = function(ex) {
  cat("An interrupt was detected.\n")
  print(ex)
  textplot("Report incomplete due to interrupt.")
}, error = function(ex) {
  cat("An error was detected.\n")
  print(ex)
  textplot("Report incomplete due to processing error.")
}, finally = {
  cat( "\n", as.character( Sys.time( ) ), "-> Releasing resources...\n\n" )
  totalTime <- proc.time( ) - startTime
  print( totalTime )
  # Close PDF plot file
  dev.off()
})
