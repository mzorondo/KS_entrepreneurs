#******************************************************************
#
# ------------ K+S Labor market analysis ------------
#
#******************************************************************

#******************************************************************
#
# ------------ Read Monte Carlo experiment files ----------------
#
#******************************************************************

folder   <- "data"                    # data files folder
baseName <- "Sim1"                    # data files base name (same as .lsd file)
nExp <- 1                             # number of experiments
iniDrop <- 0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)
cores <- 0                            # maximum number of cores to allocate (0=all)
savDat <- TRUE                        # save processed data files and re-use if available?

expVal <- c( "Fordist", "Competitive" )   # case parameter values

# Aggregated variables to use
logVars <- c( "GDP", "Am", "w", "rw" )
aggrVars <- append( logVars, c( "diff_GDP", "LS", "U", "V", "Lentry", "Lexit",
                                "TuAvg" ) )


# ==== Log start mark ====

cat( "\nK+S Labor market analysis\n=========================\n" )
cat( "\n", as.character( Sys.time( ) ), "-> Start processing...\n\n" )
startTime <- proc.time( )       # register current time
options( warn = -1 )


# ==== Read command line parameters (if any) ====

args <- commandArgs( trailingOnly = TRUE )
cat( "Command line arguments: ", args, "\n" )

if( length ( args ) > 0 ){  # first parameter has to be the folder
  folder <- args [1]
}
if( length ( args ) > 1 ){  # second parameter has to be the base name
  baseName <- args [2]
}
if( length ( args ) > 2 ){  # third parameter has to be the number of experiments
  nExp <- as.integer( args [3] )
}
if( length ( args ) > 3 ){  # fourth parameter has to be the initial time period ( 0 is all )
  iniDrop <- as.integer( args [4] )
}
if( length ( args ) > 4 ){  # fifth parameter has to be the end periods to remove ( -1 is all )
  nKeep <- as.integer( args [5] )
}
if( length ( args ) > 5 ){  # sixth parameter has to be the number of cores ( 0 is all )
  cores <- as.integer( args [6] )
}
if( length ( args ) > 6 ){  # seventh parameter has to be the intermediate data saving flag
  savDat <- as.logical( args [7] )
}

cat( " Folder =", folder, "\n" )
cat( " Base name =", baseName, "\n" )
cat( " Number of experiments =", nExp, "\n" )
cat( " Initial time steps to drop =", iniDrop, "\n" )
cat( " Time steps to keep =", nKeep, "\n" )
cat( " Maximum cores to use =", cores, "\n" )
cat( " Re-use data files =", savDat, "\n" )


# ==== Process LSD result files ====

# Package with LSD interface functions
library( LSDinterface, verbose = FALSE, quietly = TRUE )
library( parallel, verbose = FALSE, quietly = TRUE )

# ---- Read data files ----

# Get first experiment file names
if( nExp > 1 ) {
  myFiles <- list.files( path = folder, pattern = paste0( baseName, "1", "_[0-9]+.res" ),
                         full.names = TRUE )
} else {
  myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res" ),
                         full.names = TRUE )
}

# Determine the Monte Carlo sample size
nSize  <- length( myFiles )
# Get data set details from first file
dimData <- info.dimensions.lsd( myFiles[ 1 ] )
nTsteps <- dimData$tSteps
nVar <- dimData$nVars

cat( "\nData details:\n" )
cat( " Number of MC cases =", nSize, "\n" )
cat( " Number of periods =", nTsteps, "\n" )
nTsteps <- nTsteps - iniDrop
if( nKeep != -1 )
  nTsteps <- min( nKeep, nTsteps )
cat( " Number of used periods =", nTsteps, "\n" )
cat( " Number of variables =", nVar, "\n\n" )

# Function to read one experiment data (to be parallelized)
readExp <- function( exper ) {
  if( nExp > 1 ) {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "", exper, "_[0-9]+.res" ),
                           full.names = TRUE )
  } else {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res" ),
                           full.names = TRUE )
  }
  cat( "\nData files: ", myFiles, "\n\n" )

  # Read data from text files and format it as a 3D array with labels
  mc <- read.3d.lsd( myFiles, aggrVars, skip = iniDrop, nrows= nKeep, nnodes = lsdCores )

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( mc )

  # Insert a t column
  t <- as.integer( rownames( stats$avg ) )
  A <- as.data.frame( cbind( t, stats$avg ) )
  S <- as.data.frame( cbind( t, stats$sd ) )
  M <- as.data.frame( cbind( t, stats$max ) )
  m <- as.data.frame( cbind( t, stats$min ) )

  # Write to the disk as (European) CSV files for Excel
  write.csv( A, paste0( folder, "/", baseName, "", exper, "_labor_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, "", exper, "_labor_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, "", exper, "_labor_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, "", exper, "_labor_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, "", exper, "_labor.Rdata" )
  save( mc, A, S, M, m, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, "", i, "_labor.Rdata" )
    if( ! file.exists( tmpFiles[[ i ]] ) )
      noDat <- TRUE
    else {
      myFiles <- list.files( path = folder, pattern = paste0( baseName, i, "_[0-9]+.res" ),
                             full.names = TRUE )
      # if any .res file is newer, redo everything
      if( max( file.mtime( myFiles ) ) > file.mtime( tmpFiles[[ i ]] ) ) {
        if( ! noDat )
          cat( "New data files detected, removing previously saved data...\n\n" )
        unlink( tmpFiles[[ i ]] )
        noDat <- TRUE
      }
    }
  }

  if( ! noDat )
    cat( "Re-using previously saved data...\n" )
}

if( ! savDat || noDat ) {

  cat( "Reading data from files...\n" )

  # configure clusters for 2 level parallel loading
  if( cores == 0 )
    cores <- detectCores( )
  cores <- min( cores, detectCores( ) )
  lsdCores <- 1
  if( cores != 1 ) {
    # fully allocate cores (round up to ensure 100% utilization)
    if( cores > nExp )
      lsdCores <- ceiling( cores / nExp )

    # initiate cluster for parallel loading
    cl <- makeCluster( min( nExp, cores ) )

    # configure cluster: export required variables & packages
    clusterExport( cl, c( "nExp", "folder", "baseName", "aggrVars", "iniDrop",
                          "nKeep", "lsdCores" ) )
    invisible( clusterEvalQ( cl, library( LSDinterface ) ) )
    invisible( clusterEvalQ( cl, library( abind ) ) )

    # load each experiment in parallel
    tmpFiles <- parLapplyLB( cl, 1 : nExp, readExp )

    stopCluster( cl )

  } else {

    # load each experiment serially
    tmpFiles <- lapply( 1 : nExp, readExp )
  }
}

# fill the lists to hold data
mcData <- list()  # 3D Monte Carlo data
Adata <- list()  # average data
Sdata <- list()  # standard deviation data
Mdata <- list()  # maximum data
mdata <- list()  # minimum data

for( k in 1 : nExp ) {                      # realocate data in separate lists

  load( tmpFiles[[ k ]] )                   # pick data from disk
  if( ! savDat )
    file.remove( tmpFiles[[ k ]] )          # and delete temporary file, if needed

  mcData[[ k ]] <- mc
  rm( mc )
  Adata[[ k ]] <- A
  Sdata[[ k ]] <- S
  Mdata[[ k ]] <- M
  mdata[[ k ]] <- m
}

# free memory
rm( tmpFiles, A, S, M, m )
invisible( gc( verbose = FALSE ) )


#******************************************************************
#
# --------------------- Plot statistics -------------------------
#
#******************************************************************

# ===================== User parameters =========================

bCase     <- 1      # experiment to be used as base case
CI        <- 0.95   # desired confidence interval
warmUpPlot<- 100    # number of "warm-up" runs for plots
warmUpStat<- 300    # warm-up runs to evaluate all statistics
smoothing <- 1e5    # HP filter smoothing factor (lambda)
numSeries <- 10     # number of Shimer statistics to create
numParam  <- 5      # number of MC parameters to be estimated
limOutl   <- 0.05   # quantile extreme limits for graphs (0=none)
crisisTh  <- -0.03  # crisis growth threshold
crisisLen <- 3      # crisis minimum duration (periods)

repName   <- ""     # report files base name (if "" same baseName)
transMk   <- 100 #-1     # regime transition mark after warm-up (-1:none)
sDigits   <- 4      # significant digits in tables
plotRows  <- 1      # number of plots per row in a page
plotCols  <- 1  	  # number of plots per column in a page
plotW     <- 12     # plot window width
plotH     <- 8      # plot window height
raster    <- FALSE  # raster or vector plots
res       <- 600    # resolution of raster mode (in dpi)

# Colors assigned to each experiment's lines in graphics
colors <- c( "black", "blue", "green", "red", "orange", "brown" )
#colors <- c( "black", "black", "black", "black", "black", "black" )

# Line types assigned to each experiment
lTypes <- c( "solid", "solid", "solid", "solid", "solid", "solid" )
#lTypes <- c( "solid", "dashed", "dotted", "dotdash", "longdash", "twodash" )

# Point types assigned to each experiment
pTypes <- c( 4, 4, 4, 4, 4, 4 )
#pTypes <- c( 4, 0, 1, 2, 3, 5 )


# ====== External support functions & definitions ======

if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-support-functions.R" )
# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, hpfilter, adf.test
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot, colSds
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, plot_lists
# !diagnostics suppress = twoord.plot, abs_max, plot_xy, lm_outl


# ==== Support stuff ====

if( repName == "" )
  repName <- baseName

# Generate fancy labels & build labels list legend
legends <- vector( )
legendList <- "Experiments: "
for( k in 1 : nExp ) {
  if( is.na( expVal[ k ]) || expVal[ k ] == "" )
    legends[ k ] <- paste( "Case", k )
  else
    legends[ k ] <- expVal[ k ]
  if( k != 1 )
    legendList <- paste0( legendList, ",  " )
  legendList <- paste0( legendList, "[", k, "] ", legends[ k ] )
}

# Number of periods to show in graphics
TmaxPlot <- nTsteps - warmUpPlot
TmaxStat <- nTsteps - warmUpStat
TmaskPlot <- ( warmUpPlot + 1 ) : nTsteps
TmaskStat <- ( warmUpStat + 1 ) : nTsteps

# Calculates the critical correlation limit for significance (under heroic assumptions!)
critCorr <- qnorm(1-(1-CI)/2) / sqrt(nTsteps)


# ==== Main code ====

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # create a daily output directory
  outDir <- format( Sys.time(), "%Y-%m-%d" )
  if( ! dir.exists( paste0( folder, "/", outDir ) ) )
    dir.create( paste0( folder, "/", outDir ) )

  cat( paste( "\nSaving results and data to:", paste0( folder, "/", outDir ), "\n" ) )

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_labor_plots_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", outDir, "/", repName, "_labor_plots.pdf" ),
         width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing experiments and generating reports...\n")

  #
  # ======= Labor market analysis =======
  #

  cat( "\nRunning Labor market analysis...\n" )

  shimer.series <- array( dim = c( numSeries, TmaxStat, nExp ) )
  temp.series <- array( dim = c( numSeries, TmaxStat ) )
  series.labels <- list( "u", "v", "v/u", "f", "s", "p", "rw", "w", "du", "g" )
  shimer.param <- array( dim = c( numParam, 2, nSize, nExp ) )
  param.labels <- list( "Beveridge curve", "Matching function", "Wage curve",
                        "Phillips curve", "Okun curve" )
  shimer.param.mc <- array( dim = c( numParam, 4, nExp ) )
  param.mc.labels <- list( "b avg", "b se", "R2 avg", "R2 se" )
  recovery.param <- array( dim = c( 3, nSize, nExp ) )
  recovery.param.mc <- array( dim = c( 6, nExp ) )

  # Calculate the data for each experiment and present it

  for( k in 1 : nExp ){

    #
    # ==== Compute statistics and find a nice case to present ====
    #

    R2.total <- -1
    for( j in 1 : nSize ){

      laborForce <- mcData[[k]][ TmaskStat, "LS", j ]

      # Find the gaps (in level) between unemployment, vacancy, entry and exit
      # This is used to force the average unemployment to be the same as
      # the average vacancy and so on, so the standard deviations of logs can be
      # compared (I guess this was the same trick Shimer used to have SDs compared)
      # For the following analysis, this have a scale effect only
      uvGap <- mean( mcData[[k]][ TmaskStat, "V", j ] -
                     mcData[[k]][ TmaskStat, "U", j ] )
      fvGap <- mean( mcData[[k]][ TmaskStat, "V", j ] -
                       mcData[[k]][ TmaskStat, "Lentry", j ] )

      # Calculates detrended unemployment for selected MC series
      series <- log0( ( mcData[[k]][ TmaskStat, "U", j ] + uvGap ) * laborForce )
      temp.series[ 1, ] <- series - hpfilter( series, smoothing ) $ trend

      # Calculates detrended job vacancies for selected MC series
      series <- log0( mcData[[k]][ TmaskStat, "V", j ] * laborForce )
      temp.series[ 2, ] <- series - hpfilter( series, smoothing ) $ trend

      # Calculates detrended job vacancies/unemployment ratio for selected MC series
      temp.series[ 3, ] <- temp.series[ 2, ] - temp.series[ 1, ]

      # Calculates detrended job-finding rate for selected MC series
      series <- log0( ( mcData[[k]][ TmaskStat, "Lentry", j ] + fvGap ) * laborForce )
      temp.series[ 4, ] <- series - hpfilter( series, smoothing ) $ trend

      # Calculates detrended real log wage for selected MC series
      series <- log0( mcData[[k]][ TmaskStat, "rw", j ] )
      temp.series[ 7, ] <- series - hpfilter( series, smoothing ) $ trend

      # Calculates detrended nominal log wage change for selected MC series
      series <- log0( mcData[[k]][ TmaskStat, "w", j ] )
      trend <- hpfilter( series, smoothing ) $ trend
      temp.series[ 8, 1 ] <- 0
      for( i in 2 : TmaxStat )
        temp.series[ 8, i ] <- ( series[ i ] - trend[ i ] ) - ( series[ i - 1 ] - trend[ i - 1 ] )

      # Calculates detrended unemployment change for selected MC series
      temp.series[ 9, 1 ] <- 0
      for( i in 2 : TmaxStat )
        temp.series[ 9, i ] <- temp.series[ 1, i ] - temp.series[ 1, i - 1 ]

      # Calculates detrended GDP log growth for selected MC series
      series <- log0( mcData[[k]][ TmaskStat, "GDP", j ] )
      trend <- hpfilter( series, smoothing ) $ trend
      temp.series[ 10, 1 ] <- 0
      for( i in 2 : TmaxStat )
        temp.series[ 10, i ] <- ( series[ i ] - trend[ i ] ) - ( series[ i - 1 ] - trend[ i - 1 ] )

      # Save curves parameters

      # Beveridge curve
      linReg <- lm( temp.series[ 2, ] ~ temp.series[ 1, ] )
      R2.bever <- summary( linReg ) $ adj.r.squared
      shimer.param[ 1, , j, k ] <- c( linReg $ coefficients[2], R2.bever )

      # Matching function
      linReg <- lm( temp.series[ 4, ] ~ temp.series[ 3, ] )
      R2.match <-  summary( linReg ) $ adj.r.squared
      shimer.param[ 2, , j, k ] <- c( linReg $ coefficients[2], R2.match )

      # Wage curve
      linReg <- lm( temp.series[ 7, ] ~ temp.series[ 1, ] )
      R2.wagec <-  summary( linReg ) $ adj.r.squared
      shimer.param[ 3, , j, k ] <- c( linReg $ coefficients[2], R2.wagec )

      # Phillips curve
      linReg <- lm( temp.series[ 8, ] ~ temp.series[ 1, ] )
      R2.phill <-  summary( linReg ) $ adj.r.squared
      shimer.param[ 4, , j, k ] <- c( linReg $ coefficients[2], R2.phill )

      # Okun curve
      linReg <- lm( temp.series[ 10, ] ~ temp.series[ 9, ] )
      R2.okun <-  summary( linReg ) $ adj.r.squared
      shimer.param[ 5, , j, k ] <- c( linReg $ coefficients[2], R2.okun )

      # Search for the best case to present
      if( ! is.nan( R2.bever ) && ! is.nan( R2.match ) && ! is.nan( R2.wagec ) &&
          ! is.nan( R2.phill ) && ! is.nan( R2.okun ) )
        if( ( R2.bever + R2.match + R2.wagec + R2.phill + R2.okun ) > R2.total ){
          mcCase <- j
          shimer.series[ , , k ] <- temp.series
          R2.total <- R2.bever + R2.match + R2.wagec + R2.phill + R2.okun
        }

      # Calculate average recovery times for unemployment time
      recovery <- FALSE
      recTime <- vector( mode = "numeric" )
      preCrisisTuAvg <- mcData[[ k ]][ warmUpStat, "TuAvg", j ]
      lastCrisis <- warmUpStat
      for( i in ( warmUpStat + 1 ) : nTsteps ) {
        if( recovery && mcData[[ k ]][ i, "TuAvg", j ] <= preCrisisTuAvg ) {
          recovery <- FALSE
          if( i - lastCrisis > crisisLen )         # record only crisis lasting longer than x periods
            recTime <- append( recTime, i - lastCrisis )
        }
        if( ! recovery && mcData[[ k ]][ i, "diff_GDP", j ] < crisisTh ) {
          recovery <- TRUE
          lastCrisis <- i
          preCrisisTuAvg <- mcData[[ k ]][ i - 1, "TuAvg", j ]
        }
      }

      # prepare to consolidate MC results
      if( length( recTime ) > 0 )
        recovery.param[ , j, k ] <- c( mean( recTime ), sd( recTime ), length( recTime ) )
      else
        recovery.param[ , j, k ] <- c( NA, NA, NA )
    }

    cat( " Experiment", k, ": MC run #", mcCase, "selected\n" )

    # Calculates detrended separation rate for selected MC series
    svGap <- mean( mcData[[k]][ TmaskStat, "V", mcCase ] -
                   mcData[[k]][ TmaskStat, "Lexit", mcCase ] )
    series <- log0( ( mcData[[k]][ TmaskStat, "Lexit", mcCase ] + svGap ) * laborForce )
    shimer.trend.5 <- hpfilter( series, smoothing ) $ trend
    shimer.series[ 5, , k ] <- series - shimer.trend.5

    # Calculates detrended per worker log production for selected MC series
    series <- log0( mcData[[k]][ TmaskStat, "Am", mcCase ] )
    shimer.trend.6 <- hpfilter( series, smoothing ) $ trend
    shimer.series[ 6, , k ] <- series - shimer.trend.6


    #
    # ==== Plot graphs ====
    #

    if( limOutl > 0 ) {
      subTitle <- paste0( "Outliers removed, included percentiles = ",
                          limOutl * 100, "-", ( 1 - limOutl ) * 100,
                          " / MC case = ", mcCase, " / period = ", warmUpStat, " - ", nTsteps )
    } else {
      subTitle <- paste( "MC case =", mcCase, "/ period =", warmUpStat, "-", nTsteps )
    }

    # ---- Beveridge curve ----

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 2, , k ], quant = limOutl,
             tit = paste( "Beveridge curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Vacancy rate" )

    # ---- Matching function ----

    plot_xy( shimer.series[ 3, , k ], shimer.series[ 4, , k ], quant = limOutl,
             tit = paste( "Matching function (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Vacancies/unemployment ratio", ylab = "Job-finding rate" )

    # ---- Wage curve ----

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 7, , k ], quant = limOutl,
             tit = paste( "Wage curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Log real wage" )

    # ---- Phillips curve ----

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 8, , k ], quant = limOutl,
             tit = paste( "Phillips curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Log nominal wage change" )

    # ---- Okun curve ----

    plot_xy( shimer.series[ 9, , k ], shimer.series[ 10, , k ], quant = limOutl,
             tit = paste( "Okun curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment change", ylab = "GDP growth" )

    # ---- Periodic separation ----

    plot( TmaskStat, shimer.series[ 5, , k ] + shimer.trend.5, type = "l",
          main = paste( "Periodic separation (", legends[k], ")" ),
          sub = paste( "( HP-filtered trend, smoothing parameter =",
                       smoothing, "/ MC case =", mcCase, ")" ),
          xlab = "Time", ylab = "Separation probability",
          col = colors[ 1 ], lty = lTypes[ 1 ] )

    lines( TmaskStat, shimer.trend.5, type = "l", lwd = 2,
           col = colors[ 1 ], lty = lTypes[ 1 ] )

    if( transMk > 0 )
      lines( x = c( transMk, transMk ),
             y = c( min( shimer.series[ 5, , k ] + shimer.trend.5 ),
                    max( shimer.series[ 5, , k ] + shimer.trend.5 ) ),
             lty = 3, col = "black" )

    legend( x = "topleft", inset = 0.03, cex = 0.8,
            legend = c( "Series", "Trend" ),
            lwd = c( 1, 2 ), col = c( colors[ 1 ], colors[ 1 ] ) )

    # ---- Labor productivity ----

    plot( TmaskStat, shimer.series[ 6, , k ] + shimer.trend.6, type = "l",
          main = paste( "Labor productivity (", legends[k], ")" ),
          sub = paste( "( HP-filtered trend, smoothing parameter =",
                       smoothing, "/ MC case =", mcCase, ")" ),
          xlab = "Time", ylab = "Average log labor productivity",
          col = colors[ 1 ], lty = lTypes[ 1 ] )

    lines( TmaskStat, shimer.trend.6, type = "l", lwd = 2,
           col = colors[ 1 ], lty = lTypes[ 1 ] )

    if( transMk > 0 )
      lines( x = c( transMk, transMk ),
             y = c( min( shimer.series[ 6, , k ] + shimer.trend.6 ),
                    max( shimer.series[ 6, , k ] + shimer.trend.6 ) ),
             lty = 3, col = "black" )

    legend( x = "topleft", inset = 0.03, cex = 0.8,
            legend = c( "Series", "Trend" ),
            lwd = c( 1, 2 ), col = c( colors[ 1 ], colors[ 1 ] ) )

    # ---- Vacancy-unemployment & productivity ----

    mL <- abs_max( shimer.series[ 3, , k ], quant = 0 )
    mR <- abs_max( shimer.series[ 6, , k ], quant = 0 )

    twoord.plot( TmaskStat, shimer.series[ 3, , k ],
                 TmaskStat, shimer.series[ 6, , k ],
                 main = paste( "Vacancy-unemployment & productivity (", legends[k], ")" ),
                 sub = paste( "( MC case =", mcCase, ")" ),
                 xlab = "Time", ylab = "Vacancy-unemployment rate",
                 rylab = "Average log labor productivity",
                 lcol = colors[ 1 ], rcol = colors[ 2 ],
                 lylim = c( -mL, mL ), rylim = c( -mR, mR ), type = "l" )

    if( transMk > 0 )
      lines( x = c( transMk, transMk ), y = c( -mL, mL ), lty = 3, col = "black" )

    legend( x = "topleft", inset = 0.03, cex = 0.8,
           legend = c( "Vacancy-unemployment", "Productivity" ),
           lwd = 2, col = colors )


    #
    # ======= Experiments comparison table =======
    #

    shimer.results <- matrix( c(
      sd( shimer.series[ 1, , k ] ), sd( shimer.series[ 2, , k ] ), sd( shimer.series[ 3, , k ] ),
      sd( shimer.series[ 4, , k ] ), sd( shimer.series[ 5, , k ] ), sd( shimer.series[ 6, , k ] ),

      acf( shimer.series[ 1, , k ], plot = F )$acf[2], acf( shimer.series[ 2, , k ], plot = F )$acf[2],
      acf( shimer.series[ 3, , k ], plot = F )$acf[2],
      acf( shimer.series[ 4, , k ], plot = F )$acf[2], acf( shimer.series[ 5, , k ], plot = F )$acf[2],
      acf( shimer.series[ 6, , k ], plot = F )$acf[2],

      1, cor(  shimer.series[ 1, , k ], shimer.series[ 2, , k ] ), cor(  shimer.series[ 1, , k ],
                                                                         shimer.series[ 3, , k ] ),
      cor(  shimer.series[ 1, , k ], shimer.series[ 4, , k ] ), cor(  shimer.series[ 1, , k ],
                                                                      shimer.series[ 5, , k ] ),
      cor(  shimer.series[ 1, , k ], shimer.series[ 6, , k ] ),

      NA, 1, cor(  shimer.series[ 2, , k ], shimer.series[ 3, , k ] ), cor(  shimer.series[ 2, , k ],
                                                                             shimer.series[ 4, , k ] ),
      cor(  shimer.series[ 2, , k ], shimer.series[ 5, , k ] ), cor(  shimer.series[ 2, , k ],
                                                                      shimer.series[ 6, , k ] ),

      NA, NA, 1, cor(  shimer.series[ 3, , k ], shimer.series[ 4, , k ] ),
      cor(  shimer.series[ 3, , k ], shimer.series[ 5, , k ] ),
      cor(  shimer.series[ 3, , k ], shimer.series[ 6, , k ] ),

      NA, NA, NA, 1, cor(  shimer.series[ 4, , k ], shimer.series[ 5, , k ] ),
      cor(  shimer.series[ 4, , k ], shimer.series[ 6, , k ] ),

      NA, NA, NA, NA, 1, cor(  shimer.series[ 5, , k ], shimer.series[ 6, , k ] ),

      NA, NA, NA, NA, NA, 1
    ), ncol = 6, byrow = T )

    # Print experiments table

    colnames( shimer.results ) <- unlist( series.labels )[ 1 : 6 ]
    rownames( shimer.results ) <- cbind( c( "Standard deviation", "Quarterly autocorrelation",
                                            unlist( series.labels )[ 1 : 6 ] ) )
    plot.results <- formatC( shimer.results, digits = sDigits, format = "g" )
    plot.results[ grep( "NA", plot.results ) ] <- ""
    textplot( plot.results, cmar = 1, cex = 1.0 )
    title <- paste( "Summary Statistics (", legends[ k ], ")" )
    subTitle <- paste( "( correlation matrix: unemployment, vacancy, vacancy/unemployment, job-finding, separation, productivity / MC case =",
                       mcCase, "/ period =", warmUpStat, "-", nTsteps, ")" )
    title( main = title, sub = subTitle )

    # Find MC results for curves parameters
    for( i in 1 : numParam ){
      shimer.param.mc[ i, 1, k ] <- mean( shimer.param[ i, 1, , k ] )
      shimer.param.mc[ i, 2, k ] <- sd( shimer.param[ i, 1, , k ] ) / sqrt( nSize )
      shimer.param.mc[ i, 3, k ] <- mean( shimer.param[ i, 2, , k ] )
      shimer.param.mc[ i, 4, k ] <- sd( shimer.param[ i, 2, , k ] ) / sqrt( nSize )
    }

    # Calculate average recovery times for unemployment time
    recovery.param.mc[ 1, k ] <- mean( recovery.param[ 1, , k ], na.rm = TRUE )
    recovery.param.mc[ 2, k ] <- sd( recovery.param[ 1, , k ], na.rm = TRUE ) / sqrt( nSize )
    recovery.param.mc[ 3, k ] <- mean( recovery.param[ 2, , k ], na.rm = TRUE )
    recovery.param.mc[ 4, k ] <- sd( recovery.param[ 2, , k ], na.rm = TRUE ) / sqrt( nSize )
    recovery.param.mc[ 5, k ] <- mean( recovery.param[ 3, , k ], na.rm = TRUE )
    recovery.param.mc[ 6, k ] <- sd( recovery.param[ 3, , k ], na.rm = TRUE ) / sqrt( nSize )
  }

  rm( temp.series, temp.trends )

  # Build per case curves statistics table

  curves.param <- shimer.param.mc[ , , 1 ]
  curves.labels <- c( paste0( param.mc.labels[[1]], "[1]" ), paste0( param.mc.labels[[2]], "[1]" ),
                      paste0( param.mc.labels[[3]], "[1]" ), paste0( param.mc.labels[[4]], "[1]" ) )

  if( nExp > 1 ){
    # Create 2D table
    for(k in 2 : nExp){
      curves.param <- cbind( curves.param, shimer.param.mc[ , , k ] )
      curves.labels <- cbind( curves.labels, c( paste0( param.mc.labels[[1]], "[", k, "]" ),
                                                paste0( param.mc.labels[[2]], "[", k, "]" ),
                                                paste0( param.mc.labels[[3]], "[", k, "]" ),
                                                paste0( param.mc.labels[[4]], "[", k, "]" ) ) )
    }
  }

  # Print curves table
  colnames( curves.param ) <- curves.labels
  rownames( curves.param ) <- param.labels

  textplot( formatC( curves.param, digits = sDigits, format = "g" ), cmar = 1 )
  title <- paste( "Curves Fitting ( all experiments )" )
  subTitle <- paste( "( numbers in brackets indicate the experiment number / MC runs =",
                     nSize, "/ period =", warmUpStat, "-", nTsteps, ")" )
  title( main = title, sub = subTitle )
  mtext( legendList, side = 1, line = -3, outer = TRUE )

  # Write table to the disk as CSV files for Excel
  write.csv( curves.param, quote = FALSE,
             paste0( folder, "/", outDir, "/", repName, "", k, "_curve_fit.csv" ) )


  #
  # ======= Employment time recovery times table =======
  #

  recovery <- matrix( c( recovery.param.mc[ 5, 1 ], recovery.param.mc[ 6, 1 ],
                         recovery.param.mc[ 1, 1 ], recovery.param.mc[ 2, 1 ],
                         recovery.param.mc[ 3, 1 ], recovery.param.mc[ 4, 1 ] ) )
  recovery.labels <- legends[ 1 ]

  if( nExp > 1 ){
    # Create 2D table
    for(k in 2 : nExp){
      recovery <- cbind( recovery, c( recovery.param.mc[ 5, k ], recovery.param.mc[ 6, k ],
                                      recovery.param.mc[ 1, k ], recovery.param.mc[ 2, k ],
                                      recovery.param.mc[ 3, k ], recovery.param.mc[ 4, k ] ) )
      recovery.labels <- append( recovery.labels, legends[ k ] )
    }
  }

  colnames( recovery ) <- recovery.labels
  rownames( recovery ) <- c( "Avg. number of crisis", "(s.e.)", "Avg. recovery periods",
                             "(s.e.)", "Std. dev. rec. periods", "(s.e.)" )

  textplot( formatC( recovery, digits = sDigits, format = "g" ), cmar = 1 )
  title <- paste( "Unemployment time recovery after crisis ( all experiments )" )
  subTitle <- paste( "( MC standard error in parentheses / MC runs =",
                     nSize, "/ period =", warmUpStat, "-", nTsteps, ")" )
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( recovery, quote = FALSE,
             paste0( folder, "/", outDir, "/", repName, "", k, "_Tu_recovery.csv" ) )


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
  options( warn = 0 )
  cat( "\n", as.character( Sys.time( ) ), "-> Releasing resources...\n\n" )
  totalTime <- proc.time( ) - startTime
  print( totalTime )
  # Close PDF plot file
  dev.off()
})
