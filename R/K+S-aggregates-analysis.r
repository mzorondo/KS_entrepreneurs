#******************************************************************
#
# ----------------- K+S Aggregates analysis ---------------------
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
logVars <- c( "GDP", "EItot", "dNtot", "Creal", "Ir", "Debtot1", "Debtot2",
              "NWb", "NWtot1", "NWtot2", "Stot1", "Stot2", "Am", "AavgPreChg2",
              "AavgPostChg2", "w", "rw", "rwAvgPreChg2", "rwAvgPostChg2",
              "G", "Gbailout", "Gtrain", "Tax", "Deb", "Def", "BadDeb", "TC",
              "Loans", "Bda", "W1", "W2", "B2" )
aggrVars <- append( logVars, c( "diff_GDP", "diff_cpi", "Qu2", "d_Am", "F1", "F2",
                                "nent1", "nent2", "next1", "next2", "f2postChg",
                                "H1", "H2", "Immtot2", "Inntot2", "Mutot", "r",
                                "U", "Ue", "V", "Lentry", "Lexit", "part", "tenure",
                                "diff_w", "wGini", "wSD", "sTavg", "sVavg",
                                "AsdPreChg2", "AsdPostChg2", "cpi", "qAvg2",
                                "qAvgPreChg2", "qAvgPostChg2" ) )

# Variables to test for stationarity and ergodicity
statErgo.vars <- c( "diff_GDP", "d_Am", "diff_w", "wSD", "V", "U",
                    "wGini", "Mutot", "H1", "H2" )


# ==== Log start mark ====

cat( "\nK+S aggregates analysis\n=======================\n" )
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
if( nKeep > 0 ){
  nTsteps <- min( nKeep, nTsteps )
} else {
  nKeep <- nTsteps
}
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
  mc <- read.3d.lsd( myFiles, aggrVars, skip = iniDrop, nrows = nKeep, nnodes = lsdCores )

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( mc )

  # Insert a t column
  t <- as.integer( rownames( stats$avg ) )
  A <- as.data.frame( cbind( t, stats$avg ) )
  S <- as.data.frame( cbind( t, stats$sd ) )
  M <- as.data.frame( cbind( t, stats$max ) )
  m <- as.data.frame( cbind( t, stats$min ) )

  # Write to the disk as (European) CSV files for Excel
  write.csv( A, paste0( folder, "/", baseName, "", exper, "_aggr_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, "", exper, "_aggr_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, "", exper, "_aggr_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, "", exper, "_aggr_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, "", exper, "_aggr.Rdata" )
  save( mc, A, S, M, m, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, "", i, "_aggr.Rdata" )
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

    # load each experiment in parallel
    tmpFiles <- parLapplyLB( cl, 1 : nExp, readExp )

    stopCluster( cl )

  } else {

    # load each experiment serially
    tmpFiles <- lapply( 1 : nExp, readExp )
  }
}

# ---- Organize data read from files ----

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
lowP      <- 6      # bandpass filter minimum period
highP     <- 32     # bandpass filter maximum period
bpfK      <- 12     # bandpass filter order
lags      <- 4      # lags to analyze
bPlotCoef <- 1.5    # boxplot whiskers extension from the box (0=extremes)
bPlotNotc <- FALSE  # use boxplot notches
smoothing <- 1e5    # HP filter smoothing factor (lambda)
crisisTh  <- -0.03  # crisis growth threshold
crisisLen <- 3      # crisis minimum duration (periods)
crisisPre <- 4      # pre-crisis period to base trend start (>=1)
crisisRun <- 0      # the crisis case to be plotted (0=auto)
crisesPlt <- TRUE   # plot all the crisis plots in a separate pdf file?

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

library( LSDsensitivity, verbose = FALSE, quietly = TRUE )
if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-support-functions.R" )
# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, hpfilter, adf.test
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot, colSds
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, plot_lists
# !diagnostics suppress = twoord.plot, abs_max, plot_xy, lm_outl
# !diagnostics suppress = plot_recovery, plot_bpf, colMins, colMaxs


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
TmaskBpf <- ( bpfK + 1 ) : ( TmaxStat - bpfK )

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
    png( paste0( folder, "/", outDir, "/", repName, "_aggr_plots_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", outDir, "/", repName, "_aggr_plots.pdf" ),
         width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  #
  # ====== MC PLOTS GENERATION ======
  #

  cat( "\nProcessing experiments and generating reports...\n")

  #
  # ------ GDP, consumption and investment cases comparison charts ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] ),
                       log0( Adata[[k]]$Ir[ TmaskPlot ] ),
                       log0( Adata[[k]]$Creal[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$GDP[ TmaskPlot ] ),
                      log0( mdata[[k]]$Ir[ TmaskPlot ] ),
                      log0( mdata[[k]]$Creal[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$GDP[ TmaskPlot ] ),
                      log0( Mdata[[k]]$Ir[ TmaskPlot ] ),
                      log0( Mdata[[k]]$Creal[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$Ir[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ir[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$Creal[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Creal[ TmaskPlot ]  / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$Ir[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ir[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$Creal[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Creal[ TmaskPlot ]  / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Logs",
              tit = "GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )

  #
  # ------ GDP Graphs ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ) {

    # create the GDP @ 100% utilization series
    Sgdp100 <- sqrt( Sdata[[k]]$GDP ^ 2 + Sdata[[k]]$Qu2 ^ 2 ) # very crude approximation
    Agdp100 <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[k]]$Qu2[  i ] ) && Adata[[k]]$Qu2[ i ] != 0 )
        Agdp100[ i ] <- Adata[[k]]$GDP[ i ] / Adata[[k]]$Qu2[ i ]
      else
        Agdp100[ i ] <- NA
    }
    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] ),
                       log0( Agdp100[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$GDP[ TmaskPlot ] ),
                      log0( mdata[[k]]$GDP[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$GDP[ TmaskPlot ] ),
                      log0( Mdata[[k]]$GDP[ TmaskPlot ] /
                        min( Adata[[k]]$Qu2[ TmaskPlot ], na.rm = TRUE ) ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Agdp100[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sgdp100[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Agdp100[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sgdp100[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log GDP",
              tit = "GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Effective GDP", "GDP @ 100% utilization" ) )

  #
  # ------ Tax & government expenditures in GDP terms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Tax[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                       Adata[[k]]$G[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                       Adata[[k]]$Gtrain[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Tax[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      mdata[[k]]$G[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      mdata[[k]]$Gtrain[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Tax[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      Mdata[[k]]$G[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      Mdata[[k]]$Gtrain[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Tax[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Tax[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$G[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$G[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Gtrain[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Gtrain[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Tax[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Tax[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$G[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$G[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Gtrain[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Gtrain[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log government tax income and expenditure over GDP",
              tit = "Government income and expenditure on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Tax", "Total expenditure", "Training expenditure" ) )

  #
  # ------ Government deficit in GDP terms------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Def[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Def[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Def[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Def[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Def[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Def[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Def[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Government deficit over GDP",
              tit = "Government deficit on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Deficit" ) )

  #
  # ------ Government debt and total credit supply in GDP terms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$TC[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                       Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$TC[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      mdata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$TC[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      Mdata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$TC[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$TC[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Deb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$TC[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$TC[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Deb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total credit supply and government debt over GDP",
              tit = "Total credit supply and government debt on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Total credit", "Gov. debt" ) )

  #
  # ------ Total Credit, loans and bad debt in GDP terms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Loans[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                       Adata[[k]]$BadDeb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Loans[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      mdata[[k]]$BadDeb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Loans[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ],
                      Mdata[[k]]$BadDeb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Loans[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Loans[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$BadDeb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$BadDeb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Loans[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Loans[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$BadDeb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$BadDeb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total banks loans and bad debt over GDP",
              tit = "Total loans and bad debt on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Loans", "Bad debt" ) )

  #
  # ------ Banks fragility (Bda) ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Bda[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Bda[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Bda[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Bda[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Bda[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Bda[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Bda[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Accumulated banks bad debt over assets",
              tit = "Financial fragility",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Capacity utilization and labor market participation rates ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Qu2[ TmaskPlot ],
                       Adata[[k]]$part[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Qu2[ TmaskPlot ],
                      mdata[[k]]$part[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Qu2[ TmaskPlot ],
                      Mdata[[k]]$part[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Qu2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Qu2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$part[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$part[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Qu2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Qu2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$part[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$part[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Rate",
              tit = "Capacity utilization and participation rates",
              subtit = paste( "capacity in sector 2 only / MC runs =", nSize ),
              leg2 = c( "Utilization", "Participation" ) )

  #
  # ------ Unemployment and vacancy rates ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$U[ TmaskPlot ],
                       Adata[[k]]$V[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$U[ TmaskPlot ],
                      mdata[[k]]$V[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$U[ TmaskPlot ],
                      Mdata[[k]]$V[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$U[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$U[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$V[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$V[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$U[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$U[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$V[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$V[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Rate",
              tit = "Unemployment and vacancy rates",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Unemployment", "Vacancy" ) )

  #
  # ------ Real wages ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$rw[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$rw[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$rw[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$rw[ TmaskPlot ] -
                           qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rw[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$rw[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rw[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log wages",
              tit = "Real wages average",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Wages dispersion ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$wSD[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$wSD[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$wSD[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$wSD[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wSD[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$wSD[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wSD[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Standard deviation of log wages",
              tit = "Real wages dispersion",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Real wages by firm type in sector 2 ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$rwAvgPreChg2[ TmaskPlot ] ),
                       log0( Adata[[k]]$rwAvgPostChg2[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$rwAvgPreChg2[ TmaskPlot ] ),
                      log0( mdata[[k]]$rwAvgPostChg2[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$rwAvgPreChg2[ TmaskPlot ] ),
                      log0( Mdata[[k]]$rwAvgPostChg2[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$rwAvgPreChg2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rwAvgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$rwAvgPostChg2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rwAvgPostChg2[ TmaskPlot ]  / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$rwAvgPreChg2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rwAvgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$rwAvgPostChg2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$rwAvgPostChg2[ TmaskPlot ]  / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log real wages",
              tit = "Real wages by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )

  #
  # ------ Real wages share in GDP terms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    SWreal <- sqrt( Sdata[[k]]$W1 ^ 2 + Sdata[[k]]$W2 ^ 2 ) / Adata[[k]]$cpi # very crude approximation
    AWreal <- MWreal <- mWreal <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[k]]$cpi[ i ] ) && Adata[[k]]$cpi[ i ] != 0 ) {
        AWreal[ i ] <- ( Adata[[k]]$W1[ i ] + Adata[[k]]$W2[ i ] ) / Adata[[k]]$cpi[ i ]
        MWreal[ i ] <- ( Mdata[[k]]$W1[ i ] + Mdata[[k]]$W2[ i ] ) / Adata[[k]]$cpi[ i ]
        mWreal[ i ] <- ( mdata[[k]]$W1[ i ] + mdata[[k]]$W2[ i ] ) / Adata[[k]]$cpi[ i ]
      } else {
        AWreal[ i ] <- NA
        MWreal[ i ] <- NA
        mWreal[ i ] <- NA
      }
    }
    # MC averages
    exps[[k]] <- list( AWreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mWreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( MWreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( AWreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * SWreal[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( AWreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * SWreal[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total real wages on GDP",
              tit = "Wage share", subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Real bonuses share in GDP terms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    SBreal <- Sdata[[k]]$B2 / Adata[[k]]$cpi
    ABreal <- MBreal <- mBreal <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[k]]$cpi[ i ] ) && Adata[[k]]$cpi[ i ] != 0 ) {
        ABreal[ i ] <- Adata[[k]]$B2[ i ] / Adata[[k]]$cpi[ i ]
        MBreal[ i ] <- Mdata[[k]]$B2[ i ] / Adata[[k]]$cpi[ i ]
        mBreal[ i ] <- mdata[[k]]$B2[ i ] / Adata[[k]]$cpi[ i ]
      } else {
        ABreal[ i ] <- NA
        MBreal[ i ] <- NA
        mBreal[ i ] <- NA
      }
    }
    # MC averages
    exps[[k]] <- list( ABreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mBreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( MBreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( ABreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * SBreal[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( ABreal[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * SBreal[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total real bonuses on GDP",
              tit = "Bonus share", subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Gini index ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$wGini[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$wGini[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$wGini[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$wGini[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wGini[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$wGini[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wGini[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Workers' income Gini index",
              tit = "Gini index",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ------ Average tenure and vintage skills ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$sTavg[ TmaskPlot ],
                       Adata[[k]]$sVavg[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$sTavg[ TmaskPlot ],
                      mdata[[k]]$sVavg[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$sTavg[ TmaskPlot ],
                      Mdata[[k]]$sVavg[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$sTavg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$sTavg[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$sVavg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$sVavg[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$sTavg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$sTavg[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$sVavg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$sVavg[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Average skills level",
              tit = "Workers skills",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Tenure skills", "Vintage skills" ) )

  #
  # ------ Innovation and imitation in sector 1 ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Inntot2[ TmaskPlot ],
                       Adata[[k]]$Immtot2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Inntot2[ TmaskPlot ],
                      mdata[[k]]$Immtot2[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Inntot2[ TmaskPlot ],
                      Mdata[[k]]$Immtot2[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Inntot2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Inntot2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Immtot2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Immtot2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Inntot2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Inntot2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$Immtot2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Immtot2[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Share of innovating and imitating firms",
              tit = "Innovation and imitation",
              subtit = paste( "sector 1 only / MC runs =", nSize ),
              leg2 = c( "Innovation", "Imitation" ) )

  #
  # ------ Productivity by firm type in sector 2 ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$AavgPreChg2[ TmaskPlot ] ),
                       log0( Adata[[k]]$AavgPostChg2[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$AavgPreChg2[ TmaskPlot ] ),
                      log0( mdata[[k]]$AavgPostChg2[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$AavgPreChg2[ TmaskPlot ] ),
                      log0( Mdata[[k]]$AavgPostChg2[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$AavgPreChg2[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$AavgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$AavgPostChg2[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$AavgPostChg2[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$AavgPreChg2[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$AavgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[k]]$AavgPostChg2[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$AavgPostChg2[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log productivity",
              tit = "Productivity by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )

  #
  # ------ Productivity SD by firm type in sector 2 ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$AsdPreChg2[ TmaskPlot ],
                       Adata[[k]]$AsdPostChg2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$AsdPreChg2[ TmaskPlot ],
                      mdata[[k]]$AsdPostChg2[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$AsdPreChg2[ TmaskPlot ],
                      Mdata[[k]]$AsdPostChg2[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$AsdPreChg2[ TmaskPlot ] -
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[k]]$AsdPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$AsdPostChg2[ TmaskPlot ] -
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[k]]$AsdPostChg2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$AsdPreChg2[ TmaskPlot ] +
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[k]]$AsdPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$AsdPostChg2[ TmaskPlot ] +
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[k]]$AsdPostChg2[ TmaskPlot ] / sqrt( nSize ) )
  }
  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Standard deviation of log productivity",
              tit = "Productivity standard deviation by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )

  #
  # ------ Quality by firm type in sector 2 ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$qAvgPreChg2[ TmaskPlot ],
                       Adata[[k]]$qAvgPostChg2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$qAvgPreChg2[ TmaskPlot ],
                      mdata[[k]]$qAvgPostChg2[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$qAvgPreChg2[ TmaskPlot ],
                      Mdata[[k]]$qAvgPostChg2[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$qAvgPreChg2[ TmaskPlot ] -
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[k]]$qAvgPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$qAvgPostChg2[ TmaskPlot ] -
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[k]]$qAvgPostChg2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$qAvgPreChg2[ TmaskPlot ] +
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[k]]$qAvgPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$qAvgPostChg2[ TmaskPlot ] +
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[k]]$qAvgPostChg2[ TmaskPlot ] / sqrt( nSize ) )
  }
  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Consumer-good quality index",
              tit = "Product quality by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )

  #
  # ------ Market share of post-change firms ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$f2postChg[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$f2postChg[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$f2postChg[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$f2postChg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$f2postChg[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$f2postChg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$f2postChg[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time",
              ylab = "Market share",
              tit = "Market share of post-change firms",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )

  #
  # ------ Firms in the market ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$F2[ TmaskPlot ],
                       Adata[[k]]$F1[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$F2[ TmaskPlot ],
                      mdata[[k]]$F1[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$F2[ TmaskPlot ],
                      Mdata[[k]]$F1[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$F2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$F2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$F1[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$F1[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$F2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$F2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[k]]$F1[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$F1[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Number of firms",
              tit = "Firms operating in the market",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Consumption-good sector", "Capital-good sector" ) )

  #
  # ------ Firms net entry trend in the market ------
  #

  netEntTrd1 <- netEntTrd2 <- list( )
  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ) {

    # calculate net entry rate trends per MC sample
    netEntTrd1[[ k ]] <- netEntTrd2[[ k ]] <- matrix( nrow = 0, ncol = nTsteps )
    for( j in 1 : nSize ) {   # for each MC case
      netEntTrd1[[ k ]] <- rbind( netEntTrd1[[ k ]],
                           hpfilter( mcData[[ k ]][ , "nent1", j ] - mcData[[ k ]][ , "next1", j ],
                                     smoothing ) $ trend[ , 1 ] )
      netEntTrd2[[ k ]] <- rbind( netEntTrd2[[ k ]],
                           hpfilter( mcData[[ k ]][ , "nent2", j ] - mcData[[ k ]][ , "next2", j ],
                                     smoothing ) $ trend[ , 1 ] )
    }

    # calculate MC results
    AnetEntrTrd1 <- colMeans( netEntTrd1[[ k ]], na.rm = TRUE )
    AnetEntrTrd2 <- colMeans( netEntTrd2[[ k ]], na.rm = TRUE )
    SnetEntrTrd1 <- colSds( netEntTrd1[[ k ]], na.rm = TRUE )
    SnetEntrTrd2 <- colSds( netEntTrd2[[ k ]], na.rm = TRUE )
    mnetEntrTrd1 <- colMins( netEntTrd1[[ k ]], na.rm = TRUE )
    mnetEntrTrd2 <- colMins( netEntTrd2[[ k ]], na.rm = TRUE )
    MnetEntrTrd1 <- colMaxs( netEntTrd1[[ k ]], na.rm = TRUE )
    MnetEntrTrd2 <- colMaxs( netEntTrd2[[ k ]], na.rm = TRUE )

    # MC averages
    exps[[k]] <- list( AnetEntrTrd2[ TmaskPlot ],
                       AnetEntrTrd1[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mnetEntrTrd2[ TmaskPlot ],
                      mnetEntrTrd1[ TmaskPlot ] )
    max[[k]] <- list( MnetEntrTrd2[ TmaskPlot ],
                      MnetEntrTrd1[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( AnetEntrTrd2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * SnetEntrTrd2[ TmaskPlot ] / sqrt( nSize ),
                     AnetEntrTrd1[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * SnetEntrTrd1[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[k]] <- list( AnetEntrTrd2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * SnetEntrTrd2[ TmaskPlot ] / sqrt( nSize ),
                     AnetEntrTrd1[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * SnetEntrTrd1[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Number of net entrant firms (HP-filtered)",
              tit = "Net entry of firms trend",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Consumption-good sector", "Capital-good sector" ) )

  #
  # ------ Concentration ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$H2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$H2[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$H2[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$H2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$H2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$H2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$H2[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time",
              ylab = "Standardized Herfindahl-Hirschman index",
              tit = "Market concentration",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )

  #
  # ------ Markup ------
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Mutot[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Mutot[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Mutot[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Mutot[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Mutot[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Mutot[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Mutot[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Weighted average mark-up rate",
              tit = "Mark-up average",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )

  #
  # ====== STATISTICS GENERATION ======
  #

  # Create vectors and lists to hold the Monte Carlo results
  gdp.growth <- cReal.growth <- iR.growth <- Am.growth <- rw.growth <-
    sT.growth <- tenure.growth <- gdp.sd <- cReal.sd <- iR.sd <- Am.sd <-
    rw.sd <- sT.sd <- tenure.sd <- vector( mode = "numeric", length = nSize )
  gdp.adf <- cReal.adf <- iR.adf <- Am.adf <- rw.adf <- sT.adf <- tenure.adf <-
    gdp.bpf.adf <- cReal.bpf.adf <- iR.bpf.adf <- Am.bpf.adf <- rw.bpf.adf <-
    sT.bpf.adf <- tenure.bpf.adf <- list( )

  gdp.gdp <- cReal.gdp <- iR.gdp <- Am.gdp <- rw.gdp <- totDeb.gdp <-
    liqSale.gdp <- bankrup.gdp <- EItot.gdp <- dNtot.gdp <- Mutot.gdp <-
    U.gdp <- V.gdp <- Lentry.gdp <- Lexit.gdp <- netEntr.gdp <-
    entry.gdp <- list( )
  gdp.gdp.pval <- cReal.gdp.pval <- iR.gdp.pval <- Am.gdp.pval <-
    rw.gdp.pval <- totDeb.gdp.pval <- liqSale.gdp.pval <- bankrup.gdp.pval <-
    EItot.gdp.pval <- dNtot.gdp.pval <- Mutot.gdp.pval <- U.gdp.pval <-
    V.gdp.pval <- Lentry.gdp.pval <- Lexit.gdp.pval <- netEntr.gdp.pval <-
    entry.gdp.pval <- vector( mode = "numeric", length = nExp )

  for(k in 1 : nExp){ # Experiment k

    #
    # ---- Bandpass filtered GDP, consumption and investment cycles graphic ----
    #

    plot_bpf( list( log0( Adata[[k]]$GDP ), log0( Adata[[k]]$Creal ),
                    log0( Adata[[k]]$Ir ), log0( Adata[[k]]$Am ) ),
              pl = lowP, pu = highP, nfix = bpfK, mask = TmaskPlot,
              mrk = transMk, col = colors, lty = lTypes,
              leg = c("GDP", "Consumption", "Investment", "Productivity" ),
              xlab = "Time", ylab = "Filtered series",
              tit = paste( "GDP cycles (", legends[ k ], ")" ),
              subtit = paste( "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12 / MC runs =",
                              nSize, ")" ) )

    #
    # ---- Bandpass filtered vacancy, unemployment and productivity ----
    #

    plot_bpf( list( Adata[[k]]$U, Adata[[k]]$V ),
              pl = lowP, pu = highP, nfix = bpfK, mask = TmaskPlot,
              mrk = transMk, col = colors, lty = lTypes,
              leg = c( "Productivity", "Unemployment", "Vacancy" ),
              xlab = "Time", ylab = "Filtered series",
              tit = paste( "Shimer puzzle (", legends[ k ], ")" ),
              subtit = paste( "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12 / MC runs =",
                              nSize, ")" ) )

    #
    # ---- Bandpass filtered GDP and net entry ----
    #

    plot_bpf( list( log0( Adata[[k]]$GDP ), Adata[[ k ]]$nent2 - Adata[[ k ]]$next2 ),
              pl = lowP, pu = highP, nfix = bpfK, mask = TmaskPlot,
              mrk = transMk, resc = c( 0.5, NA ), col = colors, lty = lTypes,
              leg = c( "GDP", "Net entry (sector 2)" ),
              xlab = "Time", ylab = "Filtered series (rescaled)",
              tit = paste( "Net entry dynamics and business cycle (", legends[ k ], ")" ),
              subtit = paste( "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12 / MC runs =",
                              nSize, ")" ) )

    #
    # ==== Statistics computation for tables ====
    #

    for(j in 1 : nSize){  # Execute for every Monte Carlo run

      # Monte carlo average growth rates
      gdp.growth[j] <- (log0(mcData[[k]][nTsteps,"GDP",j]) -
                          log0(mcData[[k]][warmUpStat + 1,"GDP",j])) / ( nTsteps - warmUpStat )
      cReal.growth[j] <- (log0(mcData[[k]][nTsteps,"Creal",j]) -
                            log0(mcData[[k]][warmUpStat + 1,"Creal",j])) / ( nTsteps - warmUpStat )
      iR.growth[j] <- (log0(mcData[[k]][nTsteps,"Ir",j]) -
                         log0(mcData[[k]][warmUpStat + 1,"Ir",j])) / ( nTsteps - warmUpStat )
      Am.growth[j] <- (log0(mcData[[k]][nTsteps,"Am",j]) -
                         log0(mcData[[k]][warmUpStat + 1,"Am",j])) / ( nTsteps - warmUpStat )
      rw.growth[j] <- (log0(mcData[[k]][nTsteps,"rw",j]) -
                         log0(mcData[[k]][warmUpStat + 1,"rw",j])) / ( nTsteps - warmUpStat )
      sT.growth[j] <- (log0(mcData[[k]][nTsteps,"sTavg",j]) -
                         log0(mcData[[k]][warmUpStat + 1,"sTavg",j])) / ( nTsteps - warmUpStat )
      tenure.growth[j] <- (log0(mcData[[k]][nTsteps,"tenure",j]) -
                         log0(mcData[[k]][warmUpStat + 1,"tenure",j])) / ( nTsteps - warmUpStat )

      # Apply Baxter-King filter to the series
      gdp.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"GDP",j]), pl = lowP, pu = highP, nfix = bpfK)
      cReal.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Creal",j]), pl = lowP, pu = highP, nfix = bpfK)
      iR.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Ir",j]), pl = lowP, pu = highP, nfix = bpfK)
      Am.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Am",j]), pl = lowP, pu = highP, nfix = bpfK)
      rw.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"rw",j]), pl = lowP, pu = highP, nfix = bpfK)
      sT.bpf <- bkfilter(mcData[[k]][ TmaskStat,"sTavg",j], pl = lowP, pu = highP, nfix = bpfK)
      tenure.bpf <- bkfilter(mcData[[k]][ TmaskStat,"tenure",j], pl = lowP, pu = highP, nfix = bpfK)
      totDeb.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Debtot1",j] + mcData[[k]][ TmaskStat,"Debtot2",j]),
                             pl = lowP, pu = highP, nfix = bpfK)
      liqSale.bpf <- bkfilter((mcData[[k]][ TmaskStat,"NWtot1",j] + mcData[[k]][ TmaskStat,"NWtot2",j]) /
                                (mcData[[k]][ TmaskStat,"Stot1",j] + mcData[[k]][ TmaskStat,"Stot2",j]),
                              pl = lowP, pu = highP, nfix = bpfK)
      bankrup.bpf <- bkfilter(mcData[[k]][ TmaskStat,"next2",j] / mcData[[k]][ TmaskStat,"F2",j],
                              pl = lowP, pu = highP, nfix = bpfK)
      EItot.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"EItot",j]), pl = lowP, pu = highP, nfix = bpfK)
      dNtot.bpf <- bkfilter(mcData[[k]][ TmaskStat,"dNtot",j], pl = lowP, pu = highP, nfix = bpfK)
      Mutot.bpf <- bkfilter(mcData[[k]][ TmaskStat,"Mutot",j], pl = lowP, pu = highP, nfix = bpfK)
      U.bpf <- bkfilter(mcData[[k]][ TmaskStat,"U",j], pl = lowP, pu = highP, nfix = bpfK)
      V.bpf <- bkfilter(mcData[[k]][ TmaskStat,"V",j], pl = lowP, pu = highP, nfix = bpfK)
      Lentry.bpf <- bkfilter(mcData[[k]][ TmaskStat,"Lentry",j], pl = lowP, pu = highP, nfix = bpfK)
      Lexit.bpf <- bkfilter(mcData[[k]][ TmaskStat,"Lexit",j], pl = lowP, pu = highP, nfix = bpfK)
      netEntr.bpf <- bkfilter( mcData[[ k ]][ TmaskStat, "nent1", j ] - mcData[[ k ]][ TmaskStat, "next1", j ] +
                                 mcData[[ k ]][ TmaskStat, "nent2", j ] - mcData[[ k ]][ TmaskStat, "next2", j ],
                                pl = lowP, pu = highP, nfix = bpfK)
      entry.bpf <- bkfilter( mcData[[ k ]][ TmaskStat, "nent1", j ] + mcData[[ k ]][ TmaskStat, "nent2", j ],
                                pl = lowP, pu = highP, nfix = bpfK)

      # Augmented Dickey-Fuller tests for unit roots
      gdp.adf[[j]] <- adf.test(log0(mcData[[k]][ TmaskStat,"GDP",j]))
      gdp.bpf.adf[[j]] <- adf.test(gdp.bpf$cycle[ TmaskBpf, 1 ])
      cReal.adf[[j]] <- adf.test(log0(mcData[[k]][ TmaskStat,"Creal",j]))
      cReal.bpf.adf[[j]] <- adf.test(cReal.bpf$cycle[ TmaskBpf, 1 ])
      iR.adf[[j]] <- adf.test(log0(mcData[[k]][ TmaskStat,"Ir",j]))
      iR.bpf.adf[[j]] <- adf.test(iR.bpf$cycle[ TmaskBpf, 1 ])
      Am.adf[[j]] <- adf.test(log0(mcData[[k]][ TmaskStat,"Am",j]))
      Am.bpf.adf[[j]] <- adf.test(Am.bpf$cycle[ TmaskBpf, 1 ])
      rw.adf[[j]] <- adf.test(log0(mcData[[k]][ TmaskStat,"rw",j]))
      rw.bpf.adf[[j]] <- adf.test(rw.bpf$cycle[ TmaskBpf, 1 ])
      sT.adf[[j]] <- adf.test(mcData[[k]][ TmaskStat,"sTavg",j])
      sT.bpf.adf[[j]] <- adf.test(sT.bpf$cycle[ TmaskBpf, 1 ])
      tenure.adf[[j]] <- adf.test(mcData[[k]][ TmaskStat,"tenure",j])
      tenure.bpf.adf[[j]] <- adf.test(tenure.bpf$cycle[ TmaskBpf, 1 ])

      # Standard deviations of filtered series
      gdp.sd[j] <- sd(gdp.bpf$cycle[ TmaskBpf, 1 ])
      cReal.sd[j] <- sd(cReal.bpf$cycle[ TmaskBpf, 1 ])
      iR.sd[j] <- sd(iR.bpf$cycle[ TmaskBpf, 1 ])
      Am.sd[j] <- sd(Am.bpf$cycle[ TmaskBpf, 1 ])
      rw.sd[j] <- sd(rw.bpf$cycle[ TmaskBpf, 1 ])
      sT.sd[j] <- sd(sT.bpf$cycle[ TmaskBpf, 1 ])
      tenure.sd[j] <- sd(tenure.bpf$cycle[ TmaskBpf, 1 ])

      # Build the correlation structures
      gdp.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                           gdp.bpf$cycle[ TmaskBpf, 1 ],
                           lag.max = lags, plot = FALSE, na.action = na.pass )
      cReal.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                             cReal.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = FALSE, na.action = na.pass )
      iR.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                          iR.bpf$cycle[ TmaskBpf, 1 ],
                          lag.max = lags, plot = FALSE, na.action = na.pass )
      Am.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                          Am.bpf$cycle[ TmaskBpf, 1 ],
                          lag.max = lags, plot = FALSE, na.action = na.pass )
      rw.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                          rw.bpf$cycle[ TmaskBpf, 1 ],
                          lag.max = lags, plot = FALSE, na.action = na.pass )
      totDeb.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                              totDeb.bpf$cycle[ TmaskBpf, 1 ],
                              lag.max = lags, plot = FALSE, na.action = na.pass )
      liqSale.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                               liqSale.bpf$cycle[ TmaskBpf, 1 ],
                               lag.max = lags, plot = FALSE, na.action = na.pass )
      bankrup.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                               bankrup.bpf$cycle[ TmaskBpf, 1 ],
                               lag.max = lags, plot = FALSE, na.action = na.pass )
      EItot.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                             EItot.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = FALSE, na.action = na.pass )
      dNtot.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                             dNtot.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = FALSE, na.action = na.pass )
      Mutot.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                             Mutot.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = FALSE, na.action = na.pass )
      U.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                         U.bpf$cycle[ TmaskBpf, 1 ],
                         lag.max = lags, plot = FALSE, na.action = na.pass )
      V.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                         V.bpf$cycle[ TmaskBpf, 1 ],
                         lag.max = lags, plot = FALSE, na.action = na.pass )
      Lentry.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                              Lentry.bpf$cycle[ TmaskBpf, 1 ],
                              lag.max = lags, plot = FALSE, na.action = na.pass )
      Lexit.gdp[[j]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                             Lexit.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = FALSE, na.action = na.pass )
      netEntr.gdp[[ j ]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                                 netEntr.bpf$cycle[ TmaskBpf, 1 ],
                                 lag.max = lags, plot = FALSE, na.action = na.pass )
      entry.gdp[[ j ]] <- ccf( gdp.bpf$cycle[ TmaskBpf, 1 ],
                                  entry.bpf$cycle[ TmaskBpf, 1 ],
                                  lag.max = lags, plot = FALSE, na.action = na.pass )
    }

    # Applies t test to the mean lag results to test their significance (H0: lag < critCorr)
    for(i in 1 : (2 * lags + 1)){ #do for all lags
      if(i != lags + 1)  # don't try to compute autocorrelation at lag 0
        gdp.gdp.pval[i] <- t.test0(abs(unname(sapply(gdp.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      cReal.gdp.pval[i] <- t.test0(abs(unname(sapply(cReal.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      iR.gdp.pval[i] <- t.test0(abs(unname(sapply(iR.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Am.gdp.pval[i] <- t.test0(abs(unname(sapply(Am.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      rw.gdp.pval[i]<- t.test0(abs(unname(sapply(rw.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      totDeb.gdp.pval[i] <- t.test0(abs(unname(sapply(totDeb.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      liqSale.gdp.pval[i] <- t.test0(abs(unname(sapply(liqSale.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      bankrup.gdp.pval[i] <- t.test0(abs(unname(sapply(bankrup.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      EItot.gdp.pval[i] <- t.test0(abs(unname(sapply(EItot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      dNtot.gdp.pval[i] <- t.test0(abs(unname(sapply(dNtot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Mutot.gdp.pval[i] <- t.test0(abs(unname(sapply(Mutot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      U.gdp.pval[i] <- t.test0(abs(unname(sapply(U.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      V.gdp.pval[i] <- t.test0(abs(unname(sapply(V.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Lentry.gdp.pval[i] <- t.test0(abs(unname(sapply(Lentry.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Lexit.gdp.pval[i] <- t.test0(abs(unname(sapply(Lexit.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      netEntr.gdp.pval[i] <- t.test0( abs( unname( sapply( netEntr.gdp, `[[`, "acf" ) )[ i, ]),
                                       critCorr, CI )
      entry.gdp.pval[i] <- t.test0( abs( unname( sapply( entry.gdp, `[[`, "acf" ) )[ i, ]),
                                       critCorr, CI )
    }

    #
    # ---- Summary statistics table (averages, standard errors and p-values) ----
    #

    key.stats <- matrix(c(mean(gdp.growth), mean(cReal.growth), mean(iR.growth),
                          mean(Am.growth), mean(rw.growth), mean(sT.growth),
                          mean(tenure.growth),

                          sd(gdp.growth) / sqrt(nSize), sd(cReal.growth) / sqrt(nSize),
                          sd(iR.growth) / sqrt(nSize), sd(Am.growth) / sqrt(nSize),
                          sd(rw.growth)/ sqrt(nSize), sd(sT.growth)/ sqrt(nSize),
                          sd(tenure.growth)/ sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.adf, `[[`, "statistic"))),
                          mean(unname(sapply(rw.adf, `[[`, "statistic"))),
                          mean(unname(sapply(sT.adf, `[[`, "statistic"))),
                          mean(unname(sapply(tenure.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(rw.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(sT.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(tenure.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.adf, `[[`, "p.value"))),
                          mean(unname(sapply(rw.adf, `[[`, "p.value"))),
                          mean(unname(sapply(sT.adf, `[[`, "p.value"))),
                          mean(unname(sapply(tenure.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(rw.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(sT.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(tenure.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(rw.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(sT.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(tenure.bpf.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(rw.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(sT.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(tenure.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(rw.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(sT.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(tenure.bpf.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(rw.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(sT.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(tenure.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(gdp.sd), mean(cReal.sd), mean(iR.sd), mean(Am.sd),
                          mean(rw.sd), mean(sT.sd), mean(tenure.sd),

                          sd(gdp.sd) / sqrt(nSize), sd(cReal.sd) / sqrt(nSize),
                          sd(iR.sd) / sqrt(nSize), sd(Am.sd) / sqrt(nSize),
                          sd(rw.sd) / sqrt(nSize), sd(sT.sd) / sqrt(nSize),
                          sd(tenure.sd) / sqrt(nSize),

                          1, mean(cReal.sd) / mean(gdp.sd), mean(iR.sd) / mean(gdp.sd),
                          mean(Am.sd) / mean(gdp.sd), mean(rw.sd) / mean(gdp.sd),
                          mean(sT.sd) / mean(gdp.sd), mean(tenure.sd) / mean(gdp.sd) ),

                        ncol = 7, byrow = T)
    colnames( key.stats ) <- c( "GDP (output)", "Consumption", "Investment", "Product.",
                                "Real wage", "Ten. skills", "Tenure" )
    rownames( key.stats ) <- c( "avg. growth rate", " (s.e.)",
                                "ADF test (logs)", " (s.e.)", " (p-val.)", " (s.e.)",
                                "ADF test (bpf)", " (s.e.)", " (p-val.)", " (s.e.)",
                                " s.d. (bpf)", " (s.e.)",
                                " relative s.d. (GDP)" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ), cmar = 2, cex = 1.0 )
    title <- paste( "Key statistics and unit roots tests for cycles (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote(paste0( "( bpf: Baxter-King bandpass-filtered series, low = ", .(lowP),
                                            "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                            " / MC runs = ", .(nSize), " / period = ",
                                            .(warmUpStat), " - ", .(nTsteps), " )" ) ) ),
                       eval( bquote( paste0( "( ADF test H0: there are unit roots / non-stationary at ",
                                             .( (1 - CI) * 100),"% level", " )" ) ) ), sep ="\n" )
    title( main = title, sub = subTitle )

    #
    # ---- Correlation structure tables (lags, standard errors and p-values) ----
    #

    corr.struct.1 <- matrix(c(colMeans(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              gdp.gdp.pval,

                              colMeans(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              cReal.gdp.pval,

                              colMeans(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              iR.gdp.pval,

                              colMeans(t(unname(sapply(EItot.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(EItot.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              EItot.gdp.pval,

                              colMeans(t(unname(sapply(dNtot.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(dNtot.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              dNtot.gdp.pval,

                              colMeans(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              U.gdp.pval,

                              colMeans(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              Am.gdp.pval,

                              colMeans(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              Mutot.gdp.pval,

                              colMeans(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              totDeb.gdp.pval,

                              colMeans(t(unname(sapply(liqSale.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(liqSale.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              liqSale.gdp.pval,

                              colMeans(t(unname(sapply(bankrup.gdp, `[[`, "acf"))), na.rm = T),
                              colSds(t(unname(sapply(bankrup.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                              bankrup.gdp.pval ),

                            ncol = 2 * lags + 1, byrow = T)
    colnames( corr.struct.1 ) <- gdp.gdp[[1]]$lag
    rownames( corr.struct.1 ) <- c( "GDP (output)", " (s.e.)", " (p-val.)",
                                    "Consumption", " (s.e.)", " (p-val.)",
                                    "Investment", " (s.e.)", " (p-val.)",
                                    "Net investment", " (s.e.)", " (p-val.)",
                                    "Change in inventories", " (s.e.)", " (p-val.)",
                                    "Unemployment rate", " (s.e.)", " (p-val.)",
                                    "Productivity", " (s.e.)", " (p-val.)",
                                    "Mark-up (sector 2)", " (s.e.)", " (p-val.)",
                                    "Total firm debt", " (s.e.)", " (p-val.)",
                                    "Liquidity-to-sales ratio", " (s.e.)", " (p-val.)",
                                    "Bankruptcy rate", " (s.e.)", " (p-val.)" )

    corr.struct.2 <- matrix(c(colMeans(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            gdp.gdp.pval,

                            colMeans(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            cReal.gdp.pval,

                            colMeans(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            iR.gdp.pval,

                            colMeans(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Am.gdp.pval,

                            colMeans( t( unname( sapply( netEntr.gdp, `[[`, "acf"))), na.rm = T ),
                            colSds( t( unname( sapply( netEntr.gdp, `[[`, "acf"))), na.rm = T ) /
                              sqrt( nSize ),
                            netEntr.gdp.pval,

                            colMeans( t( unname( sapply( entry.gdp, `[[`, "acf"))), na.rm = T ),
                            colSds( t( unname( sapply( entry.gdp, `[[`, "acf"))), na.rm = T ) /
                              sqrt( nSize ),
                            entry.gdp.pval,

                            colMeans(t(unname(sapply(rw.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(rw.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            rw.gdp.pval,

                            colMeans(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            U.gdp.pval,

                            colMeans(t(unname(sapply(V.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(V.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            V.gdp.pval,

                            colMeans(t(unname(sapply(Lentry.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Lentry.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Lentry.gdp.pval,

                            colMeans(t(unname(sapply(Lexit.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Lexit.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Lexit.gdp.pval),

                            ncol = 2 * lags + 1, byrow = T)
    colnames( corr.struct.2 ) <- gdp.gdp[[1]]$lag
    rownames( corr.struct.2 ) <- c( "GDP (output)", " (s.e.)", " (p-val.)",
                                  "Consumption", " (s.e.)", " (p-val.)",
                                  "Investment", " (s.e.)", " (p-val.)",
                                  "Productivity", " (s.e.)", " (p-val.)",
                                  "Net entry", " (s.e.)", " (p-val.)",
                                  "Entry", " (s.e.)", " (p-val.)",
                                  "Wage", " (s.e.)", " (p-val.)",
                                  "Unemployment rate", " (s.e.)", " (p-val.)",
                                  "Vacancy rate", " (s.e.)", " (p-val.)",
                                  "Hiring rate", " (s.e.)", " (p-val.)",
                                  "Firing rate", " (s.e.)", " (p-val.)")

    title <- paste( "Correlation structure for GDP (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( non-rate/ratio series are Baxter-King bandpass-filtered, low = ",
                                             .(lowP), "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                             " / MC runs = ", .(nSize), " / period = ",
                                             .(warmUpStat), " - ", .(nTsteps), " )" ) ) ),
                       eval( bquote ( paste0( "( test H0: lag coefficient is not significant at ",
                                              .( (1 - CI) * 100),"% level", " )" ) ) ), sep ="\n" )

    textplot( formatC( corr.struct.1, digits = sDigits, format = "g" ), cmar = 1 )
    title( main = title, sub = subTitle )
    textplot( formatC( corr.struct.2, digits = sDigits, format = "g" ), cmar = 1 )
    title( main = title, sub = subTitle )

    # Write tables to the disk as CSV files for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_key_stats.csv") )
    write.csv( rbind( corr.struct.1, corr.struct.2 ), quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_corr_struct.csv") )
  }

  #
  # ---- Aggregated variables stationarity and ergodicity tests ----
  #

  # select data to plot
  for( k in 1 : nExp ){

    statErgo <- ergod.test.lsd( mcData[[ k ]][ TmaskStat, , ], signif = 1 - CI,
                                vars = statErgo.vars )

    # plot table
    textplot( statErgo, cmar = 2, rmar = 0.5, cex = 1.0 )
    title( main = paste( "Stationarity, i.i.d. and ergodicity tests (", legends[ k ], ")" ),
           sub = paste( "( average p-values for testing H0 and rate of rejection of H0 / MC runs =", nSize, "/ period =", warmUpStat, "-", nTsteps, ")\n ( ADF/PP H0: non-stationary, KPSS H0: stationary, BDS H0: i.i.d., KS/AD/WW H0: ergodic )\n( significance =",
                        1 - CI, ")" ) )

    # write to disk
    write.csv( statErgo, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_ergod_tests.csv" ) )
  }

  #
  # ---- GDP long-term recovery times table ----
  #

  rec.stats <- array( dim = c( 5, nSize, nExp ) )
  rec.stats.mc <- array( dim = c( 2 * dim( rec.stats )[ 1 ], nExp ) )
  rec.cases <- array( data = 0, dim = c( 2 , nExp ) )
  rec.starts <- rec.times <- array( list( ), dim = c( nSize, nExp ) )

  for( k in 1 : nExp ) {      # for each experiment
    for( j in 1 : nSize ) {   # for each MC case

      # calculate long-term ex post growth rate trend
      growthTrend <- hpfilter( mcData[[ k ]][ , "diff_GDP", j ], smoothing )$trend[ , 1 ]

      # Calculate recovery statistics for GDP to the pre-crisis trend
      recovery <- FALSE
      recStart <- recTime <- recDepth <- recCost <- vector( mode = "numeric" )
      preCrisisGDP <- gTrend <- timeCrisis <- depthCrisis <- costCrisis <- NA
      for( i in TmaskStat ) {
        if( recovery ) {                                              # in a recovery?
          preCrisisGDP <- preCrisisGDP + gTrend                       # update pre crisis trend
          if( log( mcData[[ k ]][ i, "GDP", j ] ) >= preCrisisGDP ) { # recovery is over?
            recovery <- FALSE
            if( i - timeCrisis > crisisLen ) { # record only crisis lasting longer than x periods
              recStart <- append( recStart, timeCrisis )
              recTime <- append( recTime, i - timeCrisis )
              recDepth <- append( recDepth, depthCrisis )
              recCost <- append( recCost, costCrisis )
            }
          } else {                                                    # recovery not over
            gap <- preCrisisGDP - log( mcData[[ k ]][ i, "GDP", j ] ) # update recovery statistics
            depthCrisis <- max( depthCrisis, gap )
            costCrisis <- costCrisis + gap
          }
        }
        if( ! recovery && mcData[[ k ]][ i, "diff_GDP", j ] < crisisTh && i > crisisPre ) {
          recovery <- TRUE
          timeCrisis <- i
          depthCrisis <- costCrisis <- 0
          preCrisisGDP <- log( mean( mcData[[ k ]][ ( i - crisisPre ) : ( i - 1 ), "GDP", j ] ) )
          gTrend <- mean( growthTrend[ ( i - crisisPre ) : ( i - 1 ) ], na.rm = TRUE )
          depthCrisis <- costCrisis <- preCrisisGDP - log( mcData[[ k ]][ i, "GDP", j ] )
        }
      }

      # prepare to consolidate MC results
      if( length( recTime ) > 0 ) {
        rec.stats[ , j, k ] <- c( length( recTime ), mean( recTime ), sd( recTime ),
                                  mean( recDepth ), mean( recCost ) )
        rec.times[[ j, k ]] <- recTime
        rec.starts[[ j, k ]] <- recStart

        # record case with more average costs crises
        rankCr <- mean( recCost )
        if( rankCr > rec.cases[ 2, k ] ) {
          rec.cases[ 1, k ] <- j
          rec.cases[ 2, k ] <- rankCr
        }

      } else {
        rec.stats[ , j, k ] <- c( rep( NA, dim( rec.stats )[ 1 ] ) )
        rec.times[[ j, k ]] <- NA
        rec.starts[[ j, k ]] <- NA
      }
    }

    # Calculate average recovery statistics for the experiment
    for( i in 1 : ( dim( rec.stats )[ 1 ] ) ) {
      rec.stats.mc[ 2 * i - 1, k ] <- mean( rec.stats[ i, , k ], na.rm = TRUE )
      rec.stats.mc[ 2 * i, k ] <- sd( rec.stats[ i, , k ], na.rm = TRUE ) / sqrt( nSize )
    }
  }

  recovery <- matrix( c( rec.stats.mc[ 1, 1 ], rec.stats.mc[ 2, 1 ],
                         rec.stats.mc[ 3, 1 ], rec.stats.mc[ 4, 1 ],
                         rec.stats.mc[ 5, 1 ], rec.stats.mc[ 6, 1 ],
                         rec.stats.mc[ 7, 1 ], rec.stats.mc[ 8, 1 ],
                         rec.stats.mc[ 9, 1 ], rec.stats.mc[ 10, 1 ] ) )
  recovery.labels <- legends[ 1 ]

  if( nExp > 1 ){
    # Create 2D table
    for( k in 2 : nExp ) {
      recovery <- cbind( recovery, c( rec.stats.mc[ 1, k ], rec.stats.mc[ 2, k ],
                                      rec.stats.mc[ 3, k ], rec.stats.mc[ 4, k ],
                                      rec.stats.mc[ 5, k ], rec.stats.mc[ 6, k ],
                                      rec.stats.mc[ 7, k ], rec.stats.mc[ 8, k ],
                                      rec.stats.mc[ 9, k ], rec.stats.mc[ 10, k ]) )
      recovery.labels <- append( recovery.labels, legends[ k ] )
    }
  }

  colnames( recovery ) <- recovery.labels
  rownames( recovery ) <- c( "Avg. number of crisis", "(s.e.)", "Avg. recovery periods",
                             "(s.e.)", "Std. dev. rec. periods", "(s.e.)",
                             "Avg. crisis peak", "(s.e.)", "Avg. crisis loss", "(s.e.)" )

  textplot( formatC( recovery, digits = sDigits, format = "g" ), cmar = 1 )
  title <- paste( "GDP long-term trend recovery after crisis ( all experiments )" )
  subTitle <- paste( "( MC standard error in parentheses / MC runs =",
                     nSize, "/ period =", warmUpStat, "-", nTsteps, ")\n",
                     "( crisis definition: GDP contraction larger than", abs( crisisTh ) * 100,
                     "%, for more than", crisisLen, "periods )\n",
                     "( pre-crisis trend estimated using an HP filter with smoothing parameter =",
                     smoothing, "averaged for", crisisPre, "periods )" )
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( recovery, quote = FALSE,
             paste0( folder, "/", outDir, "/", repName, "", k, "_GDP_recovery.csv" ) )

  #
  # ---- GDP recovery sample run plot ----
  #

  for( k in 1 : nExp ) {                                # for each experiment
    if( crisisRun == 0 )
      j <- rec.cases[ 1, k ]                            # auto-selected MC run
    else
      j <- crisisRun                                    # or use the user's selected

    if( j == 0 )                                        # no crisis?
      j <- 1                                            # pick first

    plot_recovery( mcData[[ k ]][ , "GDP", j ], mcData[[ k ]][ , "diff_GDP", j ],
                   mask = TmaskStat, warm = warmUpPlot, mrk = transMk,
                   strt = rec.starts[[ j, k ]], dur = rec.times[[ j, k ]],
                   per = crisisPre, xlab = "Time", ylab = "Log GDP",
                   tit = paste( "GDP long-term trend recovery after crisis sample (", legends[ k ], ")" ),
                   subtit = paste( "( dashed line: pre-crisis trend / gray boxes: trend recovey period / MC case =",
                                   j, "/ period =", warmUpStat, "-", nTsteps, ")" ) )
  }

  #
  # ======= COMPARISON OF EXPERIMENTS =======
  #

  cat( "\nRunning experiments comparison...\n")

  numStats <- 99
  statsTb <- array( dim = c( numStats, 4, nExp ) )
  statsBp <- array( dim = c( numStats, 5, nExp ) )
  n <- array( dim = c( numStats, nExp ) )
  conf <- array( dim = c( numStats, 2, nExp ) )
  out <- array( list( ), dim = c( numStats, nExp ) )
  names <- units <- list( )

  # ---- Collect the data for each experiment ----

  for( k in 1 : nExp ) {
    stat <- 0
    temp <- matrix(nrow = TmaxStat, ncol = nSize)

    stat <- stat + 1
    names[[ stat ]] <- "GDP growth"
    units[[ stat ]] <- "Average GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        }else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                       log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-1
    temp[is.infinite(temp)] <- sign(temp[is.infinite(temp)])
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Volatility of GDP growth"
    units[[ stat ]] <- "Standard deviation of GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        } else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                       log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-1
    temp[is.infinite(temp)] <- sign(temp[is.infinite(temp)])
    x <- colSds( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Likelihood of GDP crises"
    units[[ stat ]] <- "Likelihood (probability) of GDP crises"
    # Mark crises periods (= 1) when GDP growth is less than -3%
    for(j in 1 : nSize){
      for(i in TmaskStat){
        if(i == 1){
          temp[i - warmUpStat,j] <- 0
        }
        else{
          if(log0(mcData[[k]][i,"GDP",j]) -
             log0(mcData[[k]][i - 1,"GDP",j]) < -0.03){
            temp[i - warmUpStat,j] <- 1
          }
          else{
            temp[i - warmUpStat,j] <- 0
          }
        }
      }
    }
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Recovery from GDP crises"
    units[[ stat ]] <- "Average GDP crises recovery period"
    x <- na.remove( rec.stats[ 2, , k ] )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Losses from GDP crises"
    units[[ stat ]] <- "Average GDP losses during crises recovery"
    x <- na.remove( rec.stats[ 5, , k ] )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Inflation"
    units[[ stat ]] <- "Consumer prices index average growth rate"
    temp <- mcData[[k]][ TmaskStat, "diff_cpi", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Tax"
    units[[ stat ]] <- "Government tax income over GDP"
    temp <- mcData[[k]][ TmaskStat, "Tax", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Government total expenditure"
    units[[ stat ]] <- "Total government expenditure over GDP"
    temp <- mcData[[k]][ TmaskStat, "G", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Government training expenditure"
    units[[ stat ]] <- "Government training expenditure over GDP"
    temp <- mcData[[k]][ TmaskStat, "Gtrain", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Government deficit"
    units[[ stat ]] <- "Government deficit over GDP"
    temp <- mcData[[k]][ TmaskStat, "Def", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Government debt"
    units[[ stat ]] <- "Government debt over GDP"
    temp <- mcData[[k]][ TmaskStat, "Deb", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Credit supply"
    units[[ stat ]] <- "Total banks credit supply over GDP"
    temp <- mcData[[k]][ TmaskStat, "TC", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Loans"
    units[[ stat ]] <- "Total banks loans over GDP"
    temp <- mcData[[k]][ TmaskStat, "Loans", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Bad debt"
    units[[ stat ]] <- "Total banks bad debt over GDP"
    temp <- mcData[[k]][ TmaskStat, "BadDeb", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Financial fragility"
    units[[ stat ]] <- "Accumulated banks bad debt over assets"
    temp <- mcData[[k]][ TmaskStat, "Bda", ] / mcData[[k]][ TmaskStat, "GDP", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Capacity utilization"
    units[[ stat ]] <- "Average capacity utilization rate in sector 2"
    temp <- mcData[[k]][ TmaskStat, "Qu2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Full employment frequency"
    units[[ stat ]] <- "Frequency (probability) of full employment"
    # Format full employment MC series (1 = full employment, 0 = otherwise)
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(mcData[[k]][i,"U",j] == 0) {
          temp[i - warmUpStat,j] <- 1
        } else
          temp[i - warmUpStat,j] <- 0
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Unemployment"
    units[[ stat ]] <- "Average unemployment rate"
    temp <- mcData[[k]][ TmaskStat, "U", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Unemployment excluding discouraged workers"
    units[[ stat ]] <- "Average unemployment rate"
    temp <- mcData[[k]][ TmaskStat, "Ue", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Vacancy"
    units[[ stat ]] <- "Average net vacancy rate"
    temp <- mcData[[k]][ TmaskStat, "V", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Entry rate of labor"
    units[[ stat ]] <- "Hires over total labor force"
    temp <- mcData[[k]][ TmaskStat, "Lentry", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Workers tenure"
    units[[ stat ]] <- "Average employment time in same firm (periods)"
    temp <- mcData[[k]][ TmaskStat, "tenure", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Workers tenure skills"
    units[[ stat ]] <- "Average workers skills level"
    temp <- mcData[[k]][ TmaskStat, "sTavg", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Workers vintage skills"
    units[[ stat ]] <- "Average workers skills level"
    temp <- mcData[[k]][ TmaskStat, "sVavg", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Wages spread"
    units[[ stat ]] <- "Standard deviation wage (logs)"
    temp <- mcData[[k]][ TmaskStat, "wSD", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Bonus to wage ratio"
    units[[ stat ]] <- "Average bonuses over wages in sector 2"
    temp <- mcData[[k]][ TmaskStat, "B2", ] / mcData[[k]][ TmaskStat, "W2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Income concentration"
    units[[ stat ]] <- "Workers' income Gini index"
    temp <- mcData[[k]][ TmaskStat, "wGini", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Productivity growth"
    units[[ stat ]] <- "Average productivity growth rate"
    # Calculates periodic productivity growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        } else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"Am",j]) -
                                       log0(mcData[[k]][i - 1,"Am",j]))
    # Remove +/-infinite values and replace by +/-1
    temp[is.infinite(temp)] <- sign(temp[is.infinite(temp)])
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Innovation"
    units[[ stat ]] <- "Innovating firms share in sector 1"
    temp <- mcData[[k]][ TmaskStat, "Inntot2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Imitation"
    units[[ stat ]] <- "Imitating firms share in sector 1"
    temp <- mcData[[k]][ TmaskStat, "Immtot2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Market concentration"
    units[[ stat ]] <- "Stadardized Herfindahl-Hirschman index in sector 2"
    temp <- mcData[[k]][ TmaskStat, "H2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Mark-ups"
    units[[ stat ]] <- "Weighted average mark-up in sector 2"
    temp <- mcData[[k]][ TmaskStat, "Mutot", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out

    stat <- stat + 1
    names[[ stat ]] <- "Net entry of firms"
    units[[ stat ]] <- "Net entries in both markets"
    temp <- mcData[[k]][ TmaskStat, "nent1", ] - mcData[[k]][ TmaskStat, "next1", ] +
      mcData[[k]][ TmaskStat, "nent2", ] - mcData[[k]][ TmaskStat, "next2", ]
    temp[ ! is.finite( temp ) ] <- NA
    x <- colMeans( temp, na.rm = TRUE )
    bPlotStats <- boxplot.stats( x, coef = bPlotCoef )
    statsTb[ stat, , k ] <- c( mean( x ), sd( x ), min( x ), max( x ) )
    statsBp[ stat, , k ] <- bPlotStats$stats
    n[ stat, k ] <- bPlotStats$n
    conf[ stat, , k ] <- bPlotStats$conf
    out[[ stat, k ]] <- bPlotStats$out
  }

  # remove unused stats space
  numStats <- stat
  stat <- stat + 1
  statsTb <- statsTb[ - ( stat : 99 ), , ]
  statsBp <- statsBp[ - ( stat : 99 ), , ]
  n <- n[ - ( stat : 99 ), ]
  conf <- conf[ - ( stat : 99 ), , ]
  out <- out[ - ( stat : 99 ), ]
  rm( temp, x )


  # ---- Build experiments statistics table and performance comparison chart ----

  table.stats <- statsTb[ , , 1 ]
  table.names <- c( "Avg[1]", "SD[1]", "Min[1]", "Max[1]" )
  perf.comp <- statsTb[ , 1, 1 ]
  perf.names <- c( "Baseline[1]" )

  # Print whisker plots for each statistics

  for( stat in 1 : numStats ) {

    # find max/mins for all experiments
    LowLim <- Inf
    upLim <- -Inf
    for( k in 1 : nExp ) {
      if( conf[ stat, 1, k ] < LowLim )
        lowLim <- conf[ stat, 1, k ]
      if( conf[ stat, 2, k ] > upLim )
        upLim <- conf[ stat, 2, k ]
    }
    upLim <- upLim + ( upLim - lowLim )
    lowLim <- lowLim - ( upLim - lowLim )

    # build the outliers vectors
    outVal <- outGrp <- vector( "numeric" )
    for( k in 1 : nExp ) {
      if( length( out[[ stat, k ]] ) == 0 )
        next
      outliers <- vector( "numeric" )
      for( i in 1 : length( out[[ stat, k ]] ) ) {
        if( out[[ stat, k ]][ i ] < upLim &&
            out[[ stat, k ]][ i ] > lowLim )
          outliers <- append( outliers, out[[ stat, k ]][ i ] )
      }
      if( length( outliers ) > 0 ) {
        outVal <- append( outVal, outliers )
        outGrp <- append( outGrp, rep( k, length( outliers ) ) )
      }
    }

    listBp <- list( stats = statsBp[ stat, , ], n = n[ stat, ], conf = conf[ stat, , ],
                    out = outVal, group = outGrp, names = legends )
    title <- names[[ stat ]]
    subTitle <- as.expression(bquote(paste( "( bar: median / box: 2nd-3rd quartile / whiskers: max-min / points: outliers / MC runs = ",
                                            .(nSize), " / period = ", .(warmUpStat), " - ", .(nTsteps), " )" ) ) )
    tryCatch( bxp( listBp, range = bPlotCoef, notch = bPlotNotc, main = title,
                   sub = subTitle, ylab = units[[ stat ]] ),
              error = function( e ) {
                warning( "In boxplot (bxp): problem while plotting: ", title, "\n\n" )
                textplot( paste( "Plot for <", title, "> failed." ) )
              } )
  }

  if( nExp > 1 ){

    # Create 2D stats table and performance comparison table

    for(k in 2 : nExp){

      # Stats table
      table.stats <- cbind( table.stats, statsTb[ , , k ] )
      table.names <- cbind( table.names, c( paste0( "Avg[", k, "]" ),
                                            paste0( "SD[", k, "]" ),
                                            paste0( "Min[", k, "]" ),
                                            paste0( "Max[", k, "]" ) ) )

      # Performance comparison table
      perf.comp <- cbind( perf.comp, statsTb[ , 1, k ] / statsTb[ , 1, 1 ] )
      t <- ( statsTb[ , 1, k ] - statsTb[ , 1, 1 ] ) /
        sqrt( ( statsTb[ , 2, k ] ^ 2 + statsTb[ , 2, 1 ] ^ 2 ) / nSize )
      df <- floor( ( ( statsTb[ , 2, k ] ^ 2 + statsTb[ , 2, 1 ] ^ 2 ) / nSize ) ^ 2 /
                     ( ( 1 / ( nSize - 1 ) ) * ( ( statsTb[ , 2, k ] ^ 2 / nSize ) ^ 2 +
                                                   ( statsTb[ , 2, 1 ] ^ 2 / nSize ) ^ 2 ) ) )
      pval <- 2 * pt( - abs ( t ), df )
      perf.comp <- cbind( perf.comp, pval )
      perf.names <- cbind( perf.names, t( c( paste0( "Ratio[", k, "]" ),
                                             paste0( "p-val[", k, "]" ) ) ) )
    }
  }

  # Print experiments table
  colnames( table.stats ) <- table.names
  rownames( table.stats ) <- names

  textplot( formatC( table.stats, digits = sDigits, format = "g" ), cmar = 1 )
  title <- paste( "Monte Carlo descriptive statistics ( all experiments )" )
  subTitle <- paste( "( numbers in brackets indicate the experiment number / MC runs =",
                     nSize, "/ period =", warmUpStat, "-", nTsteps, ")" )
  title( main = title, sub = subTitle )
  mtext( legendList, side = 1, line = -2, outer = TRUE )

  # Write table to the disk as CSV files for Excel
  write.csv( table.stats, quote = FALSE,
             paste0( folder, "/", outDir, "/", repName, "", k, "_exps_stats.csv") )

  if( nExp > 1 ) {

    # Experiments performance comparison table

    colnames( perf.comp ) <- perf.names
    rownames( perf.comp ) <- names

    textplot( formatC( perf.comp, digits = sDigits, format = "g" ), cmar = 1 )
    title <- paste( "Performance comparison ( all experiments )" )
    subTitle <- paste( "( numbers in brackets indicate the experiment number / H0: no difference with baseline / MC runs =",
                       nSize, "/ period =", warmUpStat, "-", nTsteps, ")" )
    title( main = title, sub = subTitle )
    mtext( legendList, side = 1, line = -2, outer = TRUE )

    # Write table to the disk as CSV files for Excel
    write.csv( perf.comp, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_perf_comp.csv") )
  }

  #
  # ---- Produce crisis recoveries report ----
  #

  if( crisesPlt ) {

    cat( "\nGenerating crises report...\n")

    # Close main plot file
    dev.off()

    # Select type of output
    if( raster ){
      # Open PNG (bitmap) files for output
      png( paste0( folder, "/", outDir, "/", repName, "_crisis_%d.png" ),
           width = plotW, height = plotH, units = "in", res = res )

    } else {
      # Open PDF plot file for output
      pdf(paste0( folder, "/", outDir, "/", repName, "_crisis.pdf" ),
          width = plotW, height = plotH )
      par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
    }

    # Plot all GDP recovery runs

    for( k in 1 : nExp )                                  # for each experiment
      for( j in 1 : nSize )                               # for each MC case
        plot_recovery( mcData[[ k ]][ , "GDP", j ], mcData[[ k ]][ , "diff_GDP", j ],
                       mask = TmaskStat, warm = warmUpPlot, mrk = transMk,
                       strt = rec.starts[[ j, k ]], dur = rec.times[[ j, k ]],
                       per = crisisPre, xlab = "Time", ylab = "Log GDP",
                       tit = paste( "GDP long-term trend recovery after crisis sample (", legends[ k ], ")" ),
                       subtit = paste( "( dashed line: pre-crisis trend / gray boxes: trend recovey period / MC case =",
                                       j, "/ period =", warmUpStat, "-", nTsteps, ")" ) )
  }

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
