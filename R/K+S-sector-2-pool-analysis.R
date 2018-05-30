#******************************************************************
#
# --------------- K+S sector 2 pool analysis --------------------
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

# Firm-level variables to use
firmVar <- c( "_A2", "_size2", "_growth2", "_rwAvg2", "_sAvg2", "_postChg2" )
addFirmVar <- c( "normO2", "lnormO2", "lnormO2match", "lnormO2matchLag", "normA2",
                 "normRW2", "normSK2", "normO2grow", "lnormO2grow", "normA2grow",
                 "normRW2grow", "normSK2grow", "normApreChg2", "normApostChg2",
                 "normRWpreChg2", "normRWpostChg2" )
sector <- "( Consumption-goods sector )"

# Temporary data file suffix
datFilSfx <- "_firm2_pool.Rdata"


# ==== Log start mark ====

cat( "\nK+S sector 2 analysis - FIRM LEVEL (pool)\n=========================================\n" )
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
if( length ( args ) > 2 ){  # third parameter has to be the number of experiments
  nExp <- as.integer( args [3] )
}
if( length ( args ) > 3 ){  # fourth parameter has to be the initial time period ( 0 is all )
  iniDrop <- as.integer( args [4] )
}
if( length ( args ) > 4 ){  # fifth parameter has to be the end time period ( 0 is all )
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
cat( " Re-use data files =", savDat, "\n\n" )


# ==== Process LSD result files ====

# Package with LSD interface functions
library( LSDinterface, verbose = FALSE, quietly = TRUE )
library( parallel, verbose = FALSE, quietly = TRUE )
library( abind, verbose = FALSE, quietly = TRUE )

# remove warnings for saved data
# !diagnostics suppress = lsdCores, pool, nSize, nTsteps, nFirms

# ---- Read data files ----

# Function to read one experiment data (to be parallelized)
readExp <- function( exper ) {
  if( nExp > 1 ) {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, exper, "_[0-9]+.res"),
                          full.names = TRUE )
  } else {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res"),
                          full.names = TRUE )
  }

  if( length( myFiles ) < 1 )
    stop( "Data files not found. Check 'folder', 'baseName' and 'nExp' parameters." )

  cat( "\nData files: ", myFiles, "\n" )

  # Read data from text files and format it as 4D array with labels
  mc <- read.4d.lsd( myFiles, col.names = firmVar, skip = iniDrop,
                     nrows= nKeep, nnodes = lsdCores )

  # Get dimensions information
  nTsteps <- dim( mc )[ 1 ]              # number of time steps
  origNvar <- dim( mc )[ 2 ]             # number of variables (original)
  nFirms <- dim( mc )[ 3 ]               # number of firms (instances)
  nSize  <- dim( mc )[ 4 ]               # Monte Carlo sample size

  # Add new variables names (not in LSD files)
  nFirmVarNew <- length( addFirmVar )   # number of new variables to add
  newFirmVar <- append( name.nice.lsd( firmVar ), addFirmVar ) # new label set
  nVar <- length( newFirmVar )          # number of variables (firm-level)

  cat( "\nData details:\n" )
  cat( " Number of MC cases =", nSize, "\n" )
  cat( " Number of original variables =", origNvar, "\n" )
  cat( " Number of total variables =", nVar, "\n" )
  cat( " Number of firms =", nFirms, "\n" )
  cat( " Number of periods =", nTsteps, "\n" )

  nTsteps <- nTsteps - iniDrop
  if( nKeep > 0 )
    nTsteps <- min( nKeep, nTsteps )
  else
    nKeep <- nTsteps

  cat( " Number of used periods =", nTsteps, "\n\n" )

  cat( "Organizing and saving formatted data...\n" )

  # ------ Add new variables to data set ------

  # Increase array size to allow for new variables
  mc <- abind( mc, array( as.numeric( NA ),
                          dim = c( nTsteps, nFirmVarNew,
                                   nFirms, nSize ) ),
               along = 2, use.first.dimnames = TRUE )
  dimnames( mc )[[ 2 ]] <- newFirmVar

  # Compute values for new variables, preventing infinite values
  for( m in 1 : nSize )                 # for all MC samples (files)
    for( i in 1 : nTsteps ){            # all time steps
      # clean size vector
      size2 <- as.vector( mc[ i, "size2", , m ] )
      size2 <- size2[ is.finite( size2 ) ]
      size2 <- size2[ size2 >= 1 ]
      mean.size2 <- mean( size2, na.rm = TRUE )
      mean.lsize2 <- mean( log( size2 ), na.rm = TRUE )

      A2 <- as.vector( mc[ i, "A2", , m ] )
      A2 <- A2[ is.finite( A2 ) ]
      A2 <- A2[ A2 >= 1 ]
      mean.A2 <- mean( A2, na.rm = TRUE )

      rwAvg2 <- as.vector( mc[ i, "rwAvg2", , m ] )
      rwAvg2 <- rwAvg2[ is.finite( rwAvg2 ) ]
      rwAvg2 <- rwAvg2[ rwAvg2 > 0 ]
      mean.rwAvg2 <- mean( rwAvg2, na.rm = TRUE )

      sAvg2 <- as.vector( mc[ i, "sAvg2", , m ] )
      sAvg2 <- sAvg2[ is.finite( sAvg2 ) ]
      sAvg2 <- sAvg2[ sAvg2 > 0 ]
      mean.sAvg2 <- mean( sAvg2, na.rm = TRUE )

      if( ! is.finite( mean.size2 ) ) mean.size2 <- 0
      if( ! is.finite( mean.lsize2 ) ) mean.lsize2 <- 0
      if( ! is.finite( mean.A2 ) ) mean.A2 <- 0
      if( ! is.finite( mean.rwAvg2 ) ) mean.rwAvg2 <- 0
      if( ! is.finite( mean.sAvg2 ) ) mean.sAvg2 <- 0

      for( j in 1 : nFirms ){            # and all firms (instances)

        # Take care of entrants' first period and other data problems to avoid artifacts
        if( is.na( mc[ i, "size2", j, m ] ) || mc[ i, "size2", j, m ] < 1 ||
            is.na( mc[ i, "A2", j, m ] ) || mc[ i, "A2", j, m ] < 1 ||
            is.na( mc[ i, "rwAvg2", j, m ] ) || mc[ i, "rwAvg2", j, m ] <= 0 ||
            is.na( mc[ i, "sAvg2", j, m ] ) || mc[ i, "sAvg2", j, m ] <= 0 ||
            is.na( mc[ i, "postChg2", j, m ] ) || is.na( mc[ i, "postChg2", j, m ] ) ) {
          mc[ i, , j, m ] <- rep( NA, nVar )
          next
        }

        # Normalization of key variables using the period average size
        if( mean.size2 != 0 )
          mc[ i, "normO2", j, m ] <- mc[ i, "size2", j, m ] / mean.size2
        if( mean.lsize2 != 0 )
          mc[ i, "lnormO2", j, m ] <- log( mc[ i, "size2", j, m ] ) - mean.lsize2
        if( mean.A2 != 0 ) {
          mc[ i, "normA2", j, m ] <- mc[ i, "A2", j, m ] / mean.A2
          # handle separate firms groups
          if( ! is.na( mc[ i, "postChg2", j, m ] ) )
            if( mc[ i, "postChg2", j, m ] == 0 )
              mc[ i, "normApreChg2", j, m ] = mc[ i, "normA2", j, m ]
            else
              mc[ i, "normApostChg2", j, m ] = mc[ i, "normA2", j, m ]
        }
        if( mean.rwAvg2 != 0 ) {
          mc[ i, "normRW2", j, m ] <- mc[ i, "rwAvg2", j, m ] / mean.rwAvg2
          # handle separate firms groups
          if( ! is.na( mc[ i, "postChg2", j, m ] ) )
            if( mc[ i, "postChg2", j, m ] == 0 )
              mc[ i, "normRWpreChg2", j, m ] = mc[ i, "normRW2", j, m ]
            else
              mc[ i, "normRWpostChg2", j, m ] = mc[ i, "normRW2", j, m ]
         }
        if( mean.sAvg2 != 0 )
          mc[ i, "normSK2", j, m ] <- mc[ i, "sAvg2", j, m ] / mean.sAvg2

        # Growth rates and deltas are calculated only from 2nd period and for non-entrant firms
        if( i > 1 ) {
          if( is.finite( mc[ i - 1, "size2", j, m ] ) ) {

            # Size, normalized sales and productivity growth
            mc[ i, "normO2grow", j, m ] <- log( mc[ i, "normO2", j, m ] ) -
                                                log( mc[ i - 1, "normO2", j, m ] )
            mc[ i, "normA2grow", j, m ] <- log( mc[ i, "normA2", j, m ] ) -
                                                log( mc[ i - 1, "normA2", j, m ] )
            mc[ i, "normRW2grow", j, m ] <- log( mc[ i, "normRW2", j, m ] ) -
                                                 log( mc[ i - 1, "normRW2", j, m ] )
            mc[ i, "normSK2grow", j, m ] <- log( mc[ i, "normSK2", j, m ] ) -
                                                 log( mc[ i - 1, "normSK2", j, m ] )

            if( ! is.finite( mc[ i, "normO2grow", j, m ] ) )
              mc[ i, "normO2grow", j, m ] <- NA
            if( ! is.finite( mc[ i, "normA2grow", j, m ] ) )
              mc[ i, "normA2grow", j, m ] <- NA
            if( ! is.finite( mc[ i, "normRW2grow", j, m ] ) )
              mc[ i, "normRW2grow", j, m ] <- NA
            if( ! is.finite( mc[ i, "normSK2grow", j, m ] ) )
              mc[ i, "normSK2grow", j, m ] <- NA
          }

          if( is.finite( mc[ i, "lnormO2", j, m ] ) &&
              is.finite( mc[ i - 1, "lnormO2", j, m ] ) ) {

            mc[ i, "lnormO2match", j, m ] <- mc[ i, "lnormO2", j, m ]
            mc[ i, "lnormO2matchLag", j, m ] <- mc[ i - 1, "lnormO2", j, m ]
            mc[ i, "lnormO2grow", j, m ] <- mc[ i, "lnormO2", j, m ] -
                                                 mc[ i - 1, "lnormO2", j, m ]

            if( ! is.finite( mc[ i, "lnormO2grow", j, m ] ) ) {
              mc[ i, "lnormO2grow", j, m ] <- NA
              mc[ i, "lnormO2match", j, m ] <- NA
              mc[ i, "lnormO2matchLag", j, m ] <- NA
            }
          }
        }
      }
    }

  # ---- Reorganize and save data ----

  # Create "flatter" 3D arrray, appending firms from different MC runs in sequence
  pool <- array( as.numeric( NA ), dim = c( nTsteps, nVar, nFirms * nSize ),
                 dimnames = list( c( ( iniDrop + 1 ) : ( iniDrop + nTsteps ) ),
                                  newFirmVar, c( 1 : ( nFirms * nSize ) ) ) )
  l <- rep( 1, nVar )                   # absolute variable instance (firm) counter

  for( m in 1 : nSize )                 # MC sample
    for( j in 1 : nVar )                # for all variables
      for( i in 1 : nFirms ){           # for all firms
        pool[ , j, l[ j ]] <- mc[ , j, i, m ]
        l[ j ] <- l[ j ] + 1
      }

  rm( mc )

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( pool, rows = 3, cols = 2 )

  # Insert a firm number column
  firm <- as.integer( rownames( stats$avg ) )
  A <- as.data.frame( cbind( firm, stats$avg ) )
  S <- as.data.frame( cbind( firm, stats$sd ) )
  M <- as.data.frame( cbind( firm, stats$max ) )
  m <- as.data.frame( cbind( firm, stats$min ) )

  # Write to the disk as (European) CSV files for Excel
  write.csv( A, paste0( folder, "/", baseName, exper, "_firm2_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, exper, "_firm2_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, exper, "_firm2_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, exper, "_firm2_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, exper, datFilSfx )
  save( pool, nTsteps, nKeep, nVar, nSize, nFirms, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, i, datFilSfx )
    if( ! file.exists( tmpFiles[[ i ]] ) )
      noDat <- TRUE
    else {
      myFiles <- list.files( path = folder, pattern = paste0( baseName, i, "_[0-9]+.res" ),
                             full.names = TRUE )
      # if any .res file is newer, redo everything
      if( length( myFiles ) > 0 &&
          max( file.mtime( myFiles ) ) > file.mtime( tmpFiles[[ i ]] ) ) {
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
  clusterExport( cl, c( "nExp", "folder", "baseName", "firmVar", "addFirmVar",
                        "iniDrop", "nKeep", "datFilSfx", "lsdCores" ) )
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

invisible( gc( verbose = FALSE ) )


#******************************************************************
#
# --------------------- Plot statistics -------------------------
#
#******************************************************************

# ====== User parameters ======

CI     <- 0.95      # desired confidence interval
nBins  <- 15        # number of bins to use in histograms
outLim <- 0.10      # outlier percentile (0=don't remove outliers)
warmUp <- 300       # number of "warm-up" time steps
nTstat <- -1        # last period to consider for statistics (-1=all)
limOutl<- 0.10      # quantile extreme limits (0=none)

repName <- ""       # report files base name (if "" same baseName)
sDigits <- 4        # significant digits in tables
plotRows <- 1       # number of plots per row in a page
plotCols <- 1  	    # number of plots per column in a page
plotW <- 12         # plot window width
plotH <- 8          # plot window height
raster <- FALSE     # raster or vector plots
res <- 600          # resolution of raster mode (in dpi)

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

library( np, verbose = FALSE, quietly = TRUE )
if( ! exists( "plot_norm", mode = "function" ) )      # already loaded?
  source( "K+S-support-functions.R" )

# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, adf.test, colSds
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, plot_lin
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, size_bins
# !diagnostics suppress = remove_outliers_table, all.NA, textplot

# ====== Support stuff ======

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

# load data from first experiment
load( tmpFiles[[ 1 ]] )

# Number of periods to show in graphics and use in statistics
if( nTstat < 1 || nTstat > nTsteps || nTstat <= warmUp )
  nTstat <- nTsteps
TmaskStat <- ( warmUp + 1 ) : nTstat


# ====== Main code ======

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # create a daily output directory
  outDir <- format( Sys.time(), "%Y-%m-%d" )
  if( ! dir.exists( paste0( folder, "/", outDir ) ) )
    dir.create( paste0( folder, "/", outDir ) )

  cat( paste( "\nSaving results and data to:", paste0( folder, "/", outDir ), "\n" ) )

  #
  # ====== Do pooled analysis ======
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_firm2_pool_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", outDir, "/", repName, "_firm2_pool.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating pooled reports...\n")

  # find the maximum useful number of cores ( <= num. cores )
  if( cores == 0 )
    cores <- detectCores( )
  cores <- min( cores, detectCores( ) )
  if ( is.na( cores ) )
    cores <- 1
  i <- 1
  nStats <- 10
  while( ceiling( nStats / i ) > cores )
    i <- i + 1
  nCores <- ceiling( nStats / i )
  if( cores == 1 )
    nCores <- 1

  # initiate cluster for parallel loading
  cl <- makeCluster( min( nStats, nCores ) )
  invisible( clusterEvalQ( cl, source( "K+S-support-functions.R" ) ) )

  szData <- oData <- Adata <- AprData <- ApoData <- wData <-
    wPrData <- wPoData <- sData <- gData <- ngData <- ngAdata <- nwgData <-
    nsgData <- exData <- svData <- bins <- list( )

  # run over all experiments individually
  for( k in 1 : nExp ){

    # load pooled data from temporary files (first already loaded)
    if( k > 1 )
      load( tmpFiles[[ k ]] )

    #
    # ------ Create data & statistics vectors ------
    #

    szData[[ k ]] <- as.vector( pool[ TmaskStat, "size2", ] )
    oData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normO2", ] ) )
    Adata[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normA2", ] ) )
    AprData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normApreChg2", ] ) )
    ApoData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normApostChg2", ] ) )
    wData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normRW2", ] ) )
    wPrData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normRWpreChg2", ] ) )
    wPoData[[ k ]] <- as.vector( logNA( pool[ TmaskStat, "normRWpostChg2", ] ) )
    sData[[ k ]] <- as.vector( logNA( pool[ TmaskStat,"normSK2", ] ) )
    gData[[ k ]] <- as.vector( pool[ TmaskStat, "growth2", ] )
    ngData[[ k ]] <- as.vector( pool[ TmaskStat, "normO2grow", ] )
    ngAdata[[ k ]] <- as.vector( pool[ TmaskStat, "normA2grow", ] )
    nwgData[[ k ]] <- as.vector( pool[ TmaskStat, "normRW2grow", ] )
    nsgData[[ k ]] <- as.vector( pool[ TmaskStat, "normSK2grow", ] )
    exData[[ k ]] <- as.vector( as.numeric( is.na( pool[ TmaskStat, "growth2", ] ) ) )

    # remove NAs
    szData[[ k ]] <- szData[[ k ]][ ! is.na( szData[[ k ]] ) ]
    oData[[ k ]] <- oData[[ k ]][ ! is.na( oData[[ k ]] ) ]
    Adata[[ k ]] <- Adata[[ k ]][ ! is.na( Adata[[ k ]] ) ]
    AprData[[ k ]] <- AprData[[ k ]][ ! is.na( AprData[[ k ]] ) ]
    ApoData[[ k ]] <- ApoData[[ k ]][ ! is.na( ApoData[[ k ]] ) ]
    wData[[ k ]] <- wData[[ k ]][ ! is.na( wData[[ k ]] ) ]
    wPrData[[ k ]] <- wPrData[[ k ]][ ! is.na( wPrData[[ k ]] ) ]
    wPoData[[ k ]] <- wPoData[[ k ]][ ! is.na( wPoData[[ k ]] ) ]
    sData[[ k ]] <- sData[[ k ]][ ! is.na( sData[[ k ]] ) ]
    gData[[ k ]] <- gData[[ k ]][ ! is.na( gData[[ k ]] ) ]
    ngData[[ k ]] <- ngData[[ k ]][ ! is.na( ngData[[ k ]] ) ]
    ngAdata[[ k ]] <- ngAdata[[ k ]][ ! is.na( ngAdata[[ k ]] ) ]
    nwgData[[ k ]] <- nwgData[[ k ]][ ! is.na( nwgData[[ k ]] ) ]
    nsgData[[ k ]] <- nsgData[[ k ]][ ! is.na( nsgData[[ k ]] ) ]
    exData[[ k ]] <- exData[[ k ]][ ! is.na( exData[[ k ]] ) ]

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( oData[[ k ]], Adata[[ k ]], wData[[ k ]],
                                    sData[[ k ]], gData[[ k ]], ngData[[ k ]],
                                    ngAdata[[ k ]], nwgData[[ k ]], nsgData[[ k ]],
                                    exData[[ k ]] ), comp_stats )

    o <- stats[[ 1 ]]
    A <- stats[[ 2 ]]
    w <- stats[[ 3 ]]
    s <- stats[[ 4 ]]
    g <- stats[[ 5 ]]
    ng <- stats[[ 6 ]]
    ngA <- stats[[ 7 ]]
    nwg <- stats[[ 8 ]]
    nsg <- stats[[ 9 ]]
    ex <- stats[[ 10 ]]

    # prepare data for Gibrat and scaling variance plots
    bins[[ k ]] <- size_bins( as.vector( pool[ TmaskStat, "lnormO2match", ] ),
                              as.vector( pool[ TmaskStat, "lnormO2matchLag", ] ),
                              as.vector( pool[ TmaskStat, "lnormO2grow", ] ),
                              bins = 2 * nBins, outLim = outLim )

    #
    # ------ Build statistics table ------
    #

    key.stats <- matrix( c( o$avg, A$avg, w$avg, s$avg, g$avg,
                            ng$avg, ngA$avg, nwg$avg, nsg$avg, ex$avg,

                            o$sd / sqrt( nSize ), A$sd / sqrt( nSize ),
                            w$sd / sqrt( nSize ), s$sd / sqrt( nSize ),
                            g$sd / sqrt( nSize ), ng$sd / sqrt( nSize ),
                            ngA$sd / sqrt( nSize ), nwg$sd / sqrt( nSize ),
                            nsg$sd / sqrt( nSize ), ex$sd / sqrt( nSize ),

                            o$sd, A$sd, w$sd, s$sd, g$sd, ng$sd,
                            ngA$sd, nwg$sd, nsg$sd, ex$sd,

                            o$subbo$b, A$subbo$b, w$subbo$b, s$subbo$b,
                            g$subbo$b, ng$subbo$b, ngA$subbo$b, nwg$subbo$b,
                            nsg$subbo$b, ex$subbo$b,

                            o$subbo$a, A$subbo$a, w$subbo$a, s$subbo$a,
                            g$subbo$a, ng$subbo$a, ngA$subbo$a, nwg$subbo$a,
                            nsg$subbo$a, ex$subbo$a,

                            o$subbo$m, A$subbo$m, w$subbo$m, s$subbo$m,
                            g$subbo$m, ng$subbo$m, ngA$subbo$m, nwg$subbo$m,
                            nsg$subbo$m, ex$subbo$m,

                            o$jb$statistic, A$jb$statistic, w$jb$statistic,
                            s$jb$statistic, g$jb$statistic, ng$jb$statistic,
                            ngA$jb$statistic, nwg$jb$statistic, nsg$jb$statistic,
                            ex$jb$statistic,

                            o$jb$p.value, A$jb$p.value, w$jb$p.value,
                            s$jb$p.value, g$jb$p.value, ng$jb$p.value,
                            ngA$jb$p.value, nwg$jb$p.value, nsg$jb$p.value,
                            ex$jb$p.value,

                            o$ll$statistic, A$ll$statistic, w$ll$statistic,
                            s$ll$statistic, g$ll$statistic, ng$ll$statistic,
                            ngA$ll$statistic, nwg$ll$statistic, nsg$ll$statistic,
                            ex$ll$statistic,

                            o$ll$p.value, A$ll$p.value, w$ll$p.value,
                            s$ll$p.value, g$ll$p.value, ng$ll$p.value,
                            ngA$ll$p.value, nwg$ll$p.value, nsg$ll$p.value,
                            ex$ll$p.value,

                            o$ad$statistic, A$ad$statistic, w$ad$statistic,
                            s$ad$statistic, g$ad$statistic, ng$ad$statistic,
                            ngA$ad$statistic, nwg$ad$statistic, nsg$ad$statistic,
                            ex$ad$statistic,

                            o$ad$p.value, A$ad$p.value, w$ad$p.value,
                            s$ad$p.value, g$ad$p.value, ng$ad$p.value,
                            ngA$ad$p.value, nwg$ad$p.value, nsg$ad$p.value,
                            ex$ad$p.value,

                            o$ac$t1, A$ac$t1, w$ac$t1, s$ac$t1, g$ac$t1,
                            ng$ac$t1, ngA$ac$t1, nwg$ac$t1, nsg$ac$t1, ex$ac$t1,

                            o$ac$t2, A$ac$t2, w$ac$t2, s$ac$t2, g$ac$t2,
                            ng$ac$t2, ngA$ac$t2, nwg$ac$t2, nsg$ac$t2, ex$ac$t2 ),

                         ncol = 10, byrow = TRUE )
    colnames( key.stats ) <- c( "N.Output(log)", "N.Prod.(log)", "N.R.Wage(log)",
                                "N.Skills(log)", "Output Gr.", "N.Output Gr.",
                                "N.Prod.Gr.", "N.R.Wage Gr.", "N.Skills Gr.", "Exit Rate" )
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b", " a", " m", "Jarque-Bera X2",
                                " (p-val.)", "Lilliefors D", " (p-val.)", "Anderson-Darling A", " (p-val.)",
                                "autocorr. t-1", "autocorr. t-2" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ),
              cmar = 1.0, cex = 0.8 )
    title <- paste( "Pooled firm-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", sum( nFirms ),
                                             " firms / Period = ", warmUp + 1,
                                             "-", nTstat, " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, k, "_firm2_pool.csv" ) )


    # ------ Gibrat law test plot ------

    plot_lin( bins[[ k ]]$sLagAvg, bins[[ k ]]$sAvg1,
              "log(normalized size of firms in t-1)",
              "log(normalized size of firms in t)",
              tit = paste( "Gibrat law (", legends[ k ], ")" ),
              subtit = sector, invleg = TRUE )


    # ------ Scaling variance plot ------

    plot_lin( bins[[ k ]]$sAvg2, bins[[ k ]]$gSD,
              "log(normalized size of firms)",
              "log(standard deviation of growth rate)",
              tit = paste( "Scaling of variance of firm size (", legends[ k ], ")" ),
              subtit = sector )
  }

  #
  # ====== Plot distributions ( overplots )  ======
  #

  # ------ Size and productivity  distributions ( binned density x log variable in level )  ------

  plot_norm( oData, "log(normalized size)", "Binned density",
             "Pooled size (output) distribution ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( Adata, "log(normalized productivity)", "Binned density",
             "Pooled productivity distribution ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( AprData, "log(normalized productivity)", "Binned density",
             "Pooled productivity distribution (pre-change firms) ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( ApoData, "log(normalized productivity)", "Binned density",
             "Pooled productivity distribution (post-change firms) ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( wData, "log(normalized average real wage)", "Binned density",
             "Pooled average wages distribution ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( wPrData, "log(normalized average real wage)", "Binned density",
             "Pooled average wages distribution (pre-change firms) ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( wPoData, "log(normalized average real wage)", "Binned density",
             "Pooled average wages distribution (post-change firms) ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( sData, "log(normalized average skills level)", "Binned density",
             "Pooled average skills distribution ( all experiments )",
             sector, outLim, nBins, legends, colors, lTypes, pTypes )

  # ------ Size distributions ( log size x rank )  ------

  plot_lognorm( szData, "Size", "Rank",
                "Pooled size (output) distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes )

  # ------ Growth rate distributions ( binned density x log growth rate )  ------

  plot_laplace( gData, "Size growth rate", "Binned density",
                "Pooled size (output) growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( ngData, "Normalized size growth rate", "Binned density",
                "Pooled size (output) growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( ngAdata, "Normalized productivity growth rate", "Binned density",
                "Pooled productivity growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( nwgData, "Normalized average real wage growth rate", "Binned density",
                "Pooled average wage growth distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( nsgData, "Normalized average skills level growth rate", "Binned density",
                "Pooled average skills growth distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  stopCluster( cl )

  if( ! savDat )                      # delete temporary fils, if needed
    file.remove( tmpFiles )

  cat( "\nDone...\n" )

#******************************************************************
#
# ------------- Exception handling code (tryCatch) -------------
#
#******************************************************************

}, interrupt = function( ex ) {
  cat( "An interrupt was detected.\n" )
  print( ex )
  textplot( "Report incomplete due to interrupt." )
}, error = function(ex) {
  cat( "An error was detected.\n" )
  print( ex )
  textplot( "Report incomplete due to processing error." )
}, finally = {
  options( warn = 0 )
  cat( "\n", as.character( Sys.time( ) ), "-> Releasing resources...\n\n" )
  totalTime <- proc.time( ) - startTime
  print( totalTime )
  # Close PDF plot file
  dev.off( )
} )
