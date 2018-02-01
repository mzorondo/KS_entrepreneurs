#******************************************************************
#
# ------------------ K+S sector 2 analysis ----------------------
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
firmVar <- c( "_A2", "_size2", "_growth2", "_rwAvg2", "_sAvg2", "_postChg2",
              "_Q2e", "_L2e", "_f2e" )
addFirmVar <- c( "normO2", "lnormO2", "lnormO2match", "lnormO2matchLag", "normA2",
                 "normRW2", "normSK2", "normO2grow", "lnormO2grow", "normA2grow",
                 "normRW2grow", "normSK2grow", "normApreChg2", "normApostChg2",
                 "normRWpreChg2", "normRWpostChg2", "f2", "lA2", "lrwAvg2" )
sector <- "( Consumption-goods sector )"


# ==== Log start mark ====

cat( "\nK+S sector 2 analysis - FIRM LEVEL\n==================================\n" )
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
cat( " Re-use data files =", savDat, "\n" )


# ==== Process LSD result files ====

# Package with LSD interface functions
library( LSDinterface, verbose = FALSE, quietly = TRUE )
library( parallel, verbose = FALSE, quietly = TRUE )

# ---- Read data files ----

# Get first experiment file names
if( nExp > 1 ) {
  myFiles <- list.files(path = folder, pattern = paste0( baseName, "", "1", "_[0-9]+.res"),
                        full.names = TRUE )
} else {
  myFiles <- list.files(path = folder, pattern = paste0( baseName, "_[0-9]+.res"),
                        full.names = TRUE )
}

# Determine the Monte Carlo sample size
nSize  <- length( myFiles )
# Get data set details from first file
dimData <- info.dimensions.lsd( myFiles[ 1 ] )
nTsteps <- dimData$tSteps
origNvar <- dimData$nVars
labVar <- dimData$varNames
# Add new variables (not in LSD files) names
nFirmVarOrig <- length( firmVar )     # original number of variables
nFirmVarNew <- length( addFirmVar )   # number of new variables to add
newFirmVar <- append( name.nice.lsd( firmVar ), addFirmVar ) # new label set
nVar <- length( newFirmVar )          # number of variables (firm-level)

cat( "\nData details:\n" )
cat( " Number of MC cases =", nSize, "\n" )
cat( " Number of periods =", nTsteps, "\n" )
nTsteps <- nTsteps - iniDrop
if( nKeep != -1 )
  nTsteps <- min( nKeep, nTsteps )
cat( " Number of used periods =", nTsteps, "\n" )
cat( " Number of variables =", origNvar, "\n\n" )

# Function to read one experiment data (to be parallelized)
readExp <- function( exper ) {
  if( nExp > 1 ) {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "", exper, "_[0-9]+.res"),
                          full.names = TRUE )
  } else {
    myFiles <- list.files(path = folder, pattern = paste0( baseName, "_[0-9]+.res"),
                          full.names = TRUE )
  }
  cat( "\nData files: ", myFiles, "\n\n" )

  # Read data from text files and format it as 4D array with labels
  dataSet <- read.4d.lsd( myFiles, col.names = firmVar, skip = iniDrop,
                          nrows= nKeep, nnodes = lsdCores )
  nFirms <- dim( dataSet )[ 3 ]         # total number of firms (instances)

  cat( "Number of firms: ", nFirms, "\n\n" )

  cat( "Organizing and saving formatted data...\n\n" )

  # ------ Add new variables to data set ------

  # Increase array size to allow for new variables
  dataSet <- abind( dataSet, array( as.numeric( NA ),
                                    dim = c( nTsteps, nFirmVarNew,
                                             nFirms, nSize ) ),
                    along = 2, use.first.dimnames = TRUE )
  dimnames( dataSet )[[ 2 ]] <- newFirmVar

  # Compute values for new variables, preventing infinite values
  for( m in 1 : nSize )                 # for all MC samples (files)
    for( i in 1 : nTsteps ){            # all time steps
      # clean size vector
      size2 <- as.vector( dataSet[ i, "size2", , m ] )
      size2 <- size2[ is.finite( size2 ) ]
      size2 <- size2[ size2 >= 1 ]
      mean.size2 <- mean( size2, na.rm = TRUE )
      mean.lsize2 <- mean( log( size2 ), na.rm = TRUE )

      A2 <- as.vector( dataSet[ i, "A2", , m ] )
      A2 <- A2[ is.finite( A2 ) ]
      A2 <- A2[ A2 >= 1 ]
      mean.A2 <- mean( A2, na.rm = TRUE )

      rwAvg2 <- as.vector( dataSet[ i, "rwAvg2", , m ] )
      rwAvg2 <- rwAvg2[ is.finite( rwAvg2 ) ]
      rwAvg2 <- rwAvg2[ rwAvg2 > 0 ]
      mean.rwAvg2 <- mean( rwAvg2, na.rm = TRUE )

      sAvg2 <- as.vector( dataSet[ i, "sAvg2", , m ] )
      sAvg2 <- sAvg2[ is.finite( sAvg2 ) ]
      sAvg2 <- sAvg2[ sAvg2 > 0 ]
      mean.sAvg2 <- mean( sAvg2, na.rm = TRUE )

      tot2 <- as.vector( dataSet[ i, "L2e", , m ] )
      tot2 <- tot2[ is.finite( tot2 ) ]
      tot2 <- tot2[ tot2 > 0 ]
      sum.tot2 <- sum( tot2, na.rm = TRUE )

      if( ! is.finite( mean.size2 ) ) mean.size2 <- 0
      if( ! is.finite( mean.lsize2 ) ) mean.lsize2 <- 0
      if( ! is.finite( mean.A2 ) ) mean.A2 <- 0
      if( ! is.finite( mean.rwAvg2 ) ) mean.rwAvg2 <- 0
      if( ! is.finite( mean.sAvg2 ) ) mean.sAvg2 <- 0
      if( ! is.finite( sum.tot2 ) ) sum.tot2 <- 0

      for( j in 1 : nFirms ){            # and all firms (instances)

        # Take care of entrants' first period and other data problems to avoid artifacts
        if( is.na( dataSet[ i, "size2", j, m ] ) || dataSet[ i, "size2", j, m ] < 1 ||
            is.na( dataSet[ i, "A2", j, m ] ) || dataSet[ i, "A2", j, m ] < 1 ||
            is.na( dataSet[ i, "rwAvg2", j, m ] ) || dataSet[ i, "rwAvg2", j, m ] <= 0 ||
            is.na( dataSet[ i, "sAvg2", j, m ] ) || dataSet[ i, "sAvg2", j, m ] <= 0 ||
            is.na( dataSet[ i, "postChg2", j, m ] ) || is.na( dataSet[ i, "Q2e", j, m ] ) ||
            is.na( dataSet[ i, "L2e", j, m ] ) || is.na( dataSet[ i, "postChg2", j, m ] ) ) {
          dataSet[ i, , j, m ] <- rep( NA, nVar )
          next
        }

        # Normalization of key variables using the period average size
        if( mean.size2 != 0 )
          dataSet[ i, "normO2", j, m ] <- dataSet[ i, "size2", j, m ] / mean.size2
        if( mean.lsize2 != 0 )
          dataSet[ i, "lnormO2", j, m ] <- log( dataSet[ i, "size2", j, m ] ) - mean.lsize2
        if( mean.A2 != 0 ) {
          dataSet[ i, "normA2", j, m ] <- dataSet[ i, "A2", j, m ] / mean.A2
          # handle separate firms groups
          if( ! is.na( dataSet[ i, "postChg2", j, m ] ) )
            if( dataSet[ i, "postChg2", j, m ] == 0 )
              dataSet[ i, "normApreChg2", j, m ] = dataSet[ i, "normA2", j, m ]
            else
              dataSet[ i, "normApostChg2", j, m ] = dataSet[ i, "normA2", j, m ]
        }
        if( mean.rwAvg2 != 0 ) {
          dataSet[ i, "normRW2", j, m ] <- dataSet[ i, "rwAvg2", j, m ] / mean.rwAvg2
          # handle separate firms groups
          if( ! is.na( dataSet[ i, "postChg2", j, m ] ) )
            if( dataSet[ i, "postChg2", j, m ] == 0 )
              dataSet[ i, "normRWpreChg2", j, m ] = dataSet[ i, "normRW2", j, m ]
            else
              dataSet[ i, "normRWpostChg2", j, m ] = dataSet[ i, "normRW2", j, m ]
         }
        if( mean.sAvg2 != 0 )
          dataSet[ i, "normSK2", j, m ] <- dataSet[ i, "sAvg2", j, m ] / mean.sAvg2

        # FHK decomposition variables
        if( dataSet[ i, "Q2e", j, m ] > 0 && dataSet[ i, "L2e", j, m ] > 0 ) {
          dataSet[ i, "lA2", j, m ] <- log( dataSet[ i, "Q2e", j, m ] / dataSet[ i, "L2e", j, m ] )

          if( sum.tot2 > 0 )
            dataSet[ i, "f2", j, m ] <- dataSet[ i, "L2e", j, m ] / sum.tot2
        }

        # wage x productivity regression extra variable
        if( dataSet[ i, "rwAvg2", j, m ] > 0 )
          dataSet[ i, "lrwAvg2", j, m ] <- log( dataSet[ i, "rwAvg2", j, m ] )

        # Growth rates and deltas are calculated only from 2nd period and for non-entrant firms
        if( i > 1 ) {
          if( is.finite( dataSet[ i - 1, "size2", j, m ] ) ) {

            # Size, normalized sales and productivity growth
            dataSet[ i, "normO2grow", j, m ] <- log( dataSet[ i, "normO2", j, m ] ) -
                                                log( dataSet[ i - 1, "normO2", j, m ] )
            dataSet[ i, "normA2grow", j, m ] <- log( dataSet[ i, "normA2", j, m ] ) -
                                                log( dataSet[ i - 1, "normA2", j, m ] )
            dataSet[ i, "normRW2grow", j, m ] <- log( dataSet[ i, "normRW2", j, m ] ) -
                                                 log( dataSet[ i - 1, "normRW2", j, m ] )
            dataSet[ i, "normSK2grow", j, m ] <- log( dataSet[ i, "normSK2", j, m ] ) -
                                                 log( dataSet[ i - 1, "normSK2", j, m ] )

            if( ! is.finite( dataSet[ i, "normO2grow", j, m ] ) )
              dataSet[ i, "normO2grow", j, m ] <- NA
            if( ! is.finite( dataSet[ i, "normA2grow", j, m ] ) )
              dataSet[ i, "normA2grow", j, m ] <- NA
            if( ! is.finite( dataSet[ i, "normRW2grow", j, m ] ) )
              dataSet[ i, "normRW2grow", j, m ] <- NA
            if( ! is.finite( dataSet[ i, "normSK2grow", j, m ] ) )
              dataSet[ i, "normSK2grow", j, m ] <- NA
          }

          if( is.finite( dataSet[ i, "lnormO2", j, m ] ) &&
              is.finite( dataSet[ i - 1, "lnormO2", j, m ] ) ) {

            dataSet[ i, "lnormO2match", j, m ] <- dataSet[ i, "lnormO2", j, m ]
            dataSet[ i, "lnormO2matchLag", j, m ] <- dataSet[ i - 1, "lnormO2", j, m ]
            dataSet[ i, "lnormO2grow", j, m ] <- dataSet[ i, "lnormO2", j, m ] -
                                                 dataSet[ i - 1, "lnormO2", j, m ]

            if( ! is.finite( dataSet[ i, "lnormO2grow", j, m ] ) ) {
              dataSet[ i, "lnormO2grow", j, m ] <- NA
              dataSet[ i, "lnormO2match", j, m ] <- NA
              dataSet[ i, "lnormO2matchLag", j, m ] <- NA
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
        pool[ , j, l[ j ]] <- dataSet[ , j, i, m ]
        l[ j ] <- l[ j ] + 1
      }

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( pool, rows = 3, cols = 2 )

  # Insert a firm number column
  firm <- as.integer( rownames( stats$avg ) )
  A <- as.data.frame( cbind( firm, stats$avg ) )
  S <- as.data.frame( cbind( firm, stats$sd ) )
  M <- as.data.frame( cbind( firm, stats$max ) )
  m <- as.data.frame( cbind( firm, stats$min ) )
  F <- nFirms

  # Write to the disk as (European) CSV files for Excel
  write.csv( A, paste0( folder, "/", baseName, "", exper, "_firm2_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, "", exper, "_firm2_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, "", exper, "_firm2_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, "", exper, "_firm2_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, "", exper, "_firm2.Rdata" )
  save( dataSet, pool, A, S, M, m, F, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, "", i, "_firm2.Rdata" )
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
  clusterExport( cl, c( "nExp", "folder", "baseName", "firmVar", "newFirmVar", "nVar",
                        "nTsteps", "nSize", "nFirmVarNew", "iniDrop", "nKeep", "lsdCores" ) )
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

# Lists to hold data
sensData <- list()  # 4D Monte Carlo data
poolData <- list()  # 3D Monte Carlo data
Adata <- list()  # average data
Sdata <- list()  # standard deviation data
Mdata <- list()  # maximum data
mdata <- list()  # minimum data
nFirms <- vector()  # number of firms

for( k in 1 : nExp ) {                      # realocate data in separate lists

  load( tmpFiles[[ k ]] )                   # pick data from disk
  if( ! savDat )
    file.remove( tmpFiles[[ k ]] )          # and delete temporary file, if needed

  sensData[[ k ]] <- dataSet				# copy and remove to preserve memory
  rm( dataSet )
  poolData[[ k ]] <- pool
  rm( pool )
  Adata[[ k ]] <- A
  Sdata[[ k ]] <- S
  Mdata[[ k ]] <- M
  mdata[[ k ]] <- m
  nFirms[ k ] <- F
}

# free memory
rm( tmpFiles, A, S, M, m, F )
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
limOutl<- 0.10      # quantile extreme limits (0=none)
prdWnd <- 5         # productivity decomposition rolling window period
fShare <- "f2e"     # share variable to use in decomposition ("f2"/"f2e")
csBeg  <- 400       # beginning step for cross-section regressions
csEnd  <- 407       # last step for cross-section regressions
csJump <- 4         # jump between multi-step cross-section regressions
ekOrd  <- 4         # Epanechnikov kernel order on non-parametric regression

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
if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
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

    #
    # ------ Create data & statistics vectors ------
    #

    szData[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "size2", ] )
    oData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normO2", ] ) )
    Adata[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normA2", ] ) )
    AprData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normApreChg2", ] ) )
    ApoData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normApostChg2", ] ) )
    wData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normRW2", ] ) )
    wPrData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normRWpreChg2", ] ) )
    wPoData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps, "normRWpostChg2", ] ) )
    sData[[ k ]] <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps,"normSK2", ] ) )
    gData[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "growth2", ] )
    ngData[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "normO2grow", ] )
    ngAdata[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "normA2grow", ] )
    nwgData[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "normRW2grow", ] )
    nsgData[[ k ]] <- as.vector( poolData[[k]][ warmUp : nTsteps, "normSK2grow", ] )
    exData[[ k ]] <- as.vector( as.numeric( is.na( poolData[[k]][ warmUp : nTsteps, "growth2", ] ) ) )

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
    bins[[ k ]] <- size_bins( as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO2match", ] ),
                              as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO2matchLag", ] ),
                              as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO2grow", ] ),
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
                                             " firms / Period = ", warmUp, "-",
                                             nTsteps, " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm2_pool.csv" ) )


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

  # free memory
  rm( bins, poolData, szData, oData, Adata, AprData, ApoData, wData, wPrData,
      wPoData, sData, gData, ngData, ngAdata, nwgData, nsgData, exData, svData )
  invisible( gc( verbose = FALSE ) )

  # Close plot file
  dev.off()

  #
  # ===== Do MC analysis =====
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_firm2_MC_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", outDir, "/", repName, "_firm2_MC.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating MC reports...\n")

  for( k in 1 : nExp ){             # do for each experiment

    #
    # ------ Create MC statistics table ------
    #

    oMC <- AMC <- wMC <- sMC <- gMC <- ngMC <- ngAMC <-
      nwgMC <- nsgMC <- exMC <- list( )

    for( l in 1 : nSize ){          # for each MC run

      cat( " Experiment =", k, ", Monte Carlo run =", l, "\n")

      # ------ Update MC statistics lists ------

      oData <- logNA( sensData[[k]][ warmUp : nTsteps, "size2", , l ] )
      Adata <- logNA( sensData[[k]][ warmUp : nTsteps, "A2", , l ] )
      wData <- logNA( sensData[[k]][ warmUp : nTsteps, "rwAvg2", , l ] )
      sData <- logNA( sensData[[k]][ warmUp : nTsteps, "sAvg2", , l ] )
      gData <- sensData[[k]][ warmUp : nTsteps,"growth2", , l ]
      ngData <- sensData[[k]][ warmUp : nTsteps, "normO2grow", , l ]
      ngAdata <- sensData[[k]][ warmUp : nTsteps, "normA2grow", , l ]
      nwgData <- sensData[[k]][ warmUp : nTsteps, "normRW2grow", , l ]
      nsgData <- sensData[[k]][ warmUp : nTsteps, "normSK2grow", , l ]
      exData <- as.numeric( is.na( sensData[[k]][ warmUp : nTsteps, "growth2", , l ] ) )

      # compute each variable statistics in parallel
      stats <- parLapplyLB( cl, list( oData, Adata, wData, sData, gData, ngData,
                                      ngAdata, nwgData, nsgData, exData ), comp_stats )

      oMC[[l]] <- stats[[ 1 ]]
      AMC[[l]] <- stats[[ 2 ]]
      wMC[[l]] <- stats[[ 3 ]]
      sMC[[l]] <- stats[[ 4 ]]
      gMC[[l]] <- stats[[ 5 ]]
      ngMC[[l]] <- stats[[ 6 ]]
      ngAMC[[l]] <- stats[[ 7 ]]
      nwgMC[[l]] <- stats[[ 8 ]]
      nsgMC[[l]] <- stats[[ 9 ]]
      exMC[[l]] <- stats[[ 10 ]]
    }

    # ------ Compute MC statistics vectors ------

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( oMC, AMC, wMC, sMC, gMC, ngMC, ngAMC, nsgMC,
                                    nwgMC, exMC ), comp_MC_stats )

    o <- stats[[ 1 ]]
    A <- stats[[ 2 ]]
    w <- stats[[ 3 ]]
    s <- stats[[ 4 ]]
    g <- stats[[ 5 ]]
    ng <- stats[[ 6 ]]
    ngA <- stats[[ 7 ]]
    nsg <- stats[[ 8 ]]
    nwg <- stats[[ 9 ]]
    ex <- stats[[ 10 ]]

    # ------ Build statistics table ------

    key.stats <- matrix( c( o$avg$avg, A$avg$avg, w$avg$avg, s$avg$avg,
                            g$avg$avg, ng$avg$avg,
                            ngA$avg$avg, nwg$avg$avg, nsg$avg$avg, ex$avg$avg,

                            o$se$avg, A$se$avg, w$se$avg, s$se$avg,
                            g$se$avg, ng$se$avg, ngA$se$avg,
                            nwg$se$avg, nsg$se$avg, ex$se$avg,

                            o$sd$avg, A$sd$avg, w$sd$avg, s$sd$avg,
                            g$sd$avg, ng$sd$avg, ngA$sd$avg,
                            nwg$sd$avg, nsg$sd$avg, ex$sd$avg,

                            o$avg$subbo$b, A$avg$subbo$b,
                            w$avg$subbo$b, s$avg$subbo$b, g$avg$subbo$b,
                            ng$avg$subbo$b,
                            ngA$avg$subbo$b, nwg$avg$subbo$b, nsg$avg$subbo$b,
                            ex$avg$subbo$b,

                            o$se$subbo$b, A$se$subbo$b, w$se$subbo$b,
                            s$se$subbo$b, g$se$subbo$b, ng$se$subbo$b,
                            ngA$se$subbo$b, nwg$se$subbo$b,
                            nsg$se$subbo$b, ex$se$subbo$b,

                            o$sd$subbo$b, A$sd$subbo$b, w$sd$subbo$b,
                            s$sd$subbo$b, g$sd$subbo$b, ng$sd$subbo$b,
                            ngA$sd$subbo$b, nwg$sd$subbo$b,
                            nsg$sd$subbo$b, ex$sd$subbo$b,

                            o$avg$subbo$a, A$avg$subbo$a,
                            w$avg$subbo$a, s$avg$subbo$a, g$avg$subbo$a,
                            ng$avg$subbo$a,
                            ngA$avg$subbo$a, nwg$avg$subbo$a, nsg$avg$subbo$a,
                            ex$avg$subbo$a,

                            o$se$subbo$a, A$se$subbo$a, w$se$subbo$a,
                            s$se$subbo$a, g$se$subbo$a, ng$se$subbo$a,
                            ngA$se$subbo$a, nwg$se$subbo$a,
                            nsg$se$subbo$a, ex$se$subbo$a,

                            o$sd$subbo$a, A$sd$subbo$a, w$sd$subbo$a,
                            s$sd$subbo$a, g$sd$subbo$a, ng$sd$subbo$a,
                            ngA$sd$subbo$a, nwg$sd$subbo$a,
                            nsg$sd$subbo$a, ex$sd$subbo$a,

                            o$avg$subbo$m, A$avg$subbo$m,
                            w$avg$subbo$m, s$avg$subbo$m, g$avg$subbo$m,
                            ng$avg$subbo$m,
                            ngA$avg$subbo$m, nwg$avg$subbo$m, nsg$avg$subbo$m,
                            ex$avg$subbo$m,

                            o$se$subbo$m, A$se$subbo$m, w$se$subbo$m,
                            s$se$subbo$m, g$se$subbo$m, ng$se$subbo$m,
                            ngA$se$subbo$m, nwg$se$subbo$m,
                            nsg$se$subbo$m, ex$se$subbo$m,

                            o$sd$subbo$m, A$sd$subbo$m, w$sd$subbo$m,
                            s$sd$subbo$m, g$sd$subbo$m, ng$sd$subbo$m,
                            ngA$sd$subbo$m, nwg$sd$subbo$m,
                            nsg$sd$subbo$m, ex$sd$subbo$m,

                            o$avg$ac$t1, A$avg$ac$t1, w$avg$ac$t1,
                            s$avg$ac$t1, g$avg$ac$t1, ng$avg$ac$t1,
                            ngA$avg$ac$t1, nwg$avg$ac$t1, nsg$avg$ac$t1,
                            ex$avg$ac$t1,

                            o$se$ac$t1, A$se$ac$t1, w$se$ac$t1,
                            s$se$ac$t1, g$se$ac$t1, ng$se$ac$t1,
                            ngA$se$ac$t1, nwg$se$ac$t1, nsg$se$ac$t1,
                            ex$se$ac$t1,

                            o$sd$ac$t1, A$sd$ac$t1, w$sd$ac$t1,
                            s$sd$ac$t1, g$sd$ac$t1, ng$sd$ac$t1,
                            ngA$sd$ac$t1, nwg$sd$ac$t1, nsg$sd$ac$t1,
                            ex$sd$ac$t1,

                            o$avg$ac$t2, A$avg$ac$t2, w$avg$ac$t2,
                            s$avg$ac$t2, g$avg$ac$t2, ng$avg$ac$t2,
                            ngA$avg$ac$t2, nwg$avg$ac$t2, nsg$avg$ac$t2,
                            ex$avg$ac$t2,

                            o$se$ac$t2, A$se$ac$t2, w$se$ac$t2,
                            s$se$ac$t2, g$se$ac$t2, ng$se$ac$t2,
                            ngA$se$ac$t2, nwg$se$ac$t2, nsg$se$ac$t2,
                            ex$se$ac$t2,

                            o$sd$ac$t2, A$sd$ac$t2, g$sd$ac$t2,
                            w$sd$ac$t2, s$sd$ac$t2, ng$sd$ac$t2,
                            ngA$sd$ac$t2, nwg$sd$ac$t2, nsg$sd$ac$t2,
                            ex$sd$ac$t2 ),

                         ncol = 10, byrow = TRUE )
    colnames( key.stats ) <- c( "Output(log)", "Prod.(log)", "R.Wage(log)",
                                "Skills(log)", "Output Gr.", "N.Output Gr.",
                                "N.Prod.Gr.", "N.R.Wage Gr.", "N.Skills Gr.", "Exit Rate" )
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b",
                                " (s.e.)", " (s.d.)", "Subbotin a", " (s.e.)",
                                " (s.d.)", "Subbotin m", " (s.e.)", " (s.d.)",
                                "autocorr. t-1", " (s.e.)",  " (s.d.)",
                                "autocorr. t-2", " (s.e.)",  " (s.d.)" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ),
              cmar = 1.0, cex = 0.8 )
    title <- paste( "Monte Carlo firm-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", nFirms[ k ],
                                             " firms / MC runs = ", nSize,
                                          " / Period = ", warmUp, "-",
                                          nTsteps, " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm2_MC.csv" ) )

  }

  #
  # ------ Productivity decomposition ------
  #

  cat( "\nPerforming FHK productivity decomposition...\n")

  prdLab <- c( "lA2.1", "lA2", "lA2.pre.1", "lA2.pre", "lA2.pos.1", "lA2.pos",
               "lA2.ent", "lA2.ext.1", "lA2.inc.1", "lA2.inc", "lA2.inc.pre.1",
               "lA2.inc.pre", "lA2.inc.pos.1", "lA2.inc.pos", "delta.lA2",
               "delta.lA2.pre", "delta.lA2.pos", "delta.lA2.inc",
               "delta.lA2.inc.pre", "delta.lA2.inc.pos", "B.pre", "B.pos",
               "W.pre", "W.pos", "C.pre", "C.pos", "N.pre", "N.pos", "X.pre",
               "X.pos", "sum.dec", "dec.err", "dec.err.pre", "dec.err.pos",
               "nF", "nF.inc", "nF.pre", "nF.pos", "nF.inc.pre", "nF.inc.pos" )

  prdDec <- prdDecTot <- list( )
  bars.tot <- bars.pre <- bars.pos <- matrix( nrow = 5, ncol = 0 )

  for( k in 1 : nExp ){             # do for each experiment

    prdDec[[ k ]] <- list( )
    prdDecTot[[ k ]] <- data.frame( matrix( nrow = nSize,
                                            ncol = length( prdLab ) ) )
    rownames( prdDecTot[[ k ]] ) <- 1 : nSize
    colnames( prdDecTot[[ k ]] ) <- prdLab

    nFirms[ k ] <- 0

    # Calculate the decomposition period-by-period for all MC runs
    for( l in 1 : nSize ) {                        # for all MC samples (files)

      cat( " Experiment =", k, ", Monte Carlo run =", l, "\n")

      # create the decomposition matrix for the experiment
      nPer <- nTsteps - warmUp - prdWnd + 1
      prdDec[[ k ]][[ l ]] <- data.frame( matrix( nrow = nPer,
                                          ncol = length( prdLab ) ) )
      rownames( prdDec[[ k ]][[ l ]] ) <- ( warmUp + prdWnd ) : nTsteps
      colnames( prdDec[[ k ]][[ l ]] ) <- prdLab

      for( i in ( 1 + prdWnd ) : ( nTsteps - warmUp + 1 ) ) {  # all time steps

	      # concatenate data from t-k and t
        cols <- c( fShare, "lA2", "postChg2" )
	      fd <- t( sensData[[ k ]][ warmUp + i - 1, cols, , l ] )
	      fd.1 <- t( sensData[[ k ]][ warmUp + i - 1 - prdWnd, cols, , l ] )
	      cols[ 1 ] <- "f2"
	      colnames( fd ) <- cols
	      colnames( fd.1 ) <- cols
	      fd <- data.frame( cbind( fd, fd.1 ) )

	      # remove lines without data
	      fd <- fd[ ! all.NA( fd ), , drop = FALSE ]

	      # remove lines with incomplete data (incumbents with zero production)
	      toRemove <- vector( "numeric" )
	      for( j in 1 : nrow ( fd ) ) {
	        # firms without data in both periods
	        if( ( is.na( fd$f2[ j ] ) && is.na( fd$lA2[ j ] ) &&
	            is.na( fd$f2.1[ j ] ) && is.na( fd$lA2.1[ j ] ) ) ||
	            ( is.na( fd$lA2[ j ] ) && is.na( fd$lA2.1[ j ] ) ) )
	          toRemove <- append( toRemove, j )
	        # non-exiting firm with workers but no production
	      }
	      if( length( toRemove ) > 0 )
          fd <- fd[ - toRemove, , drop = FALSE ]

        # classify firms considering the one entering/exiting during the window
        for( j in 1 : nrow( fd ) ) {
          if( ( is.na( fd$postChg2[ j ] ) && is.na( fd$postChg2.1[ j ] ) ) ||
              ( ( ! is.na( fd$postChg2[ j ] ) && ! is.na( fd$postChg2.1[ j ] ) )
                && fd$postChg2[ j ] != fd$postChg2.1[ j ] ) ||
              ( is.na( fd$f2[ j ] ) && is.na( fd$f2.1[ j ] ) ) )
            stop( "Firm data matrix is inconsistent" )

          if( ( is.na( fd$postChg2[ j ] ) ) )
            fd$postChg2[ j ] <- fd$postChg2.1[ j ]

          if( ! is.na( fd$f2[ j ] ) && ! is.na( fd$f2.1[ j ] ) )
            fd$type[ j ] <- 2              # incumbent firm
          if( is.na( fd$f2[ j ] ) )
            fd$type[ j ] <- 3              # exiting firm
          if( is.na( fd$f2.1[ j ] ) )
            fd$type[ j ] <- 1              # entrant firm

          # remove market share of non-producing firms
          if( is.na( fd$lA2[ j ] ) )
            fd$f2[ j ] <- NA
          if( is.na( fd$lA2.1[ j ] ) )
            fd$f2.1[ j ] <- NA
        }
	      fd <- fd[ , ! ( names( fd ) %in% c( "postChg2.1" ) ) ]

        # number of firms considered
        nFirms[ k ] <- nFirms[ k ] + nrow( fd )

        # recalculate market shares to add up to 1
        sum.f2 <- sum( fd$f2, na.rm = TRUE )
        fd$f2 <- fd$f2 / sum.f2
        sum.f2.1 <- sum( fd$f2.1, na.rm = TRUE )
        fd$f2.1 <- fd$f2.1 / sum.f2.1

        # add delta data
        fd$delta.f2 <- fd$f2 - fd$f2.1
        fd$delta.lA2 <- fd$lA2 - fd$lA2.1

        j <- i - prdWnd

        # number of firms (divided by number of time steps to add-up to the average)
        prdDec[[ k ]][[ l ]]$nF[ j ] <- count( ! is.na( fd$lA2 ) ) / nPer
        prdDec[[ k ]][[ l ]]$nF.pre[ j ] <-
          count( ! is.na( fd$lA2[ fd$postChg2 == 0 ] ) ) / nPer
        prdDec[[ k ]][[ l ]]$nF.pos[ j ] <-
          count( ! is.na( fd$lA2[ fd$postChg2 == 1 ] ) ) / nPer
        prdDec[[ k ]][[ l ]]$nF.inc[ j ] <-
          count( ! is.na( fd$lA2[ fd$type == 2 ] ) ) / nPer
        prdDec[[ k ]][[ l ]]$nF.inc.pre[ j ] <-
          count( ! is.na( fd$lA2[ fd$postChg2 == 0 & fd$type == 2 ] ) ) / nPer
        prdDec[[ k ]][[ l ]]$nF.inc.pos[ j ] <-
          count( ! is.na( fd$lA2[ fd$postChg2 == 1 & fd$type == 2 ] ) ) / nPer

        # weighted average productivity and growth
        prdDec[[ k ]][[ l ]]$lA2.1[ j ] <-
          sum( fd$f2.1 * fd$lA2.1, na.rm = TRUE )     # in window start (t-k)
        prdDec[[ k ]][[ l ]]$lA2[ j ] <-
          sum( fd$f2 * fd$lA2, na.rm = TRUE )         # in window end (t)
        prdDec[[ k ]][[ l ]]$delta.lA2[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2[ j ] - prdDec[[ k ]][[ l ]]$lA2.1[ j ]

        prdDec[[ k ]][[ l ]]$lA2.pre.1[ j ] <-
          sum( fd$f2.1[ fd$postChg2 == 0 ] * fd$lA2.1[ fd$postChg2 == 0 ],
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$lA2.pre[ j ] <-
          sum( fd$f2[ fd$postChg2 == 0 ] * fd$lA2[ fd$postChg2 == 0 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$delta.lA2.pre[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2.pre[ j ] - prdDec[[ k ]][[ l ]]$lA2.pre.1[ j ]

        prdDec[[ k ]][[ l ]]$lA2.pos.1[ j ] <-
          sum( fd$f2.1[ fd$postChg2 == 1 ] * fd$lA2.1[ fd$postChg2 == 1 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$lA2.pos[ j ] <-
          sum( fd$f2[ fd$postChg2 == 1 ] * fd$lA2[ fd$postChg2 == 1 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$delta.lA2.pos[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2.pos[ j ] - prdDec[[ k ]][[ l ]]$lA2.pos.1[ j ]

        prdDec[[ k ]][[ l ]]$lA2.ent[ j ] <-
          sum( fd$f2[ fd$type == 1 ] * fd$lA2[ fd$type == 1 ], na.rm = TRUE )

        prdDec[[ k ]][[ l ]]$lA2.ext.1[ j ] <-
          sum( fd$f2.1[ fd$type == 3 ] * fd$lA2.1[ fd$type == 3 ], na.rm = TRUE )

        prdDec[[ k ]][[ l ]]$lA2.inc.1[ j ] <-
          sum( fd$f2.1[ fd$type == 2 ] * fd$lA2.1[ fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$lA2.inc[ j ] <-
          sum( fd$f2[ fd$type == 2 ] * fd$lA2[ fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$delta.lA2.inc[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2.inc[ j ] - prdDec[[ k ]][[ l ]]$lA2.inc.1[ j ]

        prdDec[[ k ]][[ l ]]$lA2.inc.pre.1[ j ] <-
          sum( fd$f2.1[ fd$postChg2 == 0 & fd$type == 2 ] *
                 fd$lA2.1[ fd$postChg2 == 0 & fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$lA2.inc.pre[ j ] <-
          sum( fd$f2[ fd$postChg2 == 0 & fd$type == 2 ] *
                 fd$lA2[ fd$postChg2 == 0 & fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$delta.lA2.inc.pre[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2.inc.pre[ j ] - prdDec[[ k ]][[ l ]]$lA2.inc.pre.1[ j ]

        prdDec[[ k ]][[ l ]]$lA2.inc.pos.1[ j ] <-
          sum( fd$f2.1[ fd$postChg2 == 1 & fd$type == 2 ] *
                 fd$lA2.1[ fd$postChg2 == 1 & fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$lA2.inc.pos[ j ] <-
          sum( fd$f2[ fd$postChg2 == 1 & fd$type == 2 ] *
                 fd$lA2[ fd$postChg2 == 1 & fd$type == 2 ], na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$delta.lA2.inc.pos[ j ] <-
          prdDec[[ k ]][[ l ]]$lA2.inc.pos[ j ] - prdDec[[ k ]][[ l ]]$lA2.inc.pos.1[ j ]

        # do the FHK decomposition of delta productivity
        prdDec[[ k ]][[ l ]]$B.pre[ j ] <-
          sum( fd$delta.f2[ fd$type == 2 & fd$postChg2 == 0 ] *
                 ( fd$lA2.1[ fd$type == 2 & fd$postChg2 == 0 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pre.1[ j ] ),
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$B.pos[ j ] <-
          sum( fd$delta.f2[ fd$type == 2 & fd$postChg2 == 1 ] *
                 ( fd$lA2.1[ fd$type == 2 & fd$postChg2 == 1 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pos.1[ j ] ),
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$W.pre[ j ] <-
          sum( fd$f2.1[ fd$type == 2 & fd$postChg2 == 0 ] *
                 fd$delta.lA2[ fd$type == 2 & fd$postChg2 == 0 ] ,
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$W.pos[ j ] <-
          sum( fd$f2.1[ fd$type == 2 & fd$postChg2 == 1 ] *
                 fd$delta.lA2[ fd$type == 2 & fd$postChg2 == 1 ] ,
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$C.pre[ j ] <-
          sum( fd$delta.f2[ fd$type == 2 & fd$postChg2 == 0 ] *
                 fd$delta.lA2[ fd$type == 2 & fd$postChg2 == 0 ] ,
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$C.pos[ j ] <-
          sum( fd$delta.f2[ fd$type == 2 & fd$postChg2 == 1 ] *
                 fd$delta.lA2[ fd$type == 2 & fd$postChg2 == 1 ] ,
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$N.pre[ j ] <-
          sum( fd$f2[ fd$type == 1 & fd$postChg2 == 0 ] *
                 ( fd$lA2[ fd$type == 1 & fd$postChg2 == 0 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pre.1[ j ] ),
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$N.pos[ j ] <-
          sum( fd$f2[ fd$type == 1 & fd$postChg2 == 1 ] *
                 ( fd$lA2[ fd$type == 1 & fd$postChg2 == 1 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pos.1[ j ] ),
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$X.pre[ j ] <-
          sum( fd$f2.1[ fd$type == 3 & fd$postChg2 == 0 ] *
                 ( fd$lA2.1[ fd$type == 3 & fd$postChg2 == 0 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pre.1[ j ] ),
               na.rm = TRUE )
        prdDec[[ k ]][[ l ]]$X.pos[ j ] <-
          sum( fd$f2.1[ fd$type == 3 & fd$postChg2 == 1 ] *
                 ( fd$lA2.1[ fd$type == 3 & fd$postChg2 == 1 ] -
                     prdDec[[ k ]][[ l ]]$lA2.pos.1[ j ] ),
               na.rm = TRUE )

        # calculate decomposition errors
        prdDec[[ k ]][[ l ]]$sum.dec[ j ] <- prdDec[[ k ]][[ l ]]$B.pre[ j ] +
	                                           prdDec[[ k ]][[ l ]]$B.pos[ j ] +
                              	             prdDec[[ k ]][[ l ]]$W.pre[ j ] +
	                                           prdDec[[ k ]][[ l ]]$W.pos[ j ] +
                              	             prdDec[[ k ]][[ l ]]$C.pre[ j ] +
	                                           prdDec[[ k ]][[ l ]]$C.pos[ j ] +
                              	             prdDec[[ k ]][[ l ]]$N.pre[ j ] +
	                                           prdDec[[ k ]][[ l ]]$N.pos[ j ] -
                              	             prdDec[[ k ]][[ l ]]$X.pre[ j ] -
	                                           prdDec[[ k ]][[ l ]]$X.pos[ j ]
	      prdDec[[ k ]][[ l ]]$dec.err[ j ] <- prdDec[[ k ]][[ l ]]$delta.lA2[ j ] -
	                                           prdDec[[ k ]][[ l ]]$sum.dec[ j ]
	      prdDec[[ k ]][[ l ]]$dec.err.pre[ j ] <- prdDec[[ k ]][[ l ]]$delta.lA2.pre[ j ] -
	                                               prdDec[[ k ]][[ l ]]$B.pre[ j ] -
                                        	       prdDec[[ k ]][[ l ]]$W.pre[ j ] -
                                        	       prdDec[[ k ]][[ l ]]$C.pre[ j ] -
                                        	       prdDec[[ k ]][[ l ]]$N.pre[ j ] +
                                        	       prdDec[[ k ]][[ l ]]$X.pre[ j ]
	      prdDec[[ k ]][[ l ]]$dec.err.pos[ j ] <- prdDec[[ k ]][[ l ]]$delta.lA2.pos[ j ] -
	                                               prdDec[[ k ]][[ l ]]$B.pos[ j ] -
                                                 prdDec[[ k ]][[ l ]]$W.pos[ j ] -
                                                 prdDec[[ k ]][[ l ]]$C.pos[ j ] -
                                                 prdDec[[ k ]][[ l ]]$N.pos[ j ] +
                                                 prdDec[[ k ]][[ l ]]$X.pos[ j ]
      }

      prdDecTot[[ k ]][ l, ] <- colSums( prdDec[[ k ]][[ l ]], na.rm = TRUE )
    }

    # Productivity growth table

    prdGrw.stats <- matrix( c( mean( prdDecTot[[ k ]]$nF, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2, na.rm = TRUE ),

                               mean( prdDecTot[[ k ]]$nF.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2.pre, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.pre, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.pre, na.rm = TRUE ),

                               mean( prdDecTot[[ k ]]$nF.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2.pos, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.pos, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.pos, na.rm = TRUE ),

                               mean( prdDecTot[[ k ]]$nF.inc, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2.inc, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc, na.rm = TRUE ),

                               mean( prdDecTot[[ k ]]$nF.inc.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2.inc.pre, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc.pre, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc.pre, na.rm = TRUE ),

                               mean( prdDecTot[[ k ]]$nF.inc.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$lA2.inc.pos, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc.pos, na.rm = TRUE ) /
                                 mean( prdDecTot[[ k ]]$nF.inc.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$delta.lA2.inc.pos, na.rm = TRUE ) ),
                            ncol = 4, byrow = TRUE )
    colnames( prdGrw.stats ) <- c( "Firm #", "Avg. prod.", "Avg. growth", "Total growth" )
    rownames( prdGrw.stats ) <- c( "Overall", "Pre-change firms", "Post-change firms",
                                   "Incumbents", "Pre-change incumbents",
                                   "Post-change incumbents" )

    # remove NaNs
    prdGrw.stats[ is.nan( prdGrw.stats ) ] <- 0

    textplot( formatC( prdGrw.stats, digits = sDigits, format = "g" ),
              cmar = 1.0, cex = 0.8 )
    title <- paste( "Productivity dynamics per firm type (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", nFirms[ k ],
                                             " firms / Window = ", prdWnd,
                                             " periods / MC runs = ", nSize,
                                             " / Period = ", warmUp, "-",
                                             nTsteps, " )" ) ) ),
                       sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # write table to the disk as CSV file for Excel
    write.csv( prdGrw.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm2_prdGrw.csv" ) )

    # Productivity decomposition table

    prdDec.stats <- matrix( c( mean( prdDecTot[[ k ]]$delta.lA2, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$W.pre + prdDecTot[[ k ]]$W.pos,
                                     na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$B.pre + prdDecTot[[ k ]]$B.pos,
                                     na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$C.pre + prdDecTot[[ k ]]$C.pos,
                                     na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$N.pre + prdDecTot[[ k ]]$N.pos,
                                     na.rm = TRUE ),
                               mean( - prdDecTot[[ k ]]$X.pre - prdDecTot[[ k ]]$X.pos,
                                     na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$dec.err, na.rm = TRUE ),

                               se( prdDecTot[[ k ]]$delta.lA2 ),
                               se( prdDecTot[[ k ]]$W.pre + prdDecTot[[ k ]]$W.pos ),
                               se( prdDecTot[[ k ]]$B.pre + prdDecTot[[ k ]]$B.pos ),
                               se( prdDecTot[[ k ]]$C.pre + prdDecTot[[ k ]]$C.pos ),
                               se( prdDecTot[[ k ]]$N.pre + prdDecTot[[ k ]]$N.pos ),
                               se( prdDecTot[[ k ]]$X.pre + prdDecTot[[ k ]]$X.pos ),
                               se( prdDecTot[[ k ]]$dec.err ),

                               mean( prdDecTot[[ k ]]$delta.lA2.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$W.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$B.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$C.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$N.pre, na.rm = TRUE ),
                               mean( - prdDecTot[[ k ]]$X.pre, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$dec.err.pre, na.rm = TRUE ),

                               se( prdDecTot[[ k ]]$delta.lA2.pre ),
                               se( prdDecTot[[ k ]]$W.pre ),
                               se( prdDecTot[[ k ]]$B.pre ),
                               se( prdDecTot[[ k ]]$C.pre ),
                               se( prdDecTot[[ k ]]$N.pre ),
                               se( prdDecTot[[ k ]]$X.pre ),
                               se( prdDecTot[[ k ]]$dec.err.pre ),

                               mean( prdDecTot[[ k ]]$delta.lA2.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$W.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$B.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$C.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$N.pos, na.rm = TRUE ),
                               mean( - prdDecTot[[ k ]]$X.pos, na.rm = TRUE ),
                               mean( prdDecTot[[ k ]]$dec.err.pos, na.rm = TRUE ),

                               se( prdDecTot[[ k ]]$delta.lA2.pos ),
                               se( prdDecTot[[ k ]]$W.pos ),
                               se( prdDecTot[[ k ]]$B.pos ),
                               se( prdDecTot[[ k ]]$C.pos ),
                               se( prdDecTot[[ k ]]$N.pos ),
                               se( prdDecTot[[ k ]]$X.pos ),
                               se( prdDecTot[[ k ]]$dec.err.pos ) ),
                            ncol = 7, byrow = TRUE )
    colnames( prdDec.stats ) <- c( "Total", "Within", "Between",
                                   "Cross", "Entry", "Exit", "Error" )
    rownames( prdDec.stats ) <- c( "Overall", "(s.e.)", "Pre-change firms",
                                   "(s.e.)", "Post-change firms", "(s.e.)" )

    # remove NaNs
    prdDec.stats[ is.nan( prdDec.stats ) ] <- 0

    # absolute productivity growth log values table
    textplot( formatC( prdDec.stats, digits = sDigits, format = "g" ), cmar = 1.0, cex = 0.8 )
    title <- paste( "Decomposition of labor productivity growth (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", nFirms[ k ],
                                             " firms / Window = ", prdWnd,
                                             " periods / MC runs = ", nSize,
                                             " / Period = ", warmUp, "-",
                                             nTsteps, " )" ) ) ),
                       sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # write table to the disk as CSV file for Excel
    write.csv( prdDec.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm2_prdDec.csv" ) )

    # add data to global chart (as % of total productivity growth)
    bars.tot <- cbind( bars.tot, c( prdDec.stats[ 1, 2 : 6 ] ) / prdDec.stats[ 1, 1 ] )
    bars.pre <- cbind( bars.pre, c( prdDec.stats[ 3, 2 : 6 ] ) / prdDec.stats[ 1, 1 ] )
    bars.pos <- cbind( bars.pos, c( prdDec.stats[ 5, 2 : 6 ] ) / prdDec.stats[ 1, 1 ] )

    # relative productivity growth log values table
    prdDec.rel <- prdDec.stats[ c( 1, 3, 5 ), ] / prdDec.stats[ 1, 1 ]
    textplot( formatC( prdDec.rel, digits = sDigits, format = "g" ), cmar = 1.0, cex = 0.8 )
    title <- paste( "Decomposition of labor productivity growth shares (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", nFirms[ k ],
                                             " firms / Window = ", prdWnd,
                                             " periods / MC runs = ", nSize,
                                             " / Period = ", warmUp, "-",
                                             nTsteps, " )" ) ) ),
                       sector, sep ="\n" )
    title( main = title, sub = subTitle )
  }

  # name the bar groups
  colnames( bars.tot ) <- legends
  colnames( bars.pre ) <- legends
  colnames( bars.pos ) <- legends


  # Plot the bar graphs

  barplot( bars.tot, beside = TRUE, legend.text = TRUE, axisnames = TRUE, xpd = FALSE,
           ylab = "Productivity growth share", ylim = round( range( bars.tot ) * 1.5, 2 ) )
  title <- paste( "Decomposition of labor productivity growth (all firms)" )
  subTitle <- paste( eval( bquote( paste0( "( MC runs = ", nSize,
                                           " / Window = ", prdWnd,
                                           " periods / Period = ", .( warmUp ), "-",
                                           .( nTsteps ), " )" ) ) ),
                     sector, sep ="\n" )
  title( main = title, sub = subTitle )

  barplot( bars.pre, beside = TRUE, legend.text = TRUE, axisnames = TRUE, xpd = FALSE,
           ylab = "Productivity growth share", ylim = round( range( bars.pre ) * 1.5, 2 ) )
  title <- paste( "Decomposition of labor productivity growth (pre-change firms)" )
  subTitle <- paste( eval( bquote( paste0( "( MC runs = ", nSize,
                                           " / Window = ", prdWnd,
                                           " periods / Period = ", .( warmUp ), "-",
                                           .( nTsteps ), " )" ) ) ),
                     sector, sep ="\n" )
  title( main = title, sub = subTitle )

  barplot( bars.pos, beside = TRUE, legend.text = TRUE, axisnames = TRUE, xpd = FALSE,
           ylab = "Productivity growth share", ylim = round( range( bars.pos ) * 1.5, 2 ) )
  title <- paste( "Decomposition of labor productivity growth (post-change firms)" )
  subTitle <- paste( eval( bquote( paste0( "( MC runs = ", nSize,
                                           " / Window = ", prdWnd,
                                           " periods / Period = ", .( warmUp ), "-",
                                           .( nTsteps ), " )" ) ) ),
                     sector, sep ="\n" )
  title( main = title, sub = subTitle )


  #
  # ------ Wage x productivity regressions ------
  #

  cat( "\nPerforming wage x productivity regressions...\n")

  wAregs.cols <- c( "Intercept", "Beta", "Std. error", "p-value",
                    "R2 (parametric)", "Bandwidth", "R2 (non-parametric)",
                    "Firms" )

  wAregs <- lFits <- nlFits <- list( )
  wAregs.mc <- matrix( nrow = 2 * length( wAregs.cols ), ncol = nExp )
  plot.exp <- rep( 1, nExp )
  max.deltaR2 <- 0

  # select time steps to perform analysis
    steps <- seq( max( csBeg, warmUp ), min( csEnd, nTsteps), csJump )

  for( k in 1 : nExp ){             # do for each experiment

    cat( " Experiment =", k, "\n")

    # Perform MC regression analysis

    lFits[[ k ]] <- nlFits[[ k ]] <- list( )
    wAregs[[ k ]] <- matrix( nrow = nSize, ncol = length( wAregs.cols ) )
    colnames( wAregs[[ k ]] ) <- wAregs.cols

    nFirms[ k ] <- 0

    for( l in 1 : nSize ) {                           # for all MC samples (files)

      lrwAvg2 <- as.vector( sensData[[k]][ steps, "lrwAvg2", , l ] )
      lA2 <- as.vector( sensData[[k]][ steps, "lA2", , l ] )
    data <- as.data.frame( cbind( lrwAvg2, lA2 ) )
    data <- data[ complete.cases( data ), ]      # remove incomplete data
      data <- subset( data, lA2 > 0 & lrwAvg2 > 0 )   # remove error data
      data <- remove_outliers_table( data, outLim )   # remove outliers

    # linear model
      lFits[[ k ]][[ l ]] <- lm( lrwAvg2 ~ lA2, data )
      wAregs[[ k ]][ l, "Intercept" ] <- coef( summary( lFits[[ k ]][[ l ]] ) )[ 1, 1 ]
      wAregs[[ k ]][ l, "Beta" ] <- coef( summary( lFits[[ k ]][[ l ]] ) )[ 2, 1 ]
      wAregs[[ k ]][ l, "Std. error" ] <- coef( summary( lFits[[ k ]][[ l ]] ) )[ 2, 2 ]
      wAregs[[ k ]][ l, "p-value" ] <- coef( summary( lFits[[ k ]][[ l ]] ) )[ 2, 4 ]
      wAregs[[ k ]][ l, "R2 (parametric)" ] <- summary( lFits[[ k ]][[ l ]] )$r.squared

    # nonlinear model
      nlFits[[ k ]][[ l ]] <- npreg( lrwAvg2 ~ lA2, data, ckerorder = ekOrd,
                    ckertype = "epanechnikov" )
      wAregs[[ k ]][ l, "Bandwidth" ] <- signif( nlFits[[ k ]][[ l ]]$bw, 2 )
      wAregs[[ k ]][ l, "R2 (non-parametric)" ] <- nlFits[[ k ]][[ l ]]$R2

      # number of firms considered
      nFirms[ k ] <- nFirms[ k ] + nrow( data )
      wAregs[[ k ]][ l, "Firms" ] <- nrow( data )

      # save less linear case for plotting
      deltaR2 <- abs( wAregs[[ k ]][ l, "R2 (non-parametric)" ] -
                        wAregs[[ k ]][ l, "R2 (parametric)" ] )
      if( deltaR2 > max.deltaR2 ) {
        max.deltaR2 <- deltaR2
        plot.exp[ k ] <- l
      }
    }

    # compute MC statistics
    wAregs.rows <- vector( )
    for( i in 1 : length( wAregs.cols ) ) {
      wAregs.mc[ 2 * i - 1, k ] <- mean( wAregs[[ k ]][ , i ], na.rm = TRUE )
      wAregs.mc[ 2 * i, k ] <- se( wAregs[[ k ]][ , i ], na.rm = TRUE )
      wAregs.rows <- append( wAregs.rows, c( wAregs.cols[ i ], "(s.e.)" ) )
    }
    colnames( wAregs.mc ) <- legends
    rownames( wAregs.mc ) <- wAregs.rows

    # selected case to plot
    lFit <- lFits[[ k ]][[ plot.exp[ k ] ]]
    # nlFit <- nlFits[[ k ]][[ plot.exp[ k ] ]]
    # redo the fitting because of a bug in np package
    # npreg & npplot must be executed in sequence
    nlFit <- npreg( lrwAvg2 ~ lA2, lFit$model,
                    ckerorder = ekOrd, ckertype = "epanechnikov" )

    # get non-parametric results and bootstrap standard errors
    nlPlot <- plot( nlFit, plot.behavior = "data", plot.errors.method = "bootstrap",
                    plot.errors.quantiles = c( ( 1 - CI ) / 2, 1 - ( 1 - CI ) / 2 ) )
    xyVal <- data.frame( cbind( nlPlot$r1$eval[ , 1 ],
                                nlPlot$r1$mean,
                                nlPlot$r1$mean + nlPlot$r1$merr[ , 1 ],
                                nlPlot$r1$mean + nlPlot$r1$merr[ , 2 ]) )
    colnames( xyVal ) <- c( "x", "y", "ciLo", "ciHi" )
    xyVal <- subset( xyVal, x > 0.01 & y > 0.01 & ciLo > 0.01 & ciHi > 0.01 )

    # plot base chart
    plot( xyVal$x, xyVal$y, type = "l", col = "white",
          xlim = c( max( 0, min( xyVal$x ) ), max( xyVal$x ) ),
          ylim = c( max( 0, min( xyVal$ciLo ) ), max( xyVal$ciHi ) ),
          xlab = "Log productivity", ylab = "Log real average wage" )

    # plot confidence interval area
    polygon( c( xyVal$x, rev( xyVal$x ) ),
             c( xyVal$ciLo, rev( xyVal$ciHi ) ),
             col = "gray80", border = NA )

    # plot data
    # points( lFit$model, pch="." )

    # plot regression lines
    lines( xyVal[ , 1 : 2 ], type = "l", lwd = 2 )
    abline( lFit, lty = 2 )

    # plot regression info boxes and legends
    legend( x = "topleft", legend = c( paste( "Non-parametric",
                                              sprintf( "(R2 = %.2f)",
                                                       nlFit$R2 ) ),
                                       paste( "Parametric",
                                              sprintf( "(R2 = %.2f)",
                                                       summary( lFit )$r.squared ) ) ),
            inset = 0.03, cex = 0.8, lty = c( 1, 2 ), lwd = c( 2, 1 ), adj = 0.05 )

    legend( x = "bottomright", legend = c( "Parametric fit:",
                                           sprintf( "beta = %.4f",
                                                    coef( summary( lFit ) )[ 2, 1 ] ),
                                           sprintf( "(s.e.) = %.4f",
                                                    coef( summary( lFit ) )[ 2, 2 ] ),
                                           sprintf( "(p-value) = %.4f",
                                                    coef( summary( lFit ) )[ 2, 4 ] ) ),
            inset = 0.03, cex = 0.8, adj = 0.1 )
    title <- paste( "Regression of wage on productivity (", legends[ k ], ")" )
    subTitle <- eval( bquote( paste0( "( Sample size = ",
                                      wAregs[[ k ]][ plot.exp[ k ], "Firms" ],
                                      " firms / MC run = ", plot.exp[ k ],
                                      " / Bandwidth = ",
                                      wAregs[[ k ]][ plot.exp[ k ], "Bandwidth" ],
                                      " / CI = ", CI,
                                      " / Cross-section = ", min( steps ), "-",
                                      max( steps ), " by ", csJump, " )" ) ) )
    title( main = title, sub = subTitle )
  }

  # remove NaNs
  wAregs.mc[ is.nan( wAregs.mc ) ] <- NA

  # plot MC table
  textplot( formatC( wAregs.mc, digits = sDigits, format = "g" ),
            cmar = 1.0, cex = 0.8 )
  title <- paste( "Monte Carlo regressions summary" )
  subTitle <- eval( bquote( paste0( "( Sample size = ", sum( nFirms ),
                                    " firms / MC runs = ", nSize,
                                    " / Cross-section = ", min( steps ), "-",
                                    max( steps ), " by ", csJump, " )" ) ) )
  title( main = title, sub = subTitle )

  # write table to the disk as CSV file for Excel
  write.csv( wAregs.mc, quote = FALSE,
             paste0( folder, "/", outDir, "/", repName, "_firm2_wAregs.csv" ) )


  stopCluster( cl )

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
