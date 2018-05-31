#******************************************************************
#
# ----------------- K+S sector 2 MC analysis --------------------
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
              "_Q2e", "_L2", "_f2e" )
addFirmVar <- c( "normO2", "normA2", "normRW2", "normSK2", "normO2grow", "normA2grow",
                 "normRW2grow", "normSK2grow", "f2", "A2d", "lA2", "lrwAvg2" )
sector <- "( Consumption-goods sector )"

# Temporary data file suffix
datFilSfx <- "_firm2_MC.Rdata"


# ==== Log start mark ====

cat( "\nK+S sector 2 analysis - FIRM LEVEL (MC)\n=======================================\n" )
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
# !diagnostics suppress = lsdCores, mc, nSize, nTsteps, nFirms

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

      tot2 <- as.vector( mc[ i, "L2", , m ] )
      tot2 <- tot2[ is.finite( tot2 ) ]
      tot2 <- tot2[ tot2 > 0 ]
      sum.tot2 <- sum( tot2, na.rm = TRUE )

      if( ! is.finite( mean.size2 ) ) mean.size2 <- 0
      if( ! is.finite( mean.A2 ) ) mean.A2 <- 0
      if( ! is.finite( mean.rwAvg2 ) ) mean.rwAvg2 <- 0
      if( ! is.finite( mean.sAvg2 ) ) mean.sAvg2 <- 0
      if( ! is.finite( sum.tot2 ) ) sum.tot2 <- 0

      for( j in 1 : nFirms ){            # and all firms (instances)

        # Take care of entrants' first period and other data problems to avoid artifacts
        if( is.na( mc[ i, "size2", j, m ] ) || mc[ i, "size2", j, m ] < 1 ||
            is.na( mc[ i, "A2", j, m ] ) || mc[ i, "A2", j, m ] < 1 ||
            is.na( mc[ i, "rwAvg2", j, m ] ) || mc[ i, "rwAvg2", j, m ] <= 0 ||
            is.na( mc[ i, "sAvg2", j, m ] ) || mc[ i, "sAvg2", j, m ] <= 0 ||
            is.na( mc[ i, "postChg2", j, m ] ) || is.na( mc[ i, "Q2e", j, m ] ) ||
            is.na( mc[ i, "L2", j, m ] ) || is.na( mc[ i, "postChg2", j, m ] ) ) {
          mc[ i, , j, m ] <- rep( NA, nVar )
          next
        }

        # Normalization of key variables using the period average size
        if( mean.size2 != 0 )
          mc[ i, "normO2", j, m ] <- mc[ i, "size2", j, m ] / mean.size2
        if( mean.A2 != 0 )
          mc[ i, "normA2", j, m ] <- mc[ i, "A2", j, m ] / mean.A2
        if( mean.rwAvg2 != 0 )
          mc[ i, "normRW2", j, m ] <- mc[ i, "rwAvg2", j, m ] / mean.rwAvg2
        if( mean.sAvg2 != 0 )
          mc[ i, "normSK2", j, m ] <- mc[ i, "sAvg2", j, m ] / mean.sAvg2

        # FHK decomposition variables
        if( mc[ i, "Q2e", j, m ] > 0 && mc[ i, "L2", j, m ] > 0 ) {
          mc[ i, "A2d", j, m ] <- mc[ i, "Q2e", j, m ] / mc[ i, "L2", j, m ]
          mc[ i, "lA2", j, m ] <- log( mc[ i, "Q2e", j, m ] / mc[ i, "L2", j, m ] )

          if( sum.tot2 > 0 )
            mc[ i, "f2", j, m ] <- mc[ i, "L2", j, m ] / sum.tot2
        }

        # wage x productivity regression extra variable
        if( mc[ i, "rwAvg2", j, m ] > 0 )
          mc[ i, "lrwAvg2", j, m ] <- log( mc[ i, "rwAvg2", j, m ] )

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
        }
      }
    }

  # ---- Save data ----

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, exper, datFilSfx )
  save( mc, nTsteps, nKeep, nVar, nSize, nFirms, file = tmpFile )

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
outLim <- 0.10      # outlier percentile (0=don't remove outliers)
limOutl<- 0.10      # quantile extreme limits (0=none)
warmUp <- 300       # number of "warm-up" time steps
nTstat <- -1        # last period to consider for statistics (-1=all)
csBeg  <- 300       # beginning step for cross-section regressions and DN decomposition
csEnd  <- 307       # last step for cross-section regressions and DN decomposition
fShare <- "f2"      # share variable to use in decomposition ("f2"=labor/"f2e"=output)
prdWnd <- 8         # FHK productivity decomposition rolling window period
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

if( ! exists( "plot_norm", mode = "function" ) ) {     # already loaded?
  source( "K+S-support-functions.R" )
  source( "K+S-FHK-decomposition.R" )
  source( "K+S-DN-decomposition.R" )
}

library( np, verbose = FALSE, quietly = TRUE )

# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, adf.test, colSds
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, plot_lin
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, size_bins
# !diagnostics suppress = remove_outliers_table, all.NA, textplot
# !diagnostics suppress = FHK_decomp, DN_decomp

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
if( csBeg < 1 || csBeg >= nTsteps || csBeg < warmUp )
  csBeg <- warmUp
if( csEnd < 1 || csEnd >= nTsteps || csEnd <= warmUp || csEnd <= csBeg )
  csEnd <- nTsteps - 1


# ====== Main code ======

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # create a daily output directory
  outDir <- format( Sys.time(), "%Y-%m-%d" )
  if( ! dir.exists( paste0( folder, "/", outDir ) ) )
    dir.create( paste0( folder, "/", outDir ) )

  cat( paste( "\nSaving results and data to:", paste0( folder, "/", outDir ), "\n" ) )

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_firm2_MC_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", outDir, "/", repName, "_firm2_MC.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )   # define plots per page
  }

  cat( "\nProcessing cases and generating MC reports...\n")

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

  for( k in 1 : nExp ){             # do for each experiment

    # load pooled data from temporary files (first already loaded)
    if( k > 1 )
      load( tmpFiles[[ k ]] )

    #
    # ------ Create MC statistics table ------
    #

    oMC <- AMC <- wMC <- sMC <- gMC <- ngMC <- ngAMC <-
      nwgMC <- nsgMC <- exMC <- list( )

    for( l in 1 : nSize ){          # for each MC run

      cat( " Experiment =", k, ", Monte Carlo run =", l, "\n")

      # ------ Update MC statistics lists ------

      oData <- logNA( mc[ TmaskStat, "size2", , l ] )
      Adata <- logNA( mc[ TmaskStat, "A2", , l ] )
      wData <- logNA( mc[ TmaskStat, "rwAvg2", , l ] )
      sData <- logNA( mc[ TmaskStat, "sAvg2", , l ] )
      gData <- mc[ TmaskStat, "growth2", , l ]
      ngData <- mc[ TmaskStat, "normO2grow", , l ]
      ngAdata <- mc[ TmaskStat, "normA2grow", , l ]
      nwgData <- mc[ TmaskStat, "normRW2grow", , l ]
      nsgData <- mc[ TmaskStat, "normSK2grow", , l ]
      exData <- as.numeric( is.na( mc[ TmaskStat, "growth2", , l ] ) )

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
                                          " / Period = ", warmUp + 1, "-",
                                          nTstat, " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, k, "_firm2_MC.csv" ) )

  }

  #
  # ------ Productivity decomposition ------
  #

  cat( "\nPerforming FHK productivity decomposition...\n")

  FHK_decomp( mc, nExp, nSize, nTstat, nFirms, warmUp, prdWnd,
              fShare, tmpFiles, sDigits, legends, sector, folder,
              outDir, repName )

  cat( "\nPerforming DN productivity decomposition...\n")

  DN_decomp( mc, nExp, nSize, nFirms, csBeg, csEnd, fShare,
             tmpFiles, sDigits, legends, sector, folder,
             outDir, repName )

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
  steps <- seq( max( csBeg, warmUp ), min( csEnd, nTstat), csJump )

  for( k in 1 : nExp ){             # do for each experiment

    # load MC data from temporary files
    load( tmpFiles[[ k ]] )

    cat( " Experiment =", k, "\n")

    # Perform MC regression analysis

    lFits[[ k ]] <- nlFits[[ k ]] <- list( )
    wAregs[[ k ]] <- matrix( nrow = nSize, ncol = length( wAregs.cols ) )
    colnames( wAregs[[ k ]] ) <- wAregs.cols

    nFirms[ k ] <- 0

    for( l in 1 : nSize ) {                           # for all MC samples (files)

      lrwAvg2 <- as.vector( mc[ steps, "lrwAvg2", , l ] )
      lA2 <- as.vector( mc[ steps, "lA2", , l ] )
      data <- as.data.frame( cbind( lrwAvg2, lA2 ) )
      data <- data[ complete.cases( data ), ]         # remove incomplete data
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
