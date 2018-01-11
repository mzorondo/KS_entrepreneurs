#******************************************************************
#
# ---------------- K+S Worker-level analysis --------------------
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

# Worker-level variables to use
workerVar <- c( "_rw", "_s", "_Tu" )
addWorkerVar <- c( "normRW", "normSK", "normTU", "normRWgrow", "normSKgrow", "normTUgrow" )


# ==== Log start mark ====

cat( "\nK+S Worker-level analysis\n=========================\n" )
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
  myFiles <- list.files( path = folder, pattern = paste0( baseName, "", "1", "_[0-9]+.res" ),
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
origNvar <- dimData$nVars
labVar <- dimData$varNames
# Add new variables (not in LSD files) names
nWorkerVarOrig <- length( workerVar )   # original number of variables
nWorkerVarNew <- length( addWorkerVar ) # number of new variables to add
newWorkerVar <- append( name.nice.lsd( workerVar ), addWorkerVar ) # new label set
nVar <- length( newWorkerVar )          # number of variables (worker-level)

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
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "", exper, "_[0-9]+.res" ),
                           full.names = TRUE )
  } else {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res" ),
                           full.names = TRUE )
  }
  cat( "\nData files: ", myFiles, "\n\n" )

  # Read data from text files and format it as 4D array with labels
  dataSet <- read.4d.lsd( myFiles, col.names = workerVar, skip = iniDrop,
                          nrows= nKeep, nnodes = lsdCores )
  nWorkers <- dim( dataSet )[ 3 ]         # total number of workers (instances)

  cat( "Number of workers: ", nWorkers, "\n\n" )

  cat( "Organizing and saving formatted data...\n\n" )

  # ------ Add new variables to data set ------

  # Increase array size to allow for new variables
  dataSet <- abind( dataSet, array( as.numeric(NA),
                                    dim = c( nTsteps, nWorkerVarNew,
                                             nWorkers, nSize ) ),
                    along = 2, use.first.dimnames = TRUE )
  dimnames( dataSet )[[ 2 ]] <- newWorkerVar

  # Compute values for new variables, preventing infinite values
  for( m in 1 : nSize )                   # for all MC samples (files)
    for( i in 1 : nTsteps ){              # all time steps
      rw <- as.vector( dataSet[ i, "rw", , m ] )
      rw <- rw[ is.finite( rw ) ]
      rw <- rw[ rw > 0 ]
      mean.rw <- mean( rw, na.rm = TRUE )

      s <- as.vector( dataSet[ i, "s", , m ] )
      s <- s[ is.finite( s ) ]
      s <- s[ s > 0 ]
      mean.s <- mean( s, na.rm = TRUE )

      Tu <- as.vector( dataSet[ i, "Tu", , m ] )
      Tu <- Tu[ is.finite( Tu ) ]
      Tu <- Tu[ Tu >= 0 ]
      mean.Tu <- mean( Tu, na.rm = TRUE )

      if( ! is.finite( mean.rw ) ) mean.rw <- 0
      if( ! is.finite( mean.s ) ) mean.s <- 0
      if( ! is.finite( mean.Tu ) ) mean.Tu <- 0

      for( j in 1 : nWorkers ){           # and all workers (instances)

        # Change zero values to NA to avoid atifacts in statistics
        if( dataSet[ i, "rw", j, m ] <= 0 )
          dataSet[ i, "rw", j, m ] <- NA
        if( dataSet[ i, "s", j, m ] <= 0 )
          dataSet[ i, "s", j, m ] <- NA
        if( dataSet[ i, "Tu", j, m ] < 0 )
          dataSet[ i, "Tu", j, m ] <- NA

        # Normalization of variables using the period average size
        if( mean.rw != 0 )
          dataSet[ i, "normRW", j, m ] <- dataSet[ i,"rw", j, m ] / mean.rw
        if( mean.s != 0 )
          dataSet[ i, "normSK", j, m ] <- dataSet[ i, "s", j, m ] / mean.s
        if( mean.Tu != 0 )
          dataSet[ i, "normTU", j, m ] <- dataSet[ i, "Tu", j, m ] / mean.Tu

        # Growth rates are calculated only from 2nd period
        if( i > 1 ){
          if( ! is.na( dataSet[ i - 1, "normRW", j, m ] ) && ! is.na( dataSet[ i, "normRW", j, m ] ) )
            dataSet[ i, "normRWgrow", j, m ] <- log( dataSet[ i, "normRW", j, m ] ) -
                                                log( dataSet[ i - 1, "normRW", j, m ] )
          if( ! is.na( dataSet[ i - 1, "normSK", j, m ] ) && ! is.na( dataSet[ i, "normSK", j, m ] ) )
            dataSet[ i, "normSKgrow", j, m ] <- log( dataSet[ i, "normSK", j, m ] ) -
                                                log( dataSet[ i - 1, "normSK", j, m ] )
          if( ! is.na( dataSet[ i - 1, "normTU", j, m ] ) && ! is.na( dataSet[ i, "normTU", j, m ] ) )
            dataSet[ i, "normTUgrow", j, m ] <- log( dataSet[ i, "normTU", j, m ] ) -
                                                log( dataSet[ i - 1, "normTU", j, m ] )

          if( is.infinite( dataSet[ i, "normRWgrow", j, m ] ) )
            dataSet[ i, "normRWgrow", j, m ] <- NA
          if( is.infinite( dataSet[ i, "normSKgrow", j, m ] ) )
            dataSet[ i, "normSKgrow", j, m ] <- NA
          if( is.infinite( dataSet[ i, "normTUgrow", j, m ] ) )
            dataSet[ i, "normTUgrow", j, m ] <- NA
        }
      }
    }

  # ---- Reorganize and save data ----

  # Create "flatter" 3D arrray, appending workers from different MC runs in sequence
  pool <- array( as.numeric( NA ), dim = c( nTsteps, nVar, nWorkers * nSize ),
                 dimnames = list( c( ( iniDrop + 1 ) : ( iniDrop + nTsteps ) ),
                                  newWorkerVar, c( 1 : ( nWorkers * nSize ) ) ) )
  l <- rep( 1, nVar )                   # absolute variable instance (worker) counter

  for( m in 1 : nSize )                 # MC sample
    for( j in 1 : nVar )                # for all variables
      for( i in 1 : nWorkers ){           # for all workers
        pool[ , j, l[ j ]] <- dataSet[ , j, i, m ]
        l[ j ] <- l[ j ] + 1
      }

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( pool, rows = 3, cols = 2 )

  # Insert a worker number column
  worker <- as.integer( rownames( stats$avg ) )
  A <- as.data.frame( cbind( worker, stats$avg ) )
  S <- as.data.frame( cbind( worker, stats$sd ) )
  M <- as.data.frame( cbind( worker, stats$max ) )
  m <- as.data.frame( cbind( worker, stats$min ) )
  W <- nWorkers

  # Write to the disk as (European) CSV files for Excel
  write.csv( A, paste0( folder, "/", baseName, "", exper, "_worker_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, "", exper, "_worker_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, "", exper, "_worker_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, "", exper, "_worker_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, "", exper, "_worker.Rdata" )
  save( dataSet, pool, A, S, M, m, W, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, "", i, "_worker.Rdata" )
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
  clusterExport( cl, c( "nExp", "folder", "baseName", "workerVar", "newWorkerVar", "nVar",
                        "nTsteps", "nSize", "nWorkerVarNew", "iniDrop", "nKeep", "lsdCores" ) )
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
nWorkers <- list() # number of firms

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
  nWorkers[[ k ]] <- W
}

# free memory
rm( tmpFiles, A, S, M, m, W )
invisible( gc( verbose = FALSE ) )


#******************************************************************
#
# --------------------- Plot statistics -------------------------
#
#******************************************************************

# ====== User parameters ======

CI     <- 0.95   # desired confidence interval
nBins  <- 15     # number of bins to use in histograms
outLim <- 0.001  # outlier percentile (0=don't remove outliers)
warmUp <- 300    # number of "warm-up" runs

repName <- ""    # report files base name (if "" same baseName)
sDigits <- 4     # significant digits in tables
plotRows <- 1    # number of plots per row in a page
plotCols <- 1  	 # number of plots per column in a page
plotW <- 12      # plot window width
plotH <- 8       # plot window height
raster <- FALSE  # raster or vector plots
res <- 600       # resolution of raster mode (in dpi)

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
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, adf.test, colSds
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats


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
    png( paste0( folder, "/", outDir, "/", repName, "_worker_pool_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", outDir, "/", repName, "_worker_pool.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating pooled reports...\n")

  # find the maximum useful number of cores ( <= num. cores )
  if( cores == 0 )
    cores <- detectCores( )
  cores <- min( cores, detectCores( ) )
  i <- 1
  nStats <- 6
  while( ceiling( nStats / i ) > cores )
    i <- i + 1
  nCores <- ceiling( nStats / i )
  if( cores == 1 )
    nCores <- 1

  # initiate cluster for parallel loading
  cl <- makeCluster( min( nStats, nCores ) )
  invisible( clusterEvalQ( cl, source( "K+S-support-functions.R" ) ) )

  wData <- sData <- tData <- nwData <- nsData <- ntData <-
    nwgData <- nsgData <- ntgData <- list( )

  # run over all experiments individually
  for( k in 1 : nExp ){

    #
    # ------ Create data & statistics vectors ------
    #

    wData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps,"rw", ] ) )
    sData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps,"s", ] ) )
    tData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps,"Tu", ] )
    nwData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps,"normRW", ] ) )
    nsData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps,"normSK", ] ) )
    ntData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps,"normTU", ] ) )
    nwgData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps,"normRWgrow", ] )
    nsgData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps,"normSKgrow", ] )
    ntgData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps,"normTUgrow", ] )

    # remove NAs
    nwData[[ k ]] <- nwData[[ k ]][ ! is.na( nwData[[ k ]] ) ]
    nsData[[ k ]] <- nsData[[ k ]][ ! is.na( nsData[[ k ]] ) ]
    ntData[[ k ]] <- ntData[[ k ]][ ! is.na( ntData[[ k ]] ) ]
    nwgData[[ k ]] <- nwgData[[ k ]][ ! is.na( nwgData[[ k ]] ) ]
    nsgData[[ k ]] <- nsgData[[ k ]][ ! is.na( nsgData[[ k ]] ) ]
    ntgData[[ k ]] <- ntgData[[ k ]][ ! is.na( ntgData[[ k ]] ) ]

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( nwData[[ k ]], nsData[[ k ]], ntData[[ k ]],
                                    nwgData[[ k ]], nsgData[[ k ]], ntgData[[ k ]] ),
                          comp_stats )

    nw <- stats[[ 1 ]]
    ns <- stats[[ 2 ]]
    nt <- stats[[ 3 ]]
    nwg <- stats[[ 4 ]]
    nsg <- stats[[ 5 ]]
    ntg <- stats[[ 6 ]]

    #
    # ------ Build statistics table ------
    #

    key.stats <- matrix( c( nw$avg, ns$avg, nt$avg, nwg$avg, nsg$avg, ntg$avg,

                            nw$sd / sqrt( nSize ), ns$sd / sqrt( nSize ), nt$sd / sqrt( nSize ),
                            nwg$sd / sqrt( nSize ), nsg$sd / sqrt( nSize ), ntg$sd / sqrt( nSize ),

                            nw$sd, ns$sd, nt$sd, nwg$sd, nsg$sd, ntg$sd,

                            nw$subbo$b, ns$subbo$b, nt$subbo$b,
                            nwg$subbo$b, nsg$subbo$b, ntg$subbo$b,

                            nw$subbo$a, ns$subbo$a, nt$subbo$a,
                            nwg$subbo$a, nsg$subbo$a, ntg$subbo$a,

                            nw$subbo$m, ns$subbo$m, nt$subbo$m,
                            nwg$subbo$m, nsg$subbo$m, ntg$subbo$m,

                            nw$jb$statistic, ns$jb$statistic, nt$jb$statistic,
                            nwg$jb$statistic, nsg$jb$statistic, ntg$jb$statistic,

                            nw$jb$p.value, ns$jb$p.value, nt$jb$p.value,
                            nwg$jb$p.value, nsg$jb$p.value, ntg$jb$p.value,

                            nw$ll$statistic, ns$ll$statistic, nt$ll$statistic,
                            nwg$ll$statistic, nsg$ll$statistic, ntg$ll$statistic,

                            nw$ll$p.value, ns$ll$p.value, nt$ll$p.value,
                            nwg$ll$p.value, nsg$ll$p.value, ntg$ll$p.value,

                            nw$ad$statistic, ns$ad$statistic, nt$ad$statistic,
                            nwg$ad$statistic, nsg$ad$statistic, ntg$ad$statistic,

                            nw$ad$p.value, ns$ad$p.value, nt$ad$p.value,
                            nwg$ad$p.value, nsg$ad$p.value, ntg$ad$p.value,

                            nw$ac$t1, ns$ac$t1, nt$ac$t1,
                            nwg$ac$t1, nsg$ac$t1, ntg$ac$t1,

                            nw$ac$t2, ns$ac$t2, nt$ac$t2,
                            nwg$ac$t2, nsg$ac$t2, ntg$ac$t2 ),

                         ncol = 6, byrow = TRUE )
    colnames( key.stats ) <- c( "N.R.Wage(log)", "N.Skills(log)", "N.T.Unemp.(log)", "N.R.Wage Gr.",
                                "N.Skills Gr.", "N.T.Unemp.Gr." )
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b", " a", " m", "Jarque-Bera X2",
                                " (p-val.)", "Lilliefors D", " (p-val.)", "Anderson-Darling t", " (p-val.)",
                                "autocorr. t-1", "autocorr. t-2" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ), cmar = 1.0, cex = 0.85 )
    title <- paste( "Pooled worker-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nWorkers[[ k ]] * nSize ),
                                             " workers / Period = ", .( warmUp ), "-",
                                             .( nTsteps ), " )" ) ) ),
                       sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_worker_pool.csv" ) )
  }

  #
  # ====== Plot distributions ( overplots )  ======
  #

  # ------ Wages, skills & unemployment times distributions ( binned density x variable in log level )  ------

  plot_norm( nwData, "log(normalized real wage)", "Binned density",
             "Pooled wages distribution ( all experiments )",
             "", outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( nsData, "log(normalized skills level)", "Binned density",
             "Pooled skills distribution ( all experiments )",
             "", outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( ntData, "log(normalized time unemployed)", "Binned density",
             "Pooled unemployment time distribution ( all experiments )",
             "", outLim, nBins, legends, colors, lTypes, pTypes )

  plot_norm( tData, "Time unemployed", "Binned density",
             "Pooled unemployment time distribution ( all experiments )",
             "", outLim, nBins, legends, colors, lTypes, pTypes )

  # ------ Wages, skills & unemployment times distributions distributions ( log variable x rank )  ------

  plot_lognorm( lapply( nwData, exp ), "Normalized real wage", "Rank",
                "Pooled wage distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes )

  plot_lognorm( lapply( nsData, exp ), "Normalized skills level", "Rank",
                "Pooled skills distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes )

  plot_lognorm( lapply( nsData, exp ), "Normalized time unemployed", "Rank",
                "Pooled unemployment time distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes )

  # ------ Growth rate distributions ( binned density x log growth rate )  ------

  plot_laplace( nwgData, "Normalized real wage growth rate", "Binned density",
                "Pooled wage growth distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( nsgData, "Normalized skills level growth rate", "Binned density",
                "Pooled skills growth distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( ntgData, "Normalized time unemployed growth rate", "Binned density",
                "Pooled unemployment time growth distribution ( all experiments )",
                "", outLim, nBins, legends, colors, lTypes, pTypes )

  # free memory
  rm( poolData, wData, sData, tData, nwData, nsData, ntData, nwgData, nsgData, ntgData )
  invisible( gc( verbose = FALSE ) )

  # Close plot file
  dev.off()

  #
  # ===== Do sensitivity analysis =====
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_worker_MC_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", outDir, "/", repName, "_worker_MC.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating MC reports...\n")

  for( k in 1 : nExp ){             # do for each experiment

    #
    # ------ Create MC statistics table ------
    #

    wMC <- sMC <- tMC <- nwMC <- nsMC <- ntMC <- nwgMC <- nsgMC <- ntgMC <- list( )

    for( l in 1 : nSize ){          # for each MC run

      cat( " Experiment =", k, ", Monte Carlo run =", l, "\n")

      # ------ Update MC statistics lists ------

      wData <- logNA( sensData[[k]][ warmUp : nTsteps, "rw", , l ] )
      sData <- logNA( sensData[[k]][ warmUp : nTsteps, "s", , l ] )
      tData <- logNA( sensData[[k]][ warmUp : nTsteps, "Tu", , l ] )
      nwgData <- sensData[[k]][ warmUp : nTsteps, "normRWgrow", , l ]
      nsgData <- sensData[[k]][ warmUp : nTsteps, "normSKgrow", , l ]
      ntgData <- sensData[[k]][ warmUp : nTsteps, "normTUgrow", , l ]

      # compute each variable statistics in parallel
      stats <- parLapplyLB( cl, list( wData, sData, tData, nwgData, nsgData,
                                      ntgData ), comp_stats )

      wMC[[l]] <- stats[[ 1 ]]
      sMC[[l]] <- stats[[ 2 ]]
      tMC[[l]] <- stats[[ 3 ]]
      nwgMC[[l]] <- stats[[ 4 ]]
      nsgMC[[l]] <- stats[[ 5 ]]
      ntgMC[[l]] <- stats[[ 6 ]]
    }

    # ------ Compute MC statistics vectors ------

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( wMC, sMC, tMC, nwgMC, nsgMC, ntgMC ),
                          comp_MC_stats )

    w <- stats[[ 1 ]]
    s <- stats[[ 2 ]]
    t <- stats[[ 3 ]]
    nwg <- stats[[ 4 ]]
    nsg <- stats[[ 5 ]]
    ntg <- stats[[ 6 ]]

    # ------ Build statistics table ------

    key.stats <- matrix( c( w$avg$avg, s$avg$avg, t$avg$avg,
                            nwg$avg$avg, nsg$avg$avg, ntg$avg$avg,

                            w$se$avg, s$se$avg, t$se$avg,
                            nwg$se$avg, nsg$se$avg, ntg$se$avg,

                            w$sd$avg, s$sd$avg, t$sd$avg,
                            nwg$sd$avg, nsg$sd$avg, ntg$sd$avg,

                            w$avg$subbo$b, s$avg$subbo$b, t$avg$subbo$b,
                            nwg$avg$subbo$b, nsg$avg$subbo$b, ntg$avg$subbo$b,

                            w$se$subbo$b, s$se$subbo$b, t$se$subbo$b,
                            nwg$se$subbo$b, nsg$se$subbo$b, ntg$se$subbo$b,

                            w$sd$subbo$b, s$sd$subbo$b, t$sd$subbo$b,
                            nwg$sd$subbo$b, nsg$sd$subbo$b, ntg$sd$subbo$b,

                            w$avg$subbo$a, s$avg$subbo$a, t$avg$subbo$a,
                            nwg$avg$subbo$a, nsg$avg$subbo$a, ntg$avg$subbo$a,

                            w$se$subbo$a, s$se$subbo$a, t$se$subbo$a,
                            nwg$se$subbo$a, nsg$se$subbo$a, ntg$se$subbo$a,

                            w$sd$subbo$a, s$sd$subbo$a, t$sd$subbo$a,
                            nwg$sd$subbo$a, nsg$sd$subbo$a, ntg$sd$subbo$a,

                            w$avg$subbo$m, s$avg$subbo$m, t$avg$subbo$m,
                            nwg$avg$subbo$m, nsg$avg$subbo$m, ntg$avg$subbo$m,

                            w$se$subbo$m, s$se$subbo$m, t$se$subbo$m,
                            nwg$se$subbo$m, nsg$se$subbo$m, ntg$se$subbo$m,

                            w$sd$subbo$m, s$sd$subbo$m, t$sd$subbo$m,
                            nwg$sd$subbo$m, nsg$sd$subbo$m, ntg$sd$subbo$m,

                            w$avg$ac$t1, s$avg$ac$t1, t$avg$ac$t1,
                            nwg$avg$ac$t1, nsg$avg$ac$t1, ntg$avg$ac$t1,

                            w$se$ac$t1, s$se$ac$t1, t$se$ac$t1,
                            nwg$se$ac$t1, nsg$se$ac$t1, ntg$se$ac$t1,

                            w$sd$ac$t1, s$sd$ac$t1, t$sd$ac$t1,
                            nwg$sd$ac$t1, nsg$sd$ac$t1, ntg$sd$ac$t1,

                            w$avg$ac$t2, s$avg$ac$t2, t$avg$ac$t2,
                            nwg$avg$ac$t2, nsg$avg$ac$t2, ntg$avg$ac$t2,

                            w$se$ac$t2, s$se$ac$t2, t$se$ac$t2,
                            nwg$se$ac$t2, nsg$se$ac$t2, ntg$se$ac$t2,

                            w$sd$ac$t2, s$sd$ac$t2, t$sd$ac$t2,
                            nwg$sd$ac$t2, nsg$sd$ac$t2, ntg$sd$ac$t2 ),

                         ncol = 6, byrow = TRUE )
    colnames( key.stats ) <- c( "N.R.Wage(log)", "N.Skills(log)", "N.T.Unemp.(log)",
                                "N.R.Wage Gr.", "N.Skills Gr.", "N.T.Unemp.Gr." )
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b", " (s.e.)", " (s.d.)",
                                "Subbotin a", " (s.e.)",  " (s.d.)", "Subbotin m", " (s.e.)", " (s.d.)",
                                "autocorr. t-1", " (s.e.)",  " (s.d.)", "autocorr. t-2", " (s.e.)",  " (s.d.)" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ), cmar = 1.0, cex = 0.85 )
    title <- paste( "Monte Carlo worker-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nWorkers[[ k ]] ), " workers / MC runs = ", nSize,
                                          " / Period = ", .( warmUp ), "-", .( nTsteps ), " )" ) ) ),
                       sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_worker_MC.csv" ) )
  }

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
