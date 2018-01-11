#******************************************************************
#
# ------------------ K+S sector 1 analysis ----------------------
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
firmVar <- c( "_A1", "_size1", "_growth1" )
addFirmVar <- c( "normO1", "lnormO1", "lnormO1match", "lnormO1matchLag",
                 "normA1", "normO1grow", "lnormO1grow", "normA1grow" )
sector <- "( Capital-goods sector )"


# ==== Log start mark ====

cat( "\nK+S sector 1 analysis\n=====================\n" )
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
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "", exper, "_[0-9]+.res" ),
                           full.names = TRUE )
  } else {
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res" ),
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
      size1 <- as.vector( dataSet[ i, "size1", , m ] )
      size1 <- size1[ is.finite( size1 ) ]
      size1 <- size1[ size1 >= 1 ]
      mean.size1 <- mean( size1, na.rm = TRUE )
      mean.lsize1 <- mean( log( size1 ), na.rm = TRUE )

      A1 <- as.vector( dataSet[ i, "A1", , m ] )
      A1 <- A1[ is.finite( A1 ) ]
      A1 <- A1[ A1 >= 1 ]
      mean.A1 <- mean( A1, na.rm = TRUE )

      if( ! is.finite( mean.size1 ) ) mean.size1 <- 0
      if( ! is.finite( mean.lsize1 ) ) mean.lsize1 <- 0
      if( ! is.finite( mean.A1 ) ) mean.A1 <- 0

      for( j in 1 : nFirms ){           # and all firms (instances)

        # Take care of entrants' first period and other data problems to avoid atifacts
        if( is.na( dataSet[ i, "size1", j, m ] ) || dataSet[ i, "size1", j, m ] < 1 ||
            is.na( dataSet[ i, "A1", j, m ] ) || dataSet[ i, "A1", j, m ] < 1 ) {
          dataSet[ i, , j, m ] <- rep( NA, nVar )
          next
        }

        # Normalization of key variables using the period average size
        if( mean.size1 != 0 )
          dataSet[ i, "normO1", j, m ] <- dataSet[ i,"size1", j, m ] / mean.size1
        if( mean.lsize1 != 0 )
          dataSet[ i, "lnormO1", j, m ] <- log( dataSet[ i, "size1", j, m ] ) - mean.lsize1
        if( mean.A1 != 0 )
          dataSet[ i, "normA1", j, m ] <- dataSet[ i, "A1", j, m ] / mean.A1

        # Growth rates are calculated only from 2nd period and for non-entrant firms
        if( i > 1 ) {
          if( ! is.na( dataSet[ i - 1, "size1", j, m ] ) ){

            # Size, normalized sales and productivity growth
            dataSet[ i, "normO1grow", j, m ] <- log( dataSet[ i, "normO1", j, m ] ) -
                                                log( dataSet[ i - 1, "normO1", j, m ] )
            dataSet[ i, "normA1grow", j, m ] <- log( dataSet[ i, "normA1", j, m ] ) -
                                                log( dataSet[ i - 1, "normA1", j, m ] )

            if( is.infinite( dataSet[ i, "normO1grow", j, m ] ) )
              dataSet[ i, "normO1grow", j, m ] <- NA
            if( is.infinite( dataSet[ i, "normA1grow", j, m ] ) )
              dataSet[ i, "normA1grow", j, m ] <- NA
          }

          if( is.finite( dataSet[ i, "lnormO1", j, m ] ) &&
              is.finite( dataSet[ i - 1, "lnormO1", j, m ] ) ) {

            dataSet[ i, "lnormO1match", j, m ] <- dataSet[ i, "lnormO1", j, m ]
            dataSet[ i, "lnormO1matchLag", j, m ] <- dataSet[ i - 1, "lnormO1", j, m ]
            dataSet[ i, "lnormO1grow", j, m ] <- dataSet[ i, "lnormO1", j, m ] -
                                                 dataSet[ i - 1, "lnormO1", j, m ]

            if( ! is.finite( dataSet[ i, "lnormO1grow", j, m ] ) ) {
              dataSet[ i, "lnormO1grow", j, m ] <- NA
              dataSet[ i, "lnormO1match", j, m ] <- NA
              dataSet[ i, "lnormO1matchLag", j, m ] <- NA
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
  write.csv( A, paste0( folder, "/", baseName, "", exper, "_firm1_avg.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( S, paste0( folder, "/", baseName, "", exper, "_firm1_sd.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( M, paste0( folder, "/", baseName, "", exper, "_firm1_max.csv" ),
             row.names = FALSE, quote = FALSE )
  write.csv( m, paste0( folder, "/", baseName, "", exper, "_firm1_min.csv" ),
             row.names = FALSE, quote = FALSE )

  # Save temporary results to disk to save memory
  tmpFile <- paste0( folder, "/", baseName, "", exper, "_firm1.Rdata" )
  save( dataSet, pool, A, S, M, m, F, file = tmpFile )

  return( tmpFile )
}

# only reprocess results file if requested/needed
if( savDat ) {

  tmpFiles <- list( )
  noDat <- FALSE

  # check all .dat files exist and are newer than .res files
  for( i in 1 : nExp ) {
    tmpFiles[[ i ]] <- paste0( folder, "/", baseName, "", i, "_firm1.Rdata" )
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
nFirms <- list() # number of firms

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
  nFirms[[ k ]] <- F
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
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, plot_lin, textplot
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, size_bins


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
    png( paste0( folder, "/", outDir, "/", repName, "_firm1_pool_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", outDir, "/", repName, "_firm1_pool.pdf" ),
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

  szData <- oData <- Adata <- gData <- ngData <- ngAdata <- exData <- svData <-
    bins <- list( )

  # run over all experiments individually
  for( k in 1 : nExp ){

    #
    # ------ Create data & statistics vectors ------
    #

    szData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps, "size1", ] )
    oData[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps, "normO1", ] ) )
    Adata[[ k ]] <- as.vector( logNA( poolData[[ k ]][ warmUp : nTsteps, "normA1", ] ) )
    gData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps, "growth1", ] )
    ngData[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps, "normO1grow", ] )
    ngAdata[[ k ]] <- as.vector( poolData[[ k ]][ warmUp : nTsteps, "normA1grow", ] )
    exData[[ k ]] <- as.vector( as.numeric( is.na( poolData[[ k ]][ warmUp : nTsteps, "growth1", ] ) ) )

    # remove NAs
    szData[[ k ]] <- szData[[ k ]][ ! is.na( szData[[ k ]] ) ]
    oData[[ k ]] <- oData[[ k ]][ ! is.na( oData[[ k ]] ) ]
    Adata[[ k ]] <- Adata[[ k ]][ ! is.na( Adata[[ k ]] ) ]
    gData[[ k ]] <- gData[[ k ]][ ! is.na( gData[[ k ]] ) ]
    ngData[[ k ]] <- ngData[[ k ]][ ! is.na( ngData[[ k ]] ) ]
    ngAdata[[ k ]] <- ngAdata[[ k ]][ ! is.na( ngAdata[[ k ]] ) ]
    exData[[ k ]] <- exData[[ k ]][ ! is.na( exData[[ k ]] ) ]

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( oData[[ k ]], Adata[[ k ]], gData[[ k ]],
                                    ngData[[ k ]], ngAdata[[ k ]], exData[[ k ]] ),
                          comp_stats )

    o <- stats[[ 1 ]]
    A <- stats[[ 2 ]]
    g <- stats[[ 3 ]]
    ng <- stats[[ 4 ]]
    ngA <- stats[[ 5 ]]
    ex <- stats[[ 6 ]]

    # prepare data for Gibrat and scaling variance plots
    bins[[ k ]] <- size_bins( as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO1match", ] ),
                              as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO1matchLag", ] ),
                              as.vector( poolData[[k]][ warmUp : nTsteps, "lnormO1grow", ] ),
                              bins = 2 * nBins, outLim = outLim )

    #
    # ------ Build statistics table ------
    #

    key.stats <- matrix( c( o$avg, A$avg, g$avg, ng$avg, ngA$avg, ex$avg,

                            o$sd / sqrt( nSize ), A$sd / sqrt( nSize ),
                            g$sd / sqrt( nSize ), ng$sd / sqrt( nSize ),
                            ngA$sd / sqrt( nSize ), ex$sd / sqrt( nSize ),

                            o$sd, A$sd, g$sd, ng$sd, ngA$sd, ex$sd,

                            o$subbo$b, A$subbo$b, g$subbo$b, ng$subbo$b,
                            ngA$subbo$b, ex$subbo$b,

                            o$subbo$a, A$subbo$a, g$subbo$a, ng$subbo$a,
                            ngA$subbo$a, ex$subbo$a,

                            o$subbo$m, A$subbo$m, g$subbo$m, ng$subbo$m,
                            ngA$subbo$m, ex$subbo$m,

                            o$jb$statistic, A$jb$statistic, g$jb$statistic,
                            ng$jb$statistic, ngA$jb$statistic, ex$jb$statistic,

                            o$jb$p.value, A$jb$p.value, g$jb$p.value,
                            ng$jb$p.value, ngA$jb$p.value, ex$jb$p.value,

                            o$ll$statistic, A$ll$statistic, g$ll$statistic,
                            ng$ll$statistic, ngA$ll$statistic, ex$ll$statistic,

                            o$ll$p.value, A$ll$p.value, g$ll$p.value,
                            ng$ll$p.value, ngA$ll$p.value, ex$ll$p.value,

                            o$ad$statistic, A$ad$statistic, g$ad$statistic,
                            ng$ad$statistic, ngA$ad$statistic, ex$ad$statistic,

                            o$ad$p.value, A$ad$p.value, g$ad$p.value,
                            ng$ad$p.value, ngA$ad$p.value, ex$ad$p.value,

                            o$ac$t1, A$ac$t1, g$ac$t1, ng$ac$t1,
                            ngA$ac$t1, ex$ac$t1,

                            o$ac$t2, A$ac$t2, g$ac$t2, ng$ac$t2,
                            ngA$ac$t2, ex$ac$t2 ),

                         ncol = 6, byrow = TRUE )
    colnames( key.stats ) <- c( "N.Output(log)", "N.Prod.(log)", "Output Gr.",
                                "N.Output Gr.", "N.Prod.Gr.", "Exit Rate")
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b",
                                " a", " m", "Jarque-Bera X2",
                                " (p-val.)", "Lilliefors D", " (p-val.)",
                                "Anderson-Darling A", " (p-val.)",
                                "autocorr. t-1", "autocorr. t-2" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ), cmar = 1.0, cex = 1.0 )
    title <- paste( "Pooled firm-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nFirms[[ k ]] * nSize ),
                                             " firms / Period = ", .( warmUp ), "-", .( nTsteps ), " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm1_pool.csv" ) )


    # ------ Gibrat law test plot ------

    plot_lin( bins[[ k ]]$sLagAvg, bins[[ k ]]$sAvg1,
              "log(normalized size of firms in t-1)",
              "log(normalized size of firms in t)",
              paste( "Gibrat law (", legends[ k ], ")" ), sector )

    # ------ Scaling variance plot ------

    plot_lin( bins[[ k ]]$sAvg2, bins[[ k ]]$gSD,
              "log(normalized size of firms)",
              "log(standard deviation of growth rate)",
              paste( "Scaling of variance of firm size (",
                     legends[ k ], ")" ), sector )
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

  # ------ Size distributions ( log size x rank )  ------

  plot_lognorm( szData, "Size", "Rank",
                "Pooled size (output) distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes )

  # ------ Growth rate distributions ( binned density x growth rate )  ------

  plot_laplace( gData, "Size growth rate", "Binned density",
                "Pooled size (output) growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( ngData, "Normalized size growth rate", "Binned density",
                "Pooled size (output) growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  plot_laplace( ngAdata, "Normalized productivity growth rate", "Binned density",
                "Pooled productivity growth rate distribution ( all experiments )",
                sector, outLim, nBins, legends, colors, lTypes, pTypes )

  # free memory
  rm( bins, poolData, szData, oData, Adata, gData, ngData, ngAdata, exData, svData )
  invisible( gc( verbose = FALSE ) )

  # Close plot file
  dev.off()

  #
  # ===== Do sensitivity analysis =====
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", outDir, "/", repName, "_firm1_MC_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", outDir, "/", repName, "_firm1_MC.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating MC reports...\n")

  for( k in 1 : nExp ){             # do for each experiment

    #
    # ------ Create MC statistics table ------
    #

    oMC <- AMC <- gMC <- ngMC <- ngAMC <- exMC <- list( )

    for( l in 1 : nSize ){          # for each MC run

      cat( " Experiment =", k, ", Monte Carlo run =", l, "\n")

      # ------ Update MC statistics lists ------

      oData <- logNA( sensData[[ k ]][ warmUp : nTsteps, "size1", , l ] )
      Adata <- logNA( sensData[[ k ]][ warmUp : nTsteps, "A1", , l ] )
      gData <- sensData[[ k ]][ warmUp : nTsteps,"growth1", , l ]
      ngData <- sensData[[ k ]][ warmUp : nTsteps,"normO1grow", , l ]
      ngAdata <- sensData[[ k ]][ warmUp : nTsteps,"normA1grow", , l ]
      exData <- as.numeric( is.na( sensData[[k]][ warmUp : nTsteps, "growth1", , l ] ) )

      # compute each variable statistics in parallel
      stats <- parLapplyLB( cl, list( oData, Adata, gData, ngData, ngAdata, exData ),
                            comp_stats )

      oMC[[l]] <- stats[[ 1 ]]
      AMC[[l]] <- stats[[ 2 ]]
      gMC[[l]] <- stats[[ 3 ]]
      ngMC[[l]] <- stats[[ 4 ]]
      ngAMC[[l]] <- stats[[ 5 ]]
      exMC[[l]] <- stats[[ 6 ]]
    }

    # ------ Compute MC statistics vectors ------

    # compute each variable statistics in parallel
    stats <- parLapplyLB( cl, list( oMC, AMC, gMC, ngMC, ngAMC, exMC ),
                          comp_MC_stats )

    o <- stats[[ 1 ]]
    A <- stats[[ 2 ]]
    g <- stats[[ 3 ]]
    ng <- stats[[ 4 ]]
    ngA <- stats[[ 5 ]]
    ex <- stats[[ 6 ]]

    # ------ Build statistics table ------

    key.stats <- matrix( c( o$avg$avg, A$avg$avg, g$avg$avg, ng$avg$avg,
                            ngA$avg$avg, ex$avg$avg,

                            o$se$avg, A$se$avg, g$se$avg, ng$se$avg,
                            ngA$se$avg, ex$se$avg,

                            o$sd$avg, A$sd$avg, g$sd$avg, ng$sd$avg,
                            ngA$sd$avg, ex$sd$avg,

                            o$avg$subbo$b, A$avg$subbo$b, g$avg$subbo$b,
                            ng$avg$subbo$b, ngA$avg$subbo$b, ex$avg$subbo$b,

                            o$se$subbo$b, A$se$subbo$b, g$se$subbo$b,
                            ng$se$subbo$b, ngA$se$subbo$b, ex$se$subbo$b,

                            o$sd$subbo$b, A$sd$subbo$b, g$sd$subbo$b,
                            ng$sd$subbo$b, ngA$sd$subbo$b, ex$sd$subbo$b,

                            o$avg$subbo$a, A$avg$subbo$a, g$avg$subbo$a,
                            ng$avg$subbo$a, ngA$avg$subbo$a, ex$avg$subbo$a,

                            o$se$subbo$a, A$se$subbo$a, g$se$subbo$a,
                            ng$se$subbo$a, ngA$se$subbo$a, ex$se$subbo$a,

                            o$sd$subbo$a, A$sd$subbo$a, g$sd$subbo$a,
                            ng$sd$subbo$a, ngA$sd$subbo$a, ex$sd$subbo$a,

                            o$avg$subbo$m, A$avg$subbo$m, g$avg$subbo$m,
                            ng$avg$subbo$m, ngA$avg$subbo$m, ex$avg$subbo$m,

                            o$se$subbo$m, A$se$subbo$m, g$se$subbo$m,
                            ng$se$subbo$m, ngA$se$subbo$m, ex$se$subbo$m,

                            o$sd$subbo$m, A$sd$subbo$m, g$sd$subbo$m,
                            ng$sd$subbo$m, ngA$sd$subbo$m, ex$sd$subbo$m,

                            o$avg$ac$t1, A$avg$ac$t1, g$avg$ac$t1,
                            ng$avg$ac$t1, ngA$avg$ac$t1, ex$avg$ac$t1,

                            o$se$ac$t1, A$se$ac$t1, g$se$ac$t1,
                            ng$se$ac$t1, ngA$se$ac$t1, ex$se$ac$t1,

                            o$sd$ac$t1, A$sd$ac$t1, g$sd$ac$t1,
                            ng$sd$ac$t1, ngA$sd$ac$t1, ex$sd$ac$t1,

                            o$avg$ac$t2, A$avg$ac$t2, g$avg$ac$t2,
                            ng$avg$ac$t2, ngA$avg$ac$t2, ex$avg$ac$t2,

                            o$se$ac$t2, A$se$ac$t2, g$se$ac$t2,
                            ng$se$ac$t2, ngA$se$ac$t2, ex$se$ac$t2,

                            o$sd$ac$t2, A$sd$ac$t2, g$sd$ac$t2,
                            ng$sd$ac$t2, ngA$sd$ac$t2, ex$sd$ac$t2 ),

                         ncol = 6, byrow = TRUE )
    colnames( key.stats ) <- c( "Output(log)", "Prod.(log)", "Output Gr.",
                                "N.Output Gr.", "N.Prod.Gr.", "Exit Rate")
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b",
                                " (s.e.)", " (s.d.)", "Subbotin a", " (s.e.)",
                                " (s.d.)", "Subbotin m", " (s.e.)", " (s.d.)",
                                "autocorr. t-1", " (s.e.)",  " (s.d.)",
                                "autocorr. t-2", " (s.e.)",  " (s.d.)" )

    textplot( formatC( key.stats, digits = sDigits, format = "g" ), cmar = 1.0, cex = 1.0 )
    title <- paste( "Monte Carlo firm-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nFirms[[ k ]] ), " firms / MC runs = ", nSize,
                                          " / Period = ", .( warmUp ), "-", .( nTsteps ), " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, quote = FALSE,
               paste0( folder, "/", outDir, "/", repName, "", k, "_firm1_MC.csv" ) )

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
