#******************************************************************
#
# ---------- K+S 2010 LSD Firms distribution analysis -----------
#
#******************************************************************

#******************************************************************
#
# ------------ Read Monte Carlo experiment files ----------------
#
#******************************************************************

folder   <- "data"                    # data files folder
baseName <- "Sim1"                    # data files base name (same as .lsd file)
nExp <- 1                             # number of experiments (partially build)
iniDrop <- 0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)

expVal <- c( "Fordism", "Competitive", "JEDC2010/25K" )  # case parameter values

# Firm-level variables to use
firmVar <- c( "_A1", "_A1scr", "_size1", "_growth1", "_S1", "_growthS1" )
addFirmVar <- c( "normO1", "normA1", "normO1grow", "normA1grow", "normS1", "normS1grow" )
sector <- "( Capital-goods sector )"


# ==== Log start mark ====

cat( "\nK+S 2010 LSD Statistical Analysis - FIRM LEVEL - SECTOR 1\n=========================================================\n" )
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

cat( " Folder =", folder, "\n" )
cat( " Base name =", baseName, "\n" )
cat( " Number of experiments =", nExp, "\n" )
cat( " Initial time steps to drop =", iniDrop, "\n" )
cat( " Time steps to keep =", nKeep, "\n" )


# ==== Process LSD result files ====

# Package with LSD interface functions
library( abind, verbose = FALSE, quietly = TRUE )
library( LSDinterface, verbose = FALSE, quietly = TRUE )

# Lists to hold data
sensData <- list()  # 4D Monte Carlo data
poolData <- list()  # 3D Monte Carlo data
Adata <- list()  # average data
Sdata <- list()  # standard deviation data
Mdata <- list()  # maximum data
mdata <- list()  # minimum data

for(k in 1 : nExp){
  # Experiment k

  # ---- Read data files ----

  # Get file names
  if( nExp > 1 ){
    myFiles <- list.files(path = folder, pattern = paste0( baseName, "", k, "_[0-9]+.res"),
                          full.names = TRUE )
  }else{
    myFiles <- list.files(path = folder, pattern = paste0( baseName, "_[0-9]+.res"),
                          full.names = TRUE )
  }

  cat( "\nData files: ", myFiles, "\n\n" )

  # Determine the Monte Carlo sample size
  nSize  <- length( myFiles )
  # Get data set details from first file
  dimData <- info.dimensions.lsd( myFiles[ 1 ] )
  nTsteps <- dimData$tSteps
  origNvar <- dimData$nVars
  labVar <- dimData$varNames

  cat( "Number of MC cases: ", nSize, "\n" )
  cat( "Number of periods: ", nTsteps, "\n" )
  nTsteps <- nTsteps - iniDrop
  if( nKeep != -1 )
    nTsteps <- min( nKeep, nTsteps )
  cat( "Number of used periods: ", nTsteps, "\n" )
  cat( "Number of variables: ", origNvar, "\n\n" )

  cat( "Reading data from files...\n\n" )

  # Read data from text files and format it as 4D array with labels
  dataSet <- read.4d.lsd( myFiles, col.names = firmVar, skip = iniDrop, nrows= nKeep )
  nFirms <- dim( dataSet )[ 3 ]         # total number of firms (instances)

  cat( "Number of firms: ", nFirms, "\n\n" )
  cat( "Organizing and saving formatted data...\n\n" )

  # ------ Add new variables to data set ------

  # Add new variables (not in LSD files) names
  nFirmVarOrig <- length( firmVar )     # original number of variables
  nFirmVarNew <- length( addFirmVar )   # number of new variables to add
  newFirmVar <- append( name.nice.lsd( firmVar ), addFirmVar ) # new label set
  nVar <- length( newFirmVar )          # number of variables (firm-level)

  # Increase array size to allow for new variables
  dataSet <- abind( dataSet, array( as.numeric(NA),
                                    dim = c( nTsteps, nFirmVarNew,
                                             nFirms, nSize ) ),
                    along = 2, use.first.dimnames = TRUE )
  dimnames( dataSet )[[ 2 ]] <- newFirmVar

  # Compute values for new variables, preventing infinite values
  for( m in 1 : nSize )                 # for all MC samples (files)
    for( j in 1 : nFirms )              # all firms (instances)
      for( i in 1 : nTsteps ){          # and all time steps

        # Take care of entrants' first value to NA to avoid atifacts in statistics
        if( dataSet[ i, "size1", j, m ] == 0 )
          dataSet[ i, , j, m ] <- rep( NA, nVar )

        # Normalization of key variables using the period average size
        mean <- mean( dataSet[ i, "size1", , m ], rm.na = TRUE )
        if( is.finite ( mean ) && mean != 0 )
          dataSet[ i, "normO1", j, m ] <- dataSet[ i,"size1", j, m ] / mean
        else
          dataSet[ i, "normO1", j, m ] <- NA
        mean <- mean( dataSet[ i, "A1p", , m ], rm.na = TRUE )
        if( is.finite ( mean ) && mean != 0 )
          dataSet[ i, "normA1", j, m ] <- dataSet[ i, "A1p", j, m ] / mean
        else
          dataSet[ i, "normA1", j, m ] <- NA
        mean <- mean( dataSet[ i, "S1", , m ], rm.na = TRUE )
        if( is.finite ( mean ) && mean != 0 )
          dataSet[ i, "normS1", j, m ] <- dataSet[ i, "S1", j, m ] / mean
        else
          dataSet[ i, "normS1", j, m ] <- NA

        # Growth rates are calculated only from 2nd period and for non-entrant firms
        if( i > 1 )
          if( ! is.na( dataSet[ i - 1, "size1", j, m ] ) ){

            # Size, normalized sales and productivity growth
            dataSet[ i, "normO1grow", j, m ] <- log( dataSet[ i, "normO1", j, m ] ) -
                                                log( dataSet[ i - 1, "normO1", j, m ] )
            dataSet[ i, "normA1grow", j, m ] <- log( dataSet[ i, "normA1", j, m ] ) -
                                                log( dataSet[ i - 1, "normA1", j, m ] )
            dataSet[ i, "normS1grow", j, m ] <- log( dataSet[ i, "normS1", j, m ] ) -
                                                log( dataSet[ i - 1, "normS1", j, m ] )
            if( is.infinite( dataSet[ i, "normO1grow", j, m ] ) )
              dataSet[ i, "normO1grow", j, m ] <- NA
            if( is.infinite( dataSet[ i, "normA1grow", j, m ] ) )
              dataSet[ i, "normA1grow", j, m ] <- NA
            if( is.infinite( dataSet[ i, "normS1grow", j, m ] ) )
              dataSet[ i, "normS1grow", j, m ] <- NA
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

  # Save the 4D and 3D data in list
  sensData[[ k ]] <- dataSet
  poolData[[ k ]] <- pool

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( pool, rows = 3, cols = 2 )

  # Insert a firm number column
  firm <- as.integer( rownames( stats$avg ) )
  Adata[[ k ]] <- as.data.frame( cbind( firm, stats$avg ) )
  Sdata[[ k ]] <- as.data.frame( cbind( firm, stats$sd ) )
  Mdata[[ k ]] <- as.data.frame( cbind( firm, stats$max ) )
  mdata[[ k ]] <- as.data.frame( cbind( firm, stats$min ) )

  # Write to the disk as (European) CSV files for Excel
  write.csv( Adata[[ k ]], paste0( folder, "/", baseName, "", k, "_firm1_avg.csv" ),
             row.names = FALSE )
  write.csv( Sdata[[ k ]], paste0( folder, "/", baseName, "", k, "_firm1_sd.csv" ),
             row.names = FALSE )
  write.csv( Mdata, paste0( folder, "/", baseName, "", k, "_firm1_max.csv" ),
             row.names = FALSE )
  write.csv( mdata[[ k ]], paste0( folder, "/", baseName, "", k, "_firm1_min.csv" ),
             row.names = FALSE )

  # Clean temp variables
  rm( dataSet, pool, stats, firm )
}


#******************************************************************
#
# --------------------- Plot statistics -------------------------
#
#******************************************************************

# ====== User parameters ======

CI     <- 0.95   # desired confidence interval
nBins  <- 16     # number of bins to use in histograms
outLim <- 1      # outlier limit for growth rates (absolute)
warmUp <- 300    # number of "warm-up" runs

plotRows <- 1    # number of plots per row in a page
plotCols <- 1  	 # number of plots per column in a page
plotW <- 12      # plot window width
plotH <- 8       # plot window height
raster <- FALSE  # raster or vector plots
res <- 600       # resolution of raster mode (in dpi)

# Colors assigned to each experiment's lines in graphics
colors <- c("blue", "green", "black", "yellow", "orange", "brown", "red")
#colors <- c("green", "blue", "black", "red")


# ====== External support functions & definitions ======

if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-LSD-Support-functions.R" )
# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, adf.test, colSds
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats


# ====== Support stuff ======

# Generate fancy labels
legends <- vector()
for(k in 1 : nExp){
  if( is.na( expVal[k]) || expVal[k] == "" )
    legends[k] <- paste( "Case", k )
  else
    legends[k] <- expVal[k]
}


# ====== Main code ======

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  #
  # ====== Do pooled analysis ======
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", baseName, "_firm1_pool_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", baseName, "_firm1_pool.pdf" ),
         width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }
  options( scipen = 5 )                               # max 5 digits

  cat( "Processing cases and generating pooled reports...\n")

  for( k in 1 : nExp ){

    # ------ Create data & statistics vectors ------

    szData <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps,"size1", ] ) )
    Sdata <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps,"A1p", ] ) )
    Adata <- as.vector( logNA( poolData[[k]][ warmUp : nTsteps,"S1", ] ) )
    gData <- as.vector( poolData[[k]][ warmUp : nTsteps,"growth1", ] )
    gSdata <- as.vector( poolData[[k]][ warmUp : nTsteps,"growthS1", ] )
    ngData <- as.vector( poolData[[k]][ warmUp : nTsteps,"normO1grow", ] )
    ngAdata <- as.vector( poolData[[k]][ warmUp : nTsteps,"normA1grow", ] )
    ngSdata <- as.vector( poolData[[k]][ warmUp : nTsteps,"normS1grow", ] )
    exData <- as.vector( as.numeric( is.na( poolData[[k]][ warmUp : nTsteps,"growth1", ] ) ) )

    szData <- szData[ ! is.na( szData ) ]
    Sdata <- Sdata[ ! is.na( Sdata ) ]
    Adata <- Adata[ ! is.na( Adata ) ]
    gData <- gData[ ! is.na( gData ) ]
    gSdata <- gSdata[ ! is.na( gSdata ) ]
    ngData <- ngData[ ! is.na( ngData ) ]
    ngAdata <- ngAdata[ ! is.na( ngAdata ) ]
    ngSdata <- ngSdata[ ! is.na( ngSdata ) ]
    exData <- exData[ ! is.na( exData ) ]

    sz <- comp_stats( szData )
    S <- comp_stats( Sdata )
    A <- comp_stats( Adata )
    g <- comp_stats( gData )
    gS <- comp_stats( gSdata )
    ng <- comp_stats( ngData )
    ngA <- comp_stats( ngAdata )
    ngS <- comp_stats( ngSdata )
    ex <- comp_stats( exData )

    # ------ Build statistics table ------

    key.stats <- matrix( c( sz$avg, S$avg, A$avg, g$avg, gS$avg, ng$avg, ngS$avg, ngA$avg, ex$avg,

                            sz$sd / sqrt( nSize ), S$sd / sqrt( nSize ), A$sd / sqrt( nSize ),
                            g$sd / sqrt( nSize ), gS$sd / sqrt( nSize ), ng$sd / sqrt( nSize ),
                            ngS$sd / sqrt( nSize ), ngA$sd / sqrt( nSize ), ex$sd / sqrt( nSize ),

                            sz$sd, S$sd, A$sd, g$sd, gS$sd, ng$sd, ngS$sd, ngA$sd, ex$sd,

                            sz$subbo$b, S$subbo$b, A$subbo$b, g$subbo$b, gS$subbo$b, ng$subbo$b,
                            ngS$subbo$b, ngA$subbo$b, ex$subbo$b,

                            sz$subbo$a, S$subbo$a, A$subbo$a, g$subbo$a, gS$subbo$a, ng$subbo$a,
                            ngS$subbo$a, ngA$subbo$a, ex$subbo$a,

                            sz$subbo$m, S$subbo$m, A$subbo$m, g$subbo$m, gS$subbo$m, ng$subbo$m,
                            ngS$subbo$m, ngA$subbo$m, ex$subbo$m,

                            sz$jb$statistic, S$jb$statistic, A$jb$statistic, g$jb$statistic, gS$jb$statistic,
                            ng$jb$statistic, ngS$jb$statistic, ngA$jb$statistic, ex$jb$statistic,

                            sz$jb$p.value, S$jb$p.value, A$jb$p.value, g$jb$p.value, gS$jb$p.value,
                            ng$jb$p.value, ngS$jb$p.value, ngA$jb$p.value, ex$jb$p.value,

                            sz$ll$statistic, S$ll$statistic, A$ll$statistic, g$ll$statistic, gS$ll$statistic,
                            ng$ll$statistic, ngS$ll$statistic, ngA$ll$statistic, ex$ll$statistic,

                            sz$ll$p.value, S$ll$p.value, A$ll$p.value, g$ll$p.value, gS$ll$p.value,
                            ng$ll$p.value, ngS$ll$p.value, ngA$ll$p.value, ex$ll$p.value,

                            sz$ad$statistic, S$ad$statistic, A$ad$statistic, g$ad$statistic, gS$ad$statistic,
                            ng$ad$statistic, ngS$ad$statistic, ngA$ad$statistic, ex$ad$statistic,

                            sz$ad$p.value, S$ad$p.value, A$ad$p.value, g$ad$p.value, gS$ad$p.value,
                            ng$ad$p.value, ngS$ad$p.value, ngA$ad$p.value, ex$ad$p.value,

                            sz$ac$t1, S$ac$t1, A$ac$t1, g$ac$t1, gS$ac$t1, ng$ac$t1, ngS$ac$t1,
                            ngA$ac$t1, ex$ac$t1,

                            sz$ac$t2, S$ac$t2, A$ac$t2, g$ac$t2, gS$ac$t2, ng$ac$t2, ngS$ac$t2,
                            ngA$ac$t2, ex$ac$t2 ),

                         ncol = 9, byrow = TRUE )
    colnames( key.stats ) <- c( "Output (log)", "Sales (log)", "Prod. (log)", "Output GR", "Sales GR",
                                "N.Output GR", "N.Sales GR", "N.Prod.GR", "Exit rate")
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b", " a", " m", "Jarque-Bera X2",
                                " (p-val.)", "Lilliefors D", " (p-val.)", "Anderson-Darling A", " (p-val.)",
                                "autocorr. t-1", "autocorr. t-2" )

    textplot( format( round( key.stats, digits = 3 ), nsmall = 3 ), cmar = 1.0, cex = 0.85 )
    title <- paste( "Pooled firm-level statistics (", legends[k], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nFirms * nSize ),
                                             " firms / Period = ", .( warmUp ), "-", .( nTsteps ), " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, paste0( folder, "/", baseName, "", k, "_firm1_pool.csv" ) )

    # ------ Size and productivity  distributions ( log binned density x variable in level )  ------

    plot_norm( szData, "log(Size)", "log(Binned Density)",
               paste( "Pooled size (output) (", legends[ k ], ")"), sector, 0, nBins )

    plot_norm( Sdata, "log(Size)", "log(Binned Density)",
               paste( "Pooled size (sales) (", legends[ k ], ")"), sector, 0, nBins )

    plot_norm( Adata, "log(Productivity)", "log(Binned Density)",
               paste( "Pooled productivity (", legends[ k ], ")"), sector, 0, nBins )

    # ------ Size distributions ( log size x log rank )  ------

    plot_lognorm( exp( szData ), "log(Size)", "log(Rank)",
                  paste( "Pooled size (output) distribution (", legends[ k ], ")"), sector)

    plot_lognorm( exp( Sdata ), "log(Size)", "log(Rank)",
                  paste( "Pooled size (sales) distribution (", legends[ k ], ")"), sector)

    plot_lognorm( poolData[[ k ]][ warmUp : nTsteps,"normO1", ], "log(Normalized size)", "log(Rank)",
                  paste( "Pooled normalized size (output) distribution (", legends[ k ], ")"), sector)

    plot_lognorm( poolData[[ k ]][ warmUp : nTsteps,"normS1", ], "log(Normalized size)", "log(Rank)",
                  paste( "Pooled normalized size (sales) distribution (", legends[ k ], ")"), sector)

    # ------ Growth rate distributions ( log binned density x growth rate )  ------

    plot_laplace( gData, "Size (output) growth rate", "log(Binned density)",
                  paste( "Pooled size (output) growth rate (", legends[ k ], ")"),
                  sector, outLim, nBins )

    plot_laplace( gSdata, "Size growth (sales) rate", "log(Binned density)",
                  paste( "Pooled size (sales) growth rate (", legends[ k ], ")"),
                  sector, outLim, nBins )

    plot_laplace( ngData, "Normalized size (output) growth rate", "log(Binned Density)",
                  paste( "Pooled normalized size (output) growth rate (", legends[ k ], ")"),
                  sector, outLim, nBins )

    plot_laplace( ngSdata, "Normalized size (sales) growth rate", "log(Binned Density)",
                  paste( "Pooled normalized size (sales) growth rate (", legends[ k ], ")"),
                  sector, outLim, nBins )

    plot_laplace( ngAdata, "Normalized productivity growth rate", "log(Binned Density)",
                  paste( "Pooled normalized productivity growth rate (", legends[ k ], ")"),
                  sector, outLim, nBins )
  }

  # Close plot file
  dev.off()

  #
  # ===== Do sensitivity analysis =====
  #

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", baseName, "_firm1_sens_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf(paste0( folder, "/", baseName, "_firm1_sens.pdf" ),
        width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }
  options( scipen = 5 )                               # max 5 digits

  cat( "\nProcessing cases and generating sensitivity reports...\n")

  for( k in 1 : nExp ){             # do for each experiment

    # ------ Create MC statistics lists ------

    szMC <- AMC <- SMC <- gMC <- gSMC <- ngMC <- ngAMC <- ngSMC <- exMC <- list( )

    for( l in 1 : nSize ){          # for each MC run

      cat( " Monte Carlo run =", l, "\n")

      # ------ Update MC statistics lists ------

      szMC[[l]] <- comp_stats( logNA( sensData[[k]][ warmUp : nTsteps, "size1", , l ] ) )
      SMC[[l]] <- comp_stats( logNA( sensData[[k]][ warmUp : nTsteps, "A1p", , l ] ) )
      AMC[[l]] <- comp_stats( logNA( sensData[[k]][ warmUp : nTsteps, "S1", , l ] ) )
      gMC[[l]] <- comp_stats( sensData[[k]][ warmUp : nTsteps,"growth1", , l ] )
      gSMC[[l]] <- comp_stats( sensData[[k]][ warmUp : nTsteps, "growthS1", , l ] )
      ngMC[[l]] <- comp_stats( sensData[[k]][ warmUp : nTsteps, "normO1grow", , l ] )
      ngAMC[[l]] <- comp_stats( sensData[[k]][ warmUp : nTsteps, "normA1grow", , l ] )
      ngSMC[[l]] <- comp_stats( sensData[[k]][ warmUp : nTsteps, "normS1grow", , l ] )
      exMC[[l]] <- comp_stats( as.numeric( is.na( sensData[[k]][ warmUp : nTsteps, "growth1", , l ] ) ) )
    }

    # ------ Compute MC statistics vectors ------

    sz <- comp_MC_stats( szMC )
    S <- comp_MC_stats( SMC )
    A <- comp_MC_stats( AMC )
    g <- comp_MC_stats( gMC )
    gS <- comp_MC_stats( gSMC )
    ng <- comp_MC_stats( ngMC )
    ngA <- comp_MC_stats( ngAMC )
    ngS <- comp_MC_stats( ngSMC )
    ex <- comp_MC_stats( exMC )

    # ------ Build statistics table ------

    key.stats <- matrix( c( sz$avg$avg, S$avg$avg, A$avg$avg, g$avg$avg, gS$avg$avg, ng$avg$avg,
                            ngS$avg$avg, ngA$avg$avg, ex$avg$avg,

                            sz$se$avg, S$se$avg, A$se$avg, g$se$avg, gS$se$avg, ng$se$avg,
                            ngS$se$avg, ngA$se$avg, ex$se$avg,

                            sz$sd$avg, S$sd$avg, A$sd$avg, g$sd$avg, gS$sd$avg, ng$sd$avg,
                            ngS$sd$avg, ngA$sd$avg, ex$sd$avg,

                            sz$avg$subbo$b, S$avg$subbo$b, A$avg$subbo$b, g$avg$subbo$b,
                            gS$avg$subbo$b, ng$avg$subbo$b, ngS$avg$subbo$b, ngA$avg$subbo$b,
                            ex$avg$subbo$b,

                            sz$se$subbo$b, S$se$subbo$b, A$se$subbo$b, g$se$subbo$b,
                            gS$se$subbo$b, ng$se$subbo$b, ngS$se$subbo$b, ngA$se$subbo$b,
                            ex$se$subbo$b,

                            sz$sd$subbo$b, S$sd$subbo$b, A$sd$subbo$b, g$sd$subbo$b,
                            gS$sd$subbo$b, ng$sd$subbo$b, ngS$sd$subbo$b, ngA$sd$subbo$b,
                            ex$sd$subbo$b,

                            sz$avg$subbo$a, S$avg$subbo$a, A$avg$subbo$a, g$avg$subbo$a,
                            gS$avg$subbo$a, ng$avg$subbo$a, ngS$avg$subbo$a, ngA$avg$subbo$a,
                            ex$avg$subbo$a,

                            sz$se$subbo$a, S$se$subbo$a, A$se$subbo$a, g$se$subbo$a,
                            gS$se$subbo$a, ng$se$subbo$a, ngS$se$subbo$a, ngA$se$subbo$a,
                            ex$se$subbo$a,

                            sz$sd$subbo$a, S$sd$subbo$a, A$sd$subbo$a, g$sd$subbo$a,
                            gS$sd$subbo$a, ng$sd$subbo$a, ngS$sd$subbo$a, ngA$sd$subbo$a,
                            ex$sd$subbo$a,

                            sz$avg$subbo$m, S$avg$subbo$m, A$avg$subbo$m, g$avg$subbo$m,
                            gS$avg$subbo$m, ng$avg$subbo$m, ngS$avg$subbo$m, ngA$avg$subbo$m,
                            ex$avg$subbo$m,

                            sz$se$subbo$m, S$se$subbo$m, A$se$subbo$m, g$se$subbo$m,
                            gS$se$subbo$m, ng$se$subbo$m, ngS$se$subbo$m, ngA$se$subbo$m,
                            ex$se$subbo$m,

                            sz$sd$subbo$m, S$sd$subbo$m, A$sd$subbo$m, g$sd$subbo$m,
                            gS$sd$subbo$m, ng$sd$subbo$m, ngS$sd$subbo$m, ngA$sd$subbo$m,
                            ex$sd$subbo$m,

                            sz$avg$ac$t1, S$avg$ac$t1, A$avg$ac$t1, g$avg$ac$t1, gS$avg$ac$t1,
                            ng$avg$ac$t1, ngS$avg$ac$t1, ngA$avg$ac$t1, ex$avg$ac$t1,

                            sz$se$ac$t1, S$se$ac$t1, A$se$ac$t1, g$se$ac$t1, gS$se$ac$t1,
                            ng$se$ac$t1, ngS$se$ac$t1, ngA$se$ac$t1, ex$se$ac$t1,

                            sz$sd$ac$t1, S$sd$ac$t1, A$sd$ac$t1, g$sd$ac$t1, gS$sd$ac$t1,
                            ng$sd$ac$t1, ngS$sd$ac$t1, ngA$sd$ac$t1, ex$sd$ac$t1,

                            sz$avg$ac$t2, S$avg$ac$t2, A$avg$ac$t2, g$avg$ac$t2, gS$avg$ac$t2,
                            ng$avg$ac$t2, ngS$avg$ac$t2, ngA$avg$ac$t2, ex$avg$ac$t2,

                            sz$se$ac$t2, S$se$ac$t2, A$se$ac$t2, g$se$ac$t2, gS$se$ac$t2,
                            ng$se$ac$t2, ngS$se$ac$t2, ngA$se$ac$t2, ex$se$ac$t2,

                            sz$sd$ac$t2, S$sd$ac$t2, A$sd$ac$t2, g$sd$ac$t2, gS$sd$ac$t2,
                            ng$sd$ac$t2, ngS$sd$ac$t2, ngA$sd$ac$t2, ex$sd$ac$t2 ),

                         ncol = 9, byrow = TRUE )
    colnames( key.stats ) <- c( "Output (log)", "Sales (log)", "Prod. (log)", "Output GR", "Sales GR",
                                "N.Output GR", "N.Sales GR", "N.Prod.GR", "Exit rate")
    rownames( key.stats ) <- c( "average", " (s.e.)", " (s.d.)", "Subbotin b", " (s.e.)", " (s.d.)",
                                "Subbotin a", " (s.e.)",  " (s.d.)", "Subbotin m", " (s.e.)", " (s.d.)",
                                "autocorr. t-1", " (s.e.)",  " (s.d.)", "autocorr. t-2", " (s.e.)",  " (s.d.)" )

    textplot( format( round( key.stats, digits = 3 ), nsmall = 3 ), cmar = 1.0, cex = 0.85 )
    title <- paste( "Monte Carlo firm-level statistics (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( Sample size = ", .( nFirms ), " firms / MC runs = ", nSize,
                                          " / Period = ", .( warmUp ), "-", .( nTsteps ), " )" ) ) ),
                      sector, sep ="\n" )
    title( main = title, sub = subTitle )

    # Write table to the disk as CSV file for Excel
    write.csv( key.stats, paste0( folder, "/", baseName, "", k, "_firm1_sens.csv" ) )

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
  cat( "\n", as.character( Sys.time( ) ), "-> Releasing resources...\n\n" )
  totalTime <- proc.time( ) - startTime
  print( totalTime )
  # Close PDF plot file
  dev.off()
})
