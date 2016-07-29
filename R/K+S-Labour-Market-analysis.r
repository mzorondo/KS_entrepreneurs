#******************************************************************
#
# ------------ K+S Labor Market Statistical Analysis ------------
#
#******************************************************************

#******************************************************************
#
# ------------ Read Monte Carlo experiment files ----------------
#
#******************************************************************

folder   <- "data"                    # data files folder
baseName <- "Sim"                     # data files base name (same as .lsd file)
nExp <- 4                             # number of experiments (partially build)
iniDrop <- 0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)

expVal <- c( "Fordist", "Competitive 1", "Competitive 2", "Competitive 3" )  # case parameter values

# Aggregated variables to use
logVars <- c( "GDP", "EItot", "SItot", "Ntot", "dNtot", "Qtot1", "Qtot2",
              "Creal", "Ir", "Debtot1", "Debtot2", "Pitot1", "Pitot2",
              "Wtot1", "Wtot2","w", "rw", "wMaxEmp", "wMinEmp", "wMinPolicy",
              "woAvg2", "wrAvg", "wsAvg", "Am", "Am1", "Am2", "G", "Tax",
              "Def", "Deb", "Stot1", "Stot2" )
aggrVars <- append( logVars, c( "diff_GDP", "LD", "LS", "LD1tot", "LD2tot", "LD1dtot",
                                "LD2dtot", "V", "Lentry", "Lexit", "tenure",
                                "U", "Ushort", "wGini", "wSD", "diff_w", "ppi",
                                "cpi", "diff_cpi", "d_Am", "A_sd", "next1",
                                "next2", "Mutot", "DefonGDP", "DebonGDP", "H1",
                                "H2", "N2lI", "N2hI", "N2lEI", "N2hEI", "DF1",
                                "DF2" ) )

# Variables to test for stationarity and ergodicity
statErgo.vars <- c( "diff_GDP", "d_Am", "diff_w", "wSD", "V", "U",
                    "wGini", "Mutot", "H1", "H2" )


# ==== Log start mark ====

cat( "\nK+S Labor Market Statistical Analysis - AGGREGATE LEVEL\n=======================================================\n" )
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
mcData <- list()  # 3D Monte Carlo data
Adata <- list()  # average data
Sdata <- list()  # standard deviation data
Mdata <- list()  # maximum data
mdata <- list()  # minimum data

# ---- Read data files ----

for( k in 1 : nExp ){
  # Experiment k

  # Get file names
  if( nExp > 1 )
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "", k, "_[0-9]+.res" ),
                           full.names = TRUE )
  else
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_[0-9]+.res" ),
                           full.names = TRUE )

  cat( "\nData files: ", myFiles, "\n\n" )

  # Determine the Monte Carlo sample size
  nSize  <- length( myFiles )
  # Get data set details from first file
  dimData <- info.dimensions.lsd( myFiles[ 1 ] )
  nTsteps <- dimData$tSteps
  nVar <- dimData$nVars

  cat( "Number of MC cases: ", nSize, "\n" )
  cat( "Number of periods: ", nTsteps, "\n" )
  nTsteps <- nTsteps - iniDrop
  if( nKeep != -1 )
    nTsteps <- min( nKeep, nTsteps )
  cat( "Number of used periods: ", nTsteps, "\n" )
  cat( "Number of variables: ", nVar, "\n\n" )

  cat( "Reading data from files...\n\n" )

  # Read data from text files and format it as a 3D array with labels
  mcData[[ k ]] <- read.3d.lsd( myFiles, aggrVars, skip = iniDrop, nrows= nKeep )

  cat( "Organizing and saving formatted data...\n\n" )

  # Compute Monte Carlo averages and std. deviation and store in 2D arrrays
  stats <- info.stats.lsd( mcData[[ k ]] )

  # Insert a t column
  t <- as.integer( rownames( stats$avg ) )
  Adata[[ k ]] <- as.data.frame( cbind( t, stats$avg ) )
  Sdata[[ k ]] <- as.data.frame( cbind( t, stats$sd ) )
  Mdata[[ k ]] <- as.data.frame( cbind( t, stats$max ) )
  mdata[[ k ]] <- as.data.frame( cbind( t, stats$min ) )

  # Write to the disk as (European) CSV files for Excel
  write.csv( Adata[[ k ]], paste0( folder, "/", baseName, "", k, "_aggr_avg.csv" ),
             row.names = FALSE )
  write.csv( Sdata[[ k ]], paste0( folder, "/", baseName, "", k, "_aggr_sd.csv" ),
             row.names = FALSE )
  write.csv( Mdata[[ k ]], paste0( folder, "/", baseName, "", k, "_aggr_max.csv" ),
             row.names = FALSE )
  write.csv( mdata[[ k ]], paste0( folder, "/", baseName, "", k, "_aggr_min.csv" ),
             row.names = FALSE )

  # Clean temp variables
  rm( stats, t )
}

#******************************************************************
#
# --------------------- Plot statistics -------------------------
#
#******************************************************************

# ===================== User parameters =========================

bCase     <- 1      # experiment to be used as base case
CI        <- 0.95   # desired confidence interval
N2        <- 200    # number of firms in sector 2
warmUpPlot<- 100    # number of "warm-up" runs for plots
warmUpStat<- 300    # warm-up runs to evaluate all statistics
lowP      <- 6      # bandpass filter minimum period
highP     <- 32     # bandpass filter maximum period
bpfK      <- 12     # bandpass filter order
lags      <- 4      # lags to analyze

transMk   <- 100 #-1     # regime transition mark after warm-up (-1:none)
plotRows  <- 1      # number of plots per row in a page
plotCols  <- 1  	  # number of plots per column in a page
plotW     <- 12     # plot window width
plotH     <- 8      # plot window height
raster    <- FALSE  # raster or vector plots
res       <- 600    # resolution of raster mode (in dpi)

# Colors assigned to each experiment's lines in graphics
colors <- c( "black", "blue", "green", "red", "yellow", "orange", "brown" )


# ====== External support functions & definitions ======

if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-LSD-Support-functions.R" )
if( ! exists( "save.response.lsd", mode = "function" ) )     # already loaded?
  source( "LSDsensitivity.R" )
# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, hpfilter, adf.test
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot, colSds
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats, plot_lists
# !diagnostics suppress = twoord.plot, abs_max, plot_xy, lm_outl, ergodicity.tests


# ==== Support stuff ====

# Generate fancy labels
legends <- vector()
for(k in 1 : nExp){
  if( is.na( expVal[k]) || expVal[k] == "" )
    legends[k] <- paste( "Case", k )
  else
    legends[k] <- expVal[k]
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

# Create vectors and lists to hold the Monte Carlo results
gdp.growth <- cReal.growth <- iR.growth <- Am.growth <-
  rw.growth <- gdp.sd <- cReal.sd <- iR.sd <- Am.sd <-
  rw.sd <- vector(mode = "numeric", length = nSize)
gdp.gdp.pval <- cReal.gdp.pval <- iR.gdp.pval <- Am.gdp.pval <-
  rw.gdp.pval <- totDeb.gdp.pval <- liqSale.gdp.pval <- bankrup.gdp.pval <-
  EItot.gdp.pval <- dNtot.gdp.pval <- Mutot.gdp.pval <- U.gdp.pval <-
  V.gdp.pval <- Lentry.gdp.pval <- Lexit.gdp.pval <-
  vector(mode = "numeric", length = nExp)
gdp.adf <- cReal.adf <- iR.adf <- Am.adf <- rw.adf<-
  gdp.bpf.adf <- cReal.bpf.adf <- iR.bpf.adf <- Am.bpf.adf <-
  rw.bpf.adf<- gdp.gdp <- cReal.gdp <- iR.gdp <- Am.gdp <-
  rw.gdp <- totDeb.gdp <- liqSale.gdp <- bankrup.gdp <- EItot.gdp <-
  dNtot.gdp <- Mutot.gdp <- U.gdp <- V.gdp <- Lentry.gdp <-
  Lexit.gdp <- list()

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # Select type of output
  if( raster ){
    # Open PNG (bitmap) files for output
    png( paste0( folder, "/", baseName, "_labor_plots_%d.png" ),
         width = plotW, height = plotH, units = "in", res = res )

  } else {
    # Open PDF plot file for output
    pdf( paste0( folder, "/", baseName, "_labor_plots.pdf" ), width = plotW, height = plotH )
    par( mfrow = c ( plotRows, plotCols ) )             # define plots per page
  }

  cat( "\nProcessing cases and generating reports...\n")

  #
  # ======= GDP Graphs =======
  #

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){

    # MC averages
    exps[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[k]] <- list( log0( mdata[[k]]$GDP[ TmaskPlot ] ) )
    max[[k]] <- list( log0( Mdata[[k]]$GDP[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] -
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[k]] <- list( log0( Adata[[k]]$GDP[ TmaskPlot ] +
                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Logs",
              tit = "GDP", subtit = paste( "MC runs =", nSize ) )

  #
  # ======= GDP, consumption and investment Graphs =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Logs",
              tit = "GDP, Investment and Consumption",
              subtit = paste( "MC runs =", nSize ),
              leg = c( "GDP", "Investment", "Consumption" ) )

  #
  # ======= Unemployment and vacancy rates =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Rate",
              tit = "Unemployment and Vacancy Rates",
              subtit = paste( "MC runs =", nSize ),
              leg = c( "Unemployment", "Vacancy" ) )

  #
  # ======= Wages =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Wages in logs",
              tit = "Real Wages Average",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ======= Wages dispersion =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Standard deviation of log wages",
              tit = "Real Wages Dispersion",
              subtit = paste( "MC runs =", nSize ) )

  #
  # ======= Concentration =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time",
              ylab = "Standardized inverse Herfindahl-Hirschman index",
              tit = "Market Concentration",
              subtit = paste( "HHI in sector 2 only / MC runs =", nSize ) )

  #
  # ======= Markup =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Weighted average mark-up rate",
              tit = "Mark-up Average",
              subtit = paste( "Mark-up in sector 2 only / MC runs =", nSize ) )

  #
  # ======= Gini index =======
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

  plot_lists( exps, min, max, lo, hi, expNam = legends, vMark = transMk,
              expCol = colors, xlab = "Time", ylab = "Workers' income Gini index",
              tit = "Gini Index",
              subtit = paste( "MC runs =", nSize ) )

  #
  # === Bandpass filter and lag structure analysis ===
  #

  for(k in 1 : nExp){ # Experiment k

    # filtered vacancy, unemployment and productivity
    title <- paste( "Shimer Puzzle (", legends[ k ], ")" )
    subTitle <- paste( "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12 / MC runs =",
                       nSize, ")" )

    Am.bpf <- bkfilter(log0(Adata[[k]]$Am), pl = lowP, pu = highP, nfix = bpfK)
    U.bpf <- bkfilter(Adata[[k]]$U, pl = lowP, pu = highP, nfix = bpfK)
    V.bpf <- bkfilter(Adata[[k]]$V, pl = lowP, pu = highP, nfix = bpfK)
    AmPlot <- Am.bpf$cycle[ TmaskPlot ][!is.nan(Am.bpf$cycle[ TmaskPlot ])]
    UPlot <- U.bpf$cycle[ TmaskPlot ][!is.nan(U.bpf$cycle[ TmaskPlot ])]
    VPlot <- V.bpf$cycle[ TmaskPlot ][!is.nan(V.bpf$cycle[ TmaskPlot ])]
    maxYplot <- max( abs( AmPlot ), abs( UPlot ), abs( VPlot ), na.rm = TRUE )

    plot( AmPlot, ylim = c( - maxYplot, maxYplot ), type = "l", col = "green",
          main = title, sub = subTitle, xlab = "Time", ylab = "Filtered output" )
    lines( UPlot, type = "l", col = "blue" )
    lines( VPlot, type = "l", col = "red" )
    if( transMk > 0 )
      lines( x = c( transMk, transMk ), y = c( - maxYplot, maxYplot ), lty = 3, col = "black" )

    legend( x = "topleft", legend = c( "Productivity", "Unemployment", "Vacancy" ),
           lty = 1, lwd = 2.5, col = c("green", "blue", "red" ), inset = 0.03, cex = 0.8 )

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

      # Apply Baxter-King filter to the series
      gdp.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"GDP",j]), pl = lowP, pu = highP, nfix = bpfK)
      cReal.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Creal",j]), pl = lowP, pu = highP, nfix = bpfK)
      iR.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Ir",j]), pl = lowP, pu = highP, nfix = bpfK)
      Am.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Am",j]), pl = lowP, pu = highP, nfix = bpfK)
      rw.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"rw",j]), pl = lowP, pu = highP, nfix = bpfK)
      totDeb.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"Debtot1",j] + mcData[[k]][ TmaskStat,"Debtot2",j]),
                             pl = lowP, pu = highP, nfix = bpfK)
      liqSale.bpf <- bkfilter((mcData[[k]][ TmaskStat,"Wtot1",j] + mcData[[k]][ TmaskStat,"Wtot2",j]) /
                                (mcData[[k]][ TmaskStat,"Stot1",j] + mcData[[k]][ TmaskStat,"Stot2",j]),
                              pl = lowP, pu = highP, nfix = bpfK)
      bankrup.bpf <- bkfilter(mcData[[k]][ TmaskStat,"next2",j] / N2, pl = lowP, pu = highP, nfix = bpfK)
      EItot.bpf <- bkfilter(log0(mcData[[k]][ TmaskStat,"EItot",j]), pl = lowP, pu = highP, nfix = bpfK)
      dNtot.bpf <- bkfilter(mcData[[k]][ TmaskStat,"dNtot",j], pl = lowP, pu = highP, nfix = bpfK)
      Mutot.bpf <- bkfilter(mcData[[k]][ TmaskStat,"Mutot",j], pl = lowP, pu = highP, nfix = bpfK)
      U.bpf <- bkfilter(mcData[[k]][ TmaskStat,"U",j], pl = lowP, pu = highP, nfix = bpfK)
      V.bpf <- bkfilter(mcData[[k]][ TmaskStat,"V",j], pl = lowP, pu = highP, nfix = bpfK)
      Lentry.bpf<- bkfilter(mcData[[k]][ TmaskStat,"Lentry",j], pl = lowP, pu = highP, nfix = bpfK)
      Lexit.bpf<- bkfilter(mcData[[k]][ TmaskStat,"Lexit",j], pl = lowP, pu = highP, nfix = bpfK)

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

      # Standard deviations of filtered series
      gdp.sd[j] <- sd(gdp.bpf$cycle[ TmaskBpf, 1 ])
      cReal.sd[j] <- sd(cReal.bpf$cycle[ TmaskBpf, 1 ])
      iR.sd[j] <- sd(iR.bpf$cycle[ TmaskBpf, 1 ])
      Am.sd[j] <- sd(Am.bpf$cycle[ TmaskBpf, 1 ])
      rw.sd[j] <- sd(rw.bpf$cycle[ TmaskBpf, 1 ])

      # Build the correlation structures
      gdp.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                          gdp.bpf$cycle[ TmaskBpf, 1 ],
                          lag.max = lags, plot = F)
      cReal.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                            cReal.bpf$cycle[ TmaskBpf, 1 ],
                            lag.max = lags, plot = F)
      iR.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                         iR.bpf$cycle[ TmaskBpf, 1 ],
                         lag.max = lags, plot = F)
      Am.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                         Am.bpf$cycle[ TmaskBpf, 1 ],
                         lag.max = lags, plot = F)
      rw.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                              rw.bpf$cycle[ TmaskBpf, 1 ],
                         lag.max = lags, plot = F)

      totDeb.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                             totDeb.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = F)
      liqSale.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                              liqSale.bpf$cycle[ TmaskBpf, 1 ],
                              lag.max = lags, plot = F)
      bankrup.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                              bankrup.bpf$cycle[ TmaskBpf, 1 ],
                              lag.max = lags, plot = F)
      EItot.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                            EItot.bpf$cycle[ TmaskBpf, 1 ],
                            lag.max = lags, plot = F)
      dNtot.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                            dNtot.bpf$cycle[ TmaskBpf, 1 ],
                            lag.max = lags, plot = F)
      Mutot.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                            Mutot.bpf$cycle[ TmaskBpf, 1 ],
                            lag.max = lags, plot = F)
      U.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                         U.bpf$cycle[ TmaskBpf, 1 ],
                        lag.max = lags, plot = F)
      V.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                               V.bpf$cycle[ TmaskBpf, 1 ],
                        lag.max = lags, plot = F)
      Lentry.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                               Lentry.bpf$cycle[ TmaskBpf, 1 ],
                             lag.max = lags, plot = F)
      Lexit.gdp[[j]] <- ccf(gdp.bpf$cycle[ TmaskBpf, 1 ],
                              Lexit.bpf$cycle[ TmaskBpf, 1 ],
                            lag.max = lags, plot = F)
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
    }

    # Build summary statistics table (averages and standard errors)
    key.stats <- matrix(c(mean(gdp.growth), mean(cReal.growth), mean(iR.growth),
                          mean(Am.growth), mean(rw.growth),

                          sd(gdp.growth) / sqrt(nSize), sd(cReal.growth) / sqrt(nSize),
                          sd(iR.growth) / sqrt(nSize), sd(Am.growth) / sqrt(nSize),
                          sd(rw.growth)/ sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.adf, `[[`, "statistic"))),
                          mean(unname(sapply(rw.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(rw.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.adf, `[[`, "p.value"))),
                          mean(unname(sapply(rw.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(rw.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(rw.bpf.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(rw.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(rw.bpf.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(rw.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(gdp.sd), mean(cReal.sd), mean(iR.sd), mean(Am.sd), mean(rw.sd),

                          sd(gdp.sd) / sqrt(nSize), sd(cReal.sd) / sqrt(nSize),
                          sd(iR.sd) / sqrt(nSize), sd(Am.sd) / sqrt(nSize),
                          sd(rw.sd) / sqrt(nSize),

                          1, mean(cReal.sd) / mean(gdp.sd), mean(iR.sd) / mean(gdp.sd),
                          mean(Am.sd) / mean(gdp.sd), mean(rw.sd) / mean(gdp.sd) ),

                        ncol = 5, byrow = T)
    colnames( key.stats ) <- c( "GDP (output)", "Consumption", "Investment", "Product.", "Real wage")
    rownames( key.stats ) <- c( "avg. growth rate", " (s.e.)",
                                "ADF test (logs)", " (s.e.)", " (p-val.)", " (s.e.)",
                                "ADF test (bpf)", " (s.e.)", " (p-val.)", " (s.e.)",
                                " s.d. (bpf)", " (s.e.)",
                                " relative s.d. (GDP)" )

    textplot( format( round( key.stats, digits = 4), nsmall = 4 ), cmar = 2 )
    title <- paste( "Key statistics and unit roots tests for cycles (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote(paste0( "( bpf: Baxter-King bandpass-filtered series, low = ", .(lowP),
                                            "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                            " / MC runs = ", .(nSize), " )" ) ) ),
                       eval( bquote( paste0( "( ADF test H0: there are unit roots / non-stationary at ",
                                             .( (1 - CI) * 100),"% level", " / period = ",
                                             warmUpStat, " - ", nTsteps, ")" ) ) ), sep ="\n" )
    title( main = title, sub = subTitle )

    # Build correlation structure table (lags and standard errors)
    corr.struct <- matrix(c(colMeans(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(gdp.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            gdp.gdp.pval,

                            colMeans(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(cReal.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            cReal.gdp.pval,

                            colMeans(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(iR.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            iR.gdp.pval,

                            colMeans(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(U.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            U.gdp.pval,

                            colMeans(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Am.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Am.gdp.pval,


                            colMeans(t(unname(sapply(rw.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(rw.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            rw.gdp.pval,


                            colMeans(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Mutot.gdp.pval,

                            colMeans(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            totDeb.gdp.pval,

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
    colnames( corr.struct ) <- gdp.gdp[[1]]$lag
    rownames( corr.struct ) <- c( "GDP (output)", " (s.e.)", " (p-val.)",
                                  "Consumption", " (s.e.)", " (p-val.)",
                                  "Investment", " (s.e.)", " (p-val.)",
                                  "Unempl. rate", " (s.e.)", " (p-val.)",
                                  "Productivity", " (s.e.)", " (p-val.)",
                                  "Wage", " (s.e.)", " (p-val.)",
                                  "Mark-up", " (s.e.)", " (p-val.)",
                                  "Total firm debt", " (s.e.)", " (p-val.)",
                                  "Vacancy rate", " (s.e.)", " (p-val.)",
                                  "Hiring rate", " (s.e.)", " (p-val.)",
                                  "Firing rate", " (s.e.)", " (p-val.)")

    textplot( format( round( corr.struct, digits = 4), nsmall = 4 ), cmar = 1 )
    title <- paste( "Correlation structure for GDP (", legends[ k ], ")" )
    subTitle <- paste( eval( bquote( paste0( "( non-rate/ratio series are Baxter-King bandpass-filtered, low = ",
                                             .(lowP), "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                             " / MC runs = ", .(nSize), " )" ) ) ),
                       eval( bquote ( paste0( "( test H0: lag coefficient is not significant at ",
                                              .( (1 - CI) * 100),"% level", " / period = ",
                                              warmUpStat, " - ", nTsteps, ")" ) ) ), sep ="\n" )
    title( main = title, sub = subTitle )

    # Write tables to the disk as CSV files for Excel
    write.csv(key.stats, paste0(folder, "/", baseName, "", k, "_key_stats.csv"))
    write.csv(corr.struct, paste0(folder, "/", baseName, "", k, "_corr_struct.csv"))
  }

  #
  # ==== Aggregated variables stationarity and ergodicity tests ====
  #

  # select data to plot
  for( k in 1 : nExp ){

    statErgo <- ergodicity.lsd( mcData[[ k ]][ TmaskStat, , ], signif = 1 - CI,
                                  vars = statErgo.vars )

    # plot table
    textplot( statErgo, cmar = 2, rmar = 0.5, cex = 1.0 )
    title( main = paste( "Stationarity and ergodicity tests (", legends[ k ], ")" ),
           sub = paste( "Average p-values for testing H0 and rate of rejection of H0\nADF/PP H0: non-stationary, KPSS H0: stationary, KS/AD/WW H0: ergodic\n( significance =",
                        1 - CI, "/ period =", warmUpStat, "-", nTsteps, ")" ) )

    # write to disk
    write.csv( statErgo, paste0(folder, "/", baseName, "", k, "_ergod_tests.csv" ) )
  }

  #
  # ======= Comparison of experiments on regimes =======
  #

  cat( "\nRunning regimes comparison...\n")

  numStats <- 13 # number of statistics to run comparison

  stats <- array(dim = c(numStats, 4, nExp))
  labels <- units <- list()

  # Collect the data for each experiment

  for(k in 1 : nExp){
    temp <- matrix(nrow = TmaxStat, ncol = nSize)

    labels[[1]] <- "GDP Growth"
    units[[1]] <- "Average GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        }else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                       log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[1, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[2]] <- "Volatility of GDP Growth Rate"
    units[[2]] <- "Standard deviation of GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        } else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                       log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[2, ,k] <- c(mean(colSds(temp)), sd(colSds(temp)),
                      min(colSds(temp)), max(colSds(temp)))

    labels[[3]] <- "Likelihood of Crises"
    units[[3]] <- "Likelihood (probability) of crises in GDP"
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
    # Save full statistics
    stats[3, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[4]] <- "Productivity Growth"
    units[[4]] <- "Average productivity growth rate"
    # Calculates periodic productivity growth rates for each MC series
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(i == 1) {
          temp[i - warmUpStat,j] <- 0
        } else
          temp[i - warmUpStat,j] <- (log0(mcData[[k]][i,"Am",j]) -
                                       log0(mcData[[k]][i - 1,"Am",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[4, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[5]] <- "Unemployment"
    units[[5]] <- "Average unemployment rate"
    # Save full statistics directly
    stats[5, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "U", ])),
                      sd(colMeans(mcData[[k]][ TmaskStat, "U", ])),
                      min(colMeans(mcData[[k]][ TmaskStat, "U", ])),
                      max(colMeans(mcData[[k]][ TmaskStat, "U", ])))

    labels[[6]] <- "Frequency of Full Employment"
    units[[6]] <- "Frequency (probability) of full employment"
    # Format full employment MC series (1 = full employment, 0 = otherwise)
    for(j in 1 : nSize)
      for(i in TmaskStat)
        if(mcData[[k]][i,"U",j] == 0) {
          temp[i - warmUpStat,j] <- 1
        } else
          temp[i - warmUpStat,j] <- 0
    # Save full employment statistics
    stats[6, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[7]] <- "Tenure"
    units[[7]] <- "Average employment time in same firm (periods)"
    # Save full statistics directly
    stats[7, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "tenure", ])),
                      sd(colMeans(mcData[[k]][ TmaskStat, "tenure", ])),
                      min(colMeans(mcData[[k]][ TmaskStat, "tenure", ])),
                      max(colMeans(mcData[[k]][ TmaskStat, "tenure", ])))

    labels[[8]] <- "Vacancy"
    units[[8]] <- "Net vacancy rate"
    # Save full statistics directly
    stats[8, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "V", ])),
                      sd(colMeans(mcData[[k]][ TmaskStat, "V", ])),
                      min(colMeans(mcData[[k]][ TmaskStat, "V", ])),
                      max(colMeans(mcData[[k]][ TmaskStat, "V", ])))

    labels[[9]] <- "Wages Spread"
    units[[9]] <- "Standard deviation wage (logs)"
    # Save full statistics directly
    temp <- mcData[[k]][ TmaskStat, "wSD", ]
    temp[ ! is.finite( temp ) ] <- NA
    stats[9, ,k] <- c( mean(colMeans(temp, na.rm = T)), sd(colMeans(temp, na.rm = T)),
                       min(colMeans(temp, na.rm = T)), max(colMeans(temp, na.rm = T)) )

    labels[[10]] <- "Inflation"
    units[[10]] <- "Consumer prices index growth rate"
    # Save full statistics directly
    stats[10, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "diff_cpi", ])),
                       sd(colMeans(mcData[[k]][ TmaskStat, "diff_cpi", ])),
                       min(colMeans(mcData[[k]][ TmaskStat, "diff_cpi", ])),
                       max(colMeans(mcData[[k]][ TmaskStat, "diff_cpi", ])))

    labels[[11]] <- "Market Concentration"
    units[[11]] <- "Stadardized inverse Herfindahl-Hirschman index in sector 2"
    # Save full statistics directly
    stats[11, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "H2", ])),
                       sd(colMeans(mcData[[k]][ TmaskStat, "H2", ])),
                       min(colMeans(mcData[[k]][ TmaskStat, "H2", ])),
                       max(colMeans(mcData[[k]][ TmaskStat, "H2", ])))

    labels[[12]] <- "Mark-ups"
    units[[12]] <- "Weighted average mark-up in sector 2"
    # Save full statistics directly
    stats[12, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "Mutot", ])),
                       sd(colMeans(mcData[[k]][ TmaskStat, "Mutot", ])),
                       min(colMeans(mcData[[k]][ TmaskStat, "Mutot", ])),
                       max(colMeans(mcData[[k]][ TmaskStat, "Mutot", ])))

    labels[[13]] <- "Income Concentration"
    units[[13]] <- "Workers' income Gini index"
    # Save full statistics directly
    stats[13, ,k] <- c(mean(colMeans(mcData[[k]][ TmaskStat, "wGini", ])),
                       sd(colMeans(mcData[[k]][ TmaskStat, "wGini", ])),
                       min(colMeans(mcData[[k]][ TmaskStat, "wGini", ])),
                       max(colMeans(mcData[[k]][ TmaskStat, "wGini", ])))
  }

  rm(temp)

  # Build case statistics table and performance comparison table

  cases.stats <- stats[ , , 1 ]
  cases.labels <- c( "Avg[1]", "SD[1]", "Min[1]", "Max[1]" )
  perf.comp <- stats[ , 1, 1 ]
  perf.labels <- c( "Baseline[1]" )

  if( nExp > 1 ){

    # Print graphics for each statistics

    for(k in 1 : numStats){

      title <- labels[k]
      subTitle <- as.expression(bquote(paste( "( ", .(CI *100), "% confidence band in gray, min/max values in light gray / MC runs = ",
                                              .(nSize), " )" ) ) )
      plot( stats[ k, 1, ], xaxt = "n", type = "b", pch = 19, main = title, sub = subTitle,
            xlab = "Regime", ylab = units[[k]], ylim = c( min( stats[ k, 3, ] ), max( stats[ k, 4, ] ) ) )
      axis( 1, at = 1 : nExp, labels = expVal[ 1 : nExp ] )
      polygon( c( 1 : nExp, rev( 1 : nExp ) ), c( stats[ k, 3, ], rev( stats[ k, 4, ] ) ),
               col = "gray90", border = NA )
      polygon( c( 1 : nExp, rev( 1 : nExp ) ),
               c( stats[ k, 1, ] + qnorm( 1 - ( 1 - CI ) / 2 ) * stats[ k, 2, ] / sqrt( nTsteps ),
                  rev( stats[ k, 1, ] - qnorm( 1 - ( 1 - CI ) / 2) * stats[ k, 2, ] / sqrt( nTsteps ) ) ),
               col = "gray70", border = NA)
      lines( stats[ k, 1, ], type = "b", pch = 19 )
    }

    # Create 2D stats table and performance comparison table

    for(k in 2 : nExp){

      # Stats table
      cases.stats <- cbind( cases.stats, stats[ , , k ] )
      cases.labels <- cbind( cases.labels, c( paste0( "Avg[", k, "]" ),
                                              paste0( "SD[", k, "]" ),
                                              paste0( "Min[", k, "]" ),
                                              paste0( "Max[", k, "]" ) ) )

      # Performance comparison table
      perf.comp <- cbind( perf.comp, stats[ , 1, k ] / stats[ , 1, 1 ] )
      t <- ( stats[ , 1, k ] - stats[ , 1, 1 ] ) /
        sqrt( ( stats[ , 2, k ] ^ 2 + stats[ , 2, 1 ] ^ 2 ) / nSize )
      df <- floor( ( ( stats[ , 2, k ] ^ 2 + stats[ , 2, 1 ] ^ 2 ) / nSize ) ^ 2 /
           ( ( 1 / ( nSize - 1 ) ) * ( ( stats[ , 2, k ] ^ 2 / nSize ) ^ 2 +
                                         ( stats[ , 2, 1 ] ^ 2 / nSize ) ^ 2 ) ) )
      pval <- 2 * pt( - abs ( t ), df )
      perf.comp <- cbind( perf.comp, pval )
      perf.labels <- cbind( perf.labels, t( c( paste0( "Ratio[", k, "]" ),
                                               paste0( "p-val[", k, "]" ) ) ) )
    }

  }

  # Print cases table
  colnames( cases.stats ) <- cases.labels
  rownames( cases.stats ) <- labels

  textplot( format( round( cases.stats, digits = 4), nsmall = 4 ), cmar = 1 )
  title <- paste( "Sensitivity Analysis ( all regimes )" )
  subTitle <- paste( "( numbers in brackets indicate the experiment number / MC runs =", nSize, ")" )
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( cases.stats, paste0(folder, "/", baseName, "", k, "_cases_stats.csv"))

  if( nExp > 1 ) {
  # Print performance comparison table
  colnames( perf.comp ) <- perf.labels
  rownames( perf.comp ) <- labels

  textplot( format( round( perf.comp, digits = 3), nsmall = 3 ), cmar = 1 )
  title <- paste( "Performance Comparison ( all regimes )" )
  subTitle <- paste( "( numbers in brackets indicate the experiment number / H0: no difference with baseline / MC runs =", nSize, ")" )
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( perf.comp, paste0(folder, "/", baseName, "", k, "_perf_comp.csv"))
  }
  #
  # ======= Labor market analysis =======
  #

  cat( "\nRunning Labor market analysis...\n" )

  smoothing <- 1e5    # HP filter smoothing factor (lambda)
  numSeries <- 10     # number of Shimer statistics to create
  numParam <- 5       # number of MC parameters to be estimated
  limOutl <- 0.15     # quantile limits for graphs
  remOutl <- TRUE     # remove outliers from graphs computations?

  shimer.series <- array( dim = c( numSeries, TmaxStat, nExp ) )
  temp.series <- array( dim = c( numSeries, TmaxStat ) )
  series.labels <- list( "u", "v", "v/u", "f", "s", "p", "rw", "w", "du", "g" )
  shimer.param <- array( dim = c( numParam, 2, nSize, nExp ) )
  param.labels <- list( "Beveridge curve", "Matching function", "Wage curve",
                        "Phillips curve", "Okun curve" )
  shimer.param.mc <- array( dim = c( numParam, 4, nExp ) )
  param.mc.labels <- list( "b avg", "b se", "R2 avg", "R2 se" )

  # Calculate the data for each experiment and present it

  for( k in 1 : nExp ){

    # compute statistics and find a nice case to present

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

    # Plot graphs

    if( remOutl ) {
      subTitle <- paste0( "Outliers removed, included percentiles = ",
                          limOutl * 100, "-", ( 1 - limOutl ) * 100,
                          " / MC case = ", mcCase )
    } else {
      subTitle <- paste( "MC case =", mcCase )
    }

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 2, , k ],
             quant = limOutl, rm.outl = remOutl,
             tit = paste( "Beveridge Curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Vacancy rate" )

    plot_xy( shimer.series[ 3, , k ], shimer.series[ 4, , k ],
             quant = limOutl, rm.outl = remOutl,
             tit = paste( "Matching Function (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Vacancies/unemployment ratio", ylab = "Job-finding rate" )

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 7, , k ],
             quant = limOutl, rm.outl = remOutl,
             tit = paste( "Wage Curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Real wage (logs)" )

    plot_xy( shimer.series[ 1, , k ], shimer.series[ 8, , k ],
             quant = limOutl, rm.outl = remOutl,
             tit = paste( "Phillips Curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment rate", ylab = "Nominal wage change (logs)" )

    plot_xy( shimer.series[ 9, , k ], shimer.series[ 10, , k ],
             quant = limOutl, rm.outl = remOutl,
             tit = paste( "Okun Curve (", legends[k], ")" ),
             subtit = subTitle,
             xlab = "Unemployment change", ylab = "GDP growth" )

    plot( TmaskStat, shimer.series[ 5, , k ] + shimer.trend.5, type = "l",
          main = paste( "Periodic Separation (", legends[k], ")" ),
          sub = paste( "( MC case =", mcCase, ")" ),
          xlab = "Time", ylab = "Separation probability" )
    lines( TmaskStat, shimer.trend.5, type = "l", lwd = 2 )
    if( transMk > 0 )
      lines( x = c( transMk, transMk ),
             y = c( min( shimer.series[ 5, , k ] + shimer.trend.5 ),
                    max( shimer.series[ 5, , k ] + shimer.trend.5 ) ),
             lty = 3, col = "black" )

    plot( TmaskStat, shimer.series[ 6, , k ] + shimer.trend.6, type = "l",
          main = paste( "Labor Productivity (", legends[k], ")" ),
          sub = paste( "( MC case =", mcCase, ")" ),
          xlab = "Time", ylab = "Average labor productivity (logs)" )
    lines( TmaskStat, shimer.trend.6, type = "l", lwd = 2 )
    if( transMk > 0 )
      lines( x = c( transMk, transMk ),
             y = c( min( shimer.series[ 6, , k ] + shimer.trend.6 ),
                    max( shimer.series[ 6, , k ] + shimer.trend.6 ) ),
             lty = 3, col = "black" )

    mL <- abs_max( shimer.series[ 3, , k ], quant = 0 )
    mR <- abs_max( shimer.series[ 6, , k ], quant = 0 )
    twoord.plot( TmaskStat, shimer.series[ 3, , k ],
                 TmaskStat, shimer.series[ 6, , k ],
                 main = paste( "Vacancy-Unemployment & Productivity (", legends[k], ")" ),
                 sub = paste( "( MC case =", mcCase, ")" ),
                 xlab = "Time", ylab = "Vacancy-unemployment rate",
                 rylab = "Average labor productivity (logs)", rcol = "blue",
                 lylim = c( -mL, mL ), rylim = c( -mR, mR ), type = "l" )
    if( transMk > 0 )
      lines( x = c( transMk, transMk ), y = c( -mL, mL ), lty = 3, col = "black" )
    legend( x = "topleft", inset = 0.03, cex = 0.8,
           legend = c("Vacancy-unemployment", "Productivity"),
           lwd = 2.5, col = c( "black", "blue" ) )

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

    # Print cases table

    colnames( shimer.results ) <- unlist( series.labels )[ 1 : 6 ]
    rownames( shimer.results ) <- cbind( c( "Standard deviation", "Quarterly autocorrelation",
                                            unlist( series.labels )[ 1 : 6 ] ) )
    plot.results <- format( round( shimer.results, digits = 3), nsmall = 3 )
    plot.results[ grep( "NA", plot.results ) ] <- ""
    textplot( plot.results, cmar = 1 )
    title <- paste( "Summary Statistics (", legends[ k ], ")" )
    subTitle <- paste( "( correlation matrix: unemployment, vacancy, vacancy/unemployment, job-finding, separation, productivity / MC case =",
                       mcCase, ")" )
    title( main = title, sub = subTitle )

    # Find MC results for curves parameters
    for( i in 1 : numParam ){
      shimer.param.mc[ i, 1, k ] <- mean( shimer.param[ i, 1, , k ] )
      shimer.param.mc[ i, 2, k ] <- sd( shimer.param[ i, 1, , k ] ) / sqrt( nSize )
      shimer.param.mc[ i, 3, k ] <- mean( shimer.param[ i, 2, , k ] )
      shimer.param.mc[ i, 4, k ] <- sd( shimer.param[ i, 2, , k ] ) / sqrt( nSize )
    }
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

  textplot( format( round( curves.param, digits = 4), nsmall = 4 ), cmar = 1 )
  title <- paste( "Curves Fitting ( all regimes )" )
  subTitle <- paste( "( numbers in brackets indicate the experiment number / MC runs =", nSize, ")" )
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( curves.param, paste0( folder, "/", baseName, "", k, "_curve_fit.csv" ) )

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
