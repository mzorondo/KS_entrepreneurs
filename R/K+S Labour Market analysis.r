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
baseName <- "Sim"                    # data files base name (same as .lsd file)
nExp <- 2                             # number of experiments (partially build)
iniDrop <- 0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)

expVal <- c( "Fordism", "Manpower" )  # case parameter values

# Aggregated variables to use
aggrVars <- c( "GDP", "EItot", "SItot", "Ntot", "dNtot", "Qtot1", "Qtot2", "Q2e",
               "Qd2e", "Qu2e", "Creal", "Ir", "Debtot1", "Debtot2", "Pitot1",
               "Pitot2", "Wtot1", "Wtot2", "LD", "Le", "L1e", "L2e", "Ld2e",
               "Lvacan2e", "Lentry2e", "Lexit2e", "TeAvg", "Ue", "Us", "wAvgEmp",
               "wMaxEmp", "wMinEmp", "wAvgRealEmp", "wMinPolicy", "woAvg2",
               "wrAvg", "wsAvg", "wGini", "wLogSDEmp", "diff_w", "ppi", "cpi",
               "diff_cpi", "Am", "A_sd", "Am1", "Am2", "Aavg2e", "next1",
               "next2", "rw", "Mutot", "G", "Tax", "Def", "Deb", "DefonGDP",
               "DebonGDP", "H1", "H2", "N2lI", "N2hI", "N2lEI", "N2hEI", "DF1",
               "DF2", "Stot1", "Stot2" )


# ==== Log start mark ====

cat( "\nK+S 2010 LSD Statistical Analysis - AGGREGATE LEVEL\n===================================================\n" )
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

bCase  <- 1      # experiment to be used as base case
CI     <- 0.95   # desired confidence interval
N2     <- 200    # number of firms in sector 2
warmUp <- 100    # number of "warm-up" runs
lowP   <- 6      # bandpass filter minimum period
highP  <- 32     # bandpass filter maximum period
bpfK   <- 12     # bandpass filter order
lags   <- 4      # lags to analyze

plotRows <- 1    # number of plots per row in a page
plotCols <- 1  	 # number of plots per column in a page
plotW <- 12      # plot window width
plotH <- 8       # plot window height

# Colors assigned to each experiment's lines in graphics
colors <- c("blue", "green", "black", "yellow", "orange", "brown", "red")
#colors <- c("green", "blue", "black", "red")


# ====== External support functions & definitions ======

if( ! exists( "plot_norm", mode = "function" ) )     # already loaded?
  source( "K+S-LSD Support functions.R" )
# remove warnings for support functions
# !diagnostics suppress = logNA, log0, t.test0, se, bkfilter, adf.test, colSds
# !diagnostics suppress = plot_lognorm, plot_norm, plot_laplace, textplot
# !diagnostics suppress = fit_subbotin, comp_stats, comp_MC_stats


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
Tmax <- nTsteps - warmUp

# Calculates the critical correlation limit for significance (under heroic assumptions!)
critCorr <- qnorm(1-(1-CI)/2) / sqrt(nTsteps)


# ==== Main code ====

# Create vectors and lists to hold the Monte Carlo results
gdp.growth <- cReal.growth <- iR.growth <- Am.growth <- Aavg2e.growth <-
  wAvgEmp.growth <- gdp.sd <- cReal.sd <- iR.sd <- Am.sd <- Aavg2e.sd <-
  wAvgEmp.sd <- vector(mode = "numeric", length = nSize)
gdp.gdp.pval <- cReal.gdp.pval <- iR.gdp.pval <- Am.gdp.pval <- Aavg2e.gdp.pval <-
  wAvgEmp.gdp.pval <- totDeb.gdp.pval <- liqSale.gdp.pval <- bankrup.gdp.pval <-
  EItot.gdp.pval <- dNtot.gdp.pval <- Mutot.gdp.pval <- Ue.gdp.pval <-
  Lvacan2e.gdp.pval <- Lentry2e.gdp.pval <- Lexit2e.gdp.pval <-
  vector(mode = "numeric", length = nExp)
gdp.adf <- cReal.adf <- iR.adf <- Am.adf <- Aavg2e.adf <- wAvgEmp.adf<-
  gdp.bpf.adf <- cReal.bpf.adf <- iR.bpf.adf <- Am.bpf.adf <- Aavg2e.bpf.adf <-
  wAvgEmp.bpf.adf<- gdp.gdp <- cReal.gdp <- iR.gdp <- Am.gdp <- Aavg2e.gdp <-
  wAvgEmp.gdp <- totDeb.gdp <- liqSale.gdp <- bankrup.gdp <- EItot.gdp <-
  dNtot.gdp <- Mutot.gdp <- Ue.gdp <- Lvacan2e.gdp <- Lentry2e.gdp <-
  Lexit2e.gdp <- list()

tryCatch({    # enter error handling mode so PDF can be closed in case of error/interruption

  # Open PDF plot file for output
  pdf(paste0(folder, "/", baseName, "_plots.pdf"), width = plotW, height = plotH )
  par( mfrow = c ( plotRows, plotCols ) )             # define plots per page

  cat( "Processing cases and generating reports...\n")

  #
  # ======= GDP, consumption and investment Graphs =======
  #

  # All experiments averages in the same plot

  plot( log0( Adata[[1]]$GDP[Adata[[1]]$t > warmUp] ), type = "l",
        main = "GDP, Consumption and Investment",
        xlab = "Time", ylab = "Logs", col = colors[1],
        ylim = c( log0( min( Adata[[1]]$Ir[ Adata[[1]]$t > warmUp ] ) ),
                  log0( max( Adata[[1]]$GDP[ Adata[[1]]$t > warmUp ] ) ) ) )
  if(nExp > 1)
    for(k in 2 : nExp){
      lines(log0(Adata[[k]]$GDP[Adata[[k]]$t > warmUp]), col = colors[k])
    }
  for(k in 1 : nExp){
    lines(log0(Adata[[k]]$Creal[Adata[[k]]$t > warmUp]), col = colors[k], lty = 3)
  }
  for(k in 1 : nExp){
    lines(log0(Adata[[k]]$Ir[Adata[[k]]$t > warmUp]), col = colors[k], lty = 2)


  }
  legend(x = "topleft", legend = legends, inset = 0.03, cex = 0.8,
         lty = 1, lwd = 2.5, col = colors[1:nExp], adj = 0.1)
  legend(x = "bottomright", legend = c("GDP", "Cons.", "Inv."), inset = 0.03,
         cex = 0.8, lty = c(1, 3, 2), lwd = 2.5, adj = 0.1)

  # Each experiment averages with confidence and max/min intervals

  for(k in 1 : nExp){
    #Experiment k
    title <- as.expression( paste( "GDP, Consumption and Investment (", legends[k], ")" ) )
    subTitle <- as.expression( bquote( paste( "( ", .(CI *100),
                                              "% confidence band in gray, min/max values in light gray )" ) ) )
    minY <- 0.99 * log0(min(Adata[[k]]$Ir[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$GDP)]))
    maxY <- 1.01 * log0(max(Adata[[k]]$GDP[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$GDP)]))
    plot(log0(Adata[[k]]$GDP[Adata[[k]]$t > warmUp]), type = "l", main = title, sub = subTitle,
         xlab = "Time", ylab = "Logs", ylim = c(minY, maxY))
    # Plot max/min area first for 3 series
    polygon(c(1:Tmax, Tmax:1), c(pmin(log0(Mdata[[k]]$GDP[Mdata[[k]]$t > warmUp]), maxY),
                                 rev(pmax(log0(mdata[[k]]$GDP[mdata[[k]]$t > warmUp]), minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(log0(Mdata[[k]]$Creal[Mdata[[k]]$t > warmUp]), maxY),
                                 rev(pmax(log0(mdata[[k]]$Creal[mdata[[k]]$t > warmUp]), minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(log0(Mdata[[k]]$Ir[Mdata[[k]]$t > warmUp]), maxY),
                                 rev(pmax(log0(mdata[[k]]$Ir[mdata[[k]]$t > warmUp]), minY))),
            col="gray90", border=NA)

    # Then plot confidence interval area for the 3 series
    polygon(c(1:Tmax, Tmax:1), c(log0(Adata[[k]]$GDP[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[Sdata[[k]]$t > warmUp] / sqrt(nSize)),
                                 rev(log0(Adata[[k]]$GDP[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$GDP[Sdata[[k]]$t > warmUp] / sqrt(nSize)))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(log0(Adata[[k]]$Creal[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Creal[Sdata[[k]]$t > warmUp] / sqrt(nSize)),
                                 rev(log0(Adata[[k]]$Creal[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Creal[Sdata[[k]]$t > warmUp] / sqrt(nSize)))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(log0(Adata[[k]]$Ir[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ir[Sdata[[k]]$t > warmUp] / sqrt(nSize)),
                                 rev(log0(Adata[[k]]$Ir[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ir[Sdata[[k]]$t > warmUp] / sqrt(nSize)))),
            col="gray70", border=NA)

    # And finally plot the series lines, on top of all
    lines(log0(Adata[[k]]$GDP[Adata[[k]]$t > warmUp]), type = "l")
    lines(log0(Adata[[k]]$Creal[Adata[[k]]$t > warmUp]), type = "l", lty = 3)
    lines(log0(Adata[[k]]$Ir[Adata[[k]]$t > warmUp]), type = "l", lty = 2)
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("GDP", "Cons.", "Inv."),
           lty = c(1, 3, 2), lwd = 2.5, col = "black")
  }

  #
  # ======= Effective and desired labour demand =======
  #

  # All experiments averages in the same plot

  plot( log0( Adata[[1]]$Ld2e[Adata[[1]]$t > warmUp] ), type = "l",
        main = "Labour Demand: desired vs. effective", sub = "( Sector 2 only )",
        xlab = "Time", ylab = "Logs",
        col = colors[1],
        ylim = c( log0( min( Adata[[1]]$L2e[ Adata[[1]]$t > warmUp ] ) ),
                  log0( max( Adata[[1]]$Ld2e[ Adata[[1]]$t > warmUp ] ) ) ) )
  if(nExp > 1)
    for(k in 2 : nExp){
      lines(log0(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp]), col = colors[k])
    }
  for(k in 1 : nExp){
    lines(log0(Adata[[k]]$L2e[Adata[[k]]$t > warmUp]), col = colors[k], lty = 2)
  }

  legend(x = "topleft", legend = legends, inset = 0.03, cex = 0.8,
         lty = 1, lwd = 2.5, col = colors[1:nExp], adj = 0.1)
  legend(x = "topright", legend = c("Desired", "Effective"), inset = 0.03,
         cex = 0.8, lty = c(1, 2), lwd = 2.5, adj = 0.1)

  # Each experiment averages with confidence and max/min intervals

  for(k in 1 : nExp){
    #Experiment k
    title <- as.expression( paste( "Labor Demand (", legends[k], ")" ) )
    subTitle <- as.expression( bquote( paste( "( ", .(CI *100),
                                              "% confidence band in gray, min/max values in light gray, Sector 2 only )" ) ) )
    minY <- 0.99 * log0(min(Adata[[k]]$L2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Ld2e)]))
    maxY <- 1.01 * log0(max(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Ld2e)]))
    plot(log0(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp]), type = "l", main = title, sub = subTitle,
         xlab = "Time", ylab = "Logs", ylim = c(minY, maxY))
    polygon(c(1:Tmax, Tmax:1), c(pmin(log0(Mdata[[k]]$Ld2e[Mdata[[k]]$t > warmUp]), maxY),
                                 rev(pmax(log0(mdata[[k]]$Ld2e[mdata[[k]]$t > warmUp]), minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(log0(Mdata[[k]]$L2e[Mdata[[k]]$t > warmUp]), maxY),
                                 rev(pmax(log0(mdata[[k]]$L2e[mdata[[k]]$t > warmUp]), minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(log0(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ld2e[Sdata[[k]]$t > warmUp] / sqrt(nSize)),
                                 rev(log0(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ld2e[Sdata[[k]]$t > warmUp] / sqrt(nSize)))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(log0(Adata[[k]]$L2e[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$L2e[Sdata[[k]]$t > warmUp] / sqrt(nSize)),
                                 rev(log0(Adata[[k]]$L2e[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$L2e[Sdata[[k]]$t > warmUp] / sqrt(nSize)))),
            col="gray70", border=NA)

    lines(log0(Adata[[k]]$Ld2e[Adata[[k]]$t > warmUp]), type = "l")
    lines(log0(Adata[[k]]$L2e[Adata[[k]]$t > warmUp]), type = "l", lty = 2)
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("Desired", "Effective"),
          lty = c(1, 2), lwd = 2.5, col = "black")
  }

  #
  # ======= Unemployment and vacancy rates =======
  #

  # All experiments averages in the same plot

  plot( Adata[[1]]$Ue[Adata[[1]]$t > warmUp], type = "l",
        main = "Unemployment and Vacancy Rates", sub = "( Sector 2 only )",
        xlab = "Time", ylab = "Rate", col = colors[1],
        ylim = c( min( min( Adata[[1]]$Ue[ Adata[[1]]$t > warmUp ],
                            Adata[[1]]$Lvacan2e[ Adata[[1]]$t > warmUp ] ) ) ,
                  max( max( Adata[[1]]$Ue[ Adata[[1]]$t > warmUp ],
                            Adata[[1]]$Lvacan2e[ Adata[[1]]$t > warmUp ] ) ) ) )
  if(nExp > 1)
    for(k in 2 : nExp){
      lines(Adata[[k]]$Ue[Adata[[k]]$t > warmUp], col = colors[k])
    }
  for(k in 1 : nExp){
    lines(Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp], col = colors[k], lty = 2)
  }

  legend(x = "topleft", legend = legends, inset = 0.03, cex = 0.8,
         lty = 1, lwd = 2.5, col = colors[1:nExp], adj = 0.1)
  legend(x = "topright", legend = c("Unemployment", "Vacancy"), inset = 0.03,
         cex = 0.8, lty = c(1, 2), lwd = 2.5, adj = 0.1)

  # Each experiment averages with confidence and max/min intervals

  for(k in 1 : nExp){
    #Experiment k
    title <- as.expression( paste( "Unemployment and Vacancy Rates (", legends[k], ")" ) )
    subTitle <- as.expression( bquote( paste( "( ", .(CI *100),
                                              "% confidence band in gray, min/max values in light gray, Sector 2 only )" ) ) )
    minY <- 0.99 * min( min( Adata[[k]]$Ue[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Ue)],
                             Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lvacan2e)] ) )
    maxY <- 1.01 * max( max( Adata[[k]]$Ue[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Ue)],
                             Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lvacan2e)] ) )
    plot(Adata[[k]]$Ue[Adata[[k]]$t > warmUp], type = "l", main = title, sub = subTitle,
         xlab = "Time", ylab = "Rate", ylim = c(minY, maxY))
    polygon(c(1:Tmax, Tmax:1), c(pmin(Mdata[[k]]$Ue[Mdata[[k]]$t > warmUp], maxY),
                                 rev(pmax(mdata[[k]]$Ue[mdata[[k]]$t > warmUp], minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(Mdata[[k]]$Lvacan2e[Mdata[[k]]$t > warmUp], maxY),
                                 rev(pmax(mdata[[k]]$Lvacan2e[mdata[[k]]$t > warmUp], minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(Adata[[k]]$Ue[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ue[Sdata[[k]]$t > warmUp] / sqrt(nSize),
                                 rev(Adata[[k]]$Ue[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Ue[Sdata[[k]]$t > warmUp] / sqrt(nSize))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lvacan2e[Sdata[[k]]$t > warmUp] / sqrt(nSize),
                                 rev(Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp] -
                                            qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lvacan2e[Sdata[[k]]$t > warmUp] / sqrt(nSize))),
            col="gray70", border=NA)

    lines(Adata[[k]]$Ue[Adata[[k]]$t > warmUp], type = "l")
    lines(Adata[[k]]$Lvacan2e[Adata[[k]]$t > warmUp], type = "l", lty = 2)
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("Unemployment", "Vacancy"),
           lty = c(1, 2), lwd = 2.5, col = "black")
  }

  #
  # ======= Hiring and firing rates =======
  #

  # All experiments averages in the same plot

  plot( Adata[[1]]$Lentry2e[Adata[[1]]$t > warmUp], type = "l",
       main = "Hiring and Firing Rates", sub = "( Sector 2 only )",
       xlab = "Time", ylab = "Rate", col = colors[1],
       ylim = c( min( min( Adata[[1]]$Lentry2e[ Adata[[1]]$t > warmUp ],
                           Adata[[1]]$Lexit2e[ Adata[[1]]$t > warmUp ] ) ) ,
                 max( max( Adata[[1]]$Lentry2e[ Adata[[1]]$t > warmUp ],
                           Adata[[1]]$Lexit2e[ Adata[[1]]$t > warmUp ] ) ) ) )
  if(nExp > 1)
    for(k in 2 : nExp){
      lines(Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp], col = colors[k])
    }
  for(k in 1 : nExp){
    lines(Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp], col = colors[k], lty = 2)
  }

  legend(x = "topleft", legend = legends, inset = 0.03, cex = 0.8,
         lty = 1, lwd = 2.5, col = colors[1:nExp], adj = 0.1)
  legend(x = "topright", legend = c("Hiring", "Firing"), inset = 0.03,
         cex = 0.8, lty = c(1, 2), lwd = 2.5, adj = 0.1)

  # Each experiment averages with confidence and max/min intervals

  for(k in 1 : nExp){
    #Experiment k
    title <- as.expression( paste( "Hiring and Firing Rates (", legends[k], ")" ) )
    subTitle <- as.expression( bquote( paste( "( ", .(CI *100),
                                              "% confidence band in gray, min/max values in light gray, Sector 2 only )" ) ) )
    minY <- 0.99 * min( min( Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lexit2e)],
                             Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lentry2e)] ) )
    maxY <- 1.01 * max( max( Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lexit2e)],
                             Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$Lentry2e)] ) )
    plot(Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp], type = "l", main = title, sub = subTitle,
         xlab = "Time", ylab = "Rate", ylim = c(minY, maxY))
    polygon(c(1:Tmax, Tmax:1), c(pmin(Mdata[[k]]$Lentry2e[Mdata[[k]]$t > warmUp], maxY),
                                 rev(pmax(mdata[[k]]$Lentry2e[mdata[[k]]$t > warmUp], minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(Mdata[[k]]$Lexit2e[Mdata[[k]]$t > warmUp], maxY),
                                 rev(pmax(mdata[[k]]$Lexit2e[mdata[[k]]$t > warmUp], minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp] +
                                   qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lentry2e[Sdata[[k]]$t > warmUp] / sqrt(nSize),
                                 rev(Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp] -
                                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lentry2e[Sdata[[k]]$t > warmUp] / sqrt(nSize))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp] +
                                   qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lexit2e[Sdata[[k]]$t > warmUp] / sqrt(nSize),
                                 rev(Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp] -
                                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Lexit2e[Sdata[[k]]$t > warmUp] / sqrt(nSize))),
            col="gray70", border=NA)

    lines(Adata[[k]]$Lentry2e[Adata[[k]]$t > warmUp], type = "l")
    lines(Adata[[k]]$Lexit2e[Adata[[k]]$t > warmUp], type = "l", lty = 2)
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("Hiring", "Firing"),
           lty = c(1, 2), lwd = 2.5, col = "black")
  }

  #
  # ======= Wages and dispersion =======
  #

  # All experiments averages in the same plot

  plot( log0( Adata[[1]]$wAvgEmp[Adata[[1]]$t > warmUp] ), type = "l",
        main = "Wages Average and Dispersion", sub = "",
        xlab = "Time", ylab = "Logs", col = colors[1],
        ylim = c( min( min( log0( Adata[[1]]$wAvgEmp[ Adata[[1]]$t > warmUp ] ),
                            Adata[[1]]$wLogSDEmp[ Adata[[1]]$t > warmUp ] ) ) ,
                  max( max( log0( Adata[[1]]$wAvgEmp[ Adata[[1]]$t > warmUp ] ),
                            Adata[[1]]$wLogSDEmp[ Adata[[1]]$t > warmUp ] ) ) ) )
  if(nExp > 1)
    for(k in 2 : nExp){
      lines( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp] ), col = colors[k])
    }
  for(k in 1 : nExp){
    lines(Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp], col = colors[k], lty = 2)
  }

  legend(x = "topleft", legend = legends, inset = 0.03, cex = 0.8,
         lty = 1, lwd = 2.5, col = colors[1:nExp], adj = 0.1)
  legend(x = "bottomleft", legend = c("Avg. wage", "Std. dev."), inset = 0.03,
         cex = 0.8, lty = c(1, 2), lwd = 2.5, adj = 0.1)

  # Each experiment averages with confidence and max/min intervals

  for(k in 1 : nExp){
    #Experiment k
    title <- as.expression( paste( "Wages Average and Dispersion (", legends[k], ")" ) )
    subTitle <- as.expression( bquote( paste( "( ", .(CI *100),
                                              "% confidence band in gray, min/max values in light gray )" ) ) )
    minY <- 0.99 * min( min( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$wAvgEmp)] ),
                             Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$wLogSDEmp)] ) )
    maxY <- 1.01 * max( max( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$wAvgEmp)] ),
                             Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp & !is.nan(Adata[[k]]$wLogSDEmp)] ) )
    plot( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp] ), type = "l", main = title, sub = subTitle,
         xlab = "Time", ylab = "Logs", ylim = c(minY, maxY))
    polygon(c(1:Tmax, Tmax:1), c(pmin( log0( Mdata[[k]]$wAvgEmp[Mdata[[k]]$t > warmUp] ), maxY),
                                 rev(pmax( log0( mdata[[k]]$wAvgEmp[mdata[[k]]$t > warmUp] ), minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(pmin(Mdata[[k]]$wLogSDEmp[Mdata[[k]]$t > warmUp], maxY),
                                 rev(pmax(mdata[[k]]$wLogSDEmp[mdata[[k]]$t > warmUp], minY))),
            col="gray90", border=NA)
    polygon(c(1:Tmax, Tmax:1), c( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp] +
                                        qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wAvgEmp[Sdata[[k]]$t > warmUp] / sqrt(nSize) ),
                                  rev( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp] -
                                             qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wAvgEmp[Sdata[[k]]$t > warmUp] / sqrt(nSize) ))),
            col="gray70", border=NA)
    polygon(c(1:Tmax, Tmax:1), c(Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp] +
                                   qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wLogSDEmp[Sdata[[k]]$t > warmUp] / sqrt(nSize),
                                 rev(Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp] -
                                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$wLogSDEmp[Sdata[[k]]$t > warmUp] / sqrt(nSize))),
            col="gray70", border=NA)

    lines( log0( Adata[[k]]$wAvgEmp[Adata[[k]]$t > warmUp] ), type = "l")
    lines(Adata[[k]]$wLogSDEmp[Adata[[k]]$t > warmUp], type = "l", lty = 2)
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("Avg. wage", "Std. dev."),
           lty = c(1, 2), lwd = 2.5, col = "black")
  }

  #
  # === Bandpass filter and lag structure analysis ===
  #

  for(k in 1 : nExp){ # Experiment k

    # filtered vacancy, unemployment and productivity
    title <- as.expression( paste( "Shimer Puzzle (", legends[k], ")" ) )
    subTitle <- "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12, Sector 2 only )"

    Aavg2e.bpf <- bkfilter(log0(Adata[[k]]$Aavg2e), pl = lowP, pu = highP, nfix = bpfK)
    Lvacan2e.bpf <- bkfilter(Adata[[k]]$Lvacan2e, pl = lowP, pu = highP, nfix = bpfK)
    Ue.bpf <- bkfilter(Adata[[k]]$Ue, pl = lowP, pu = highP, nfix = bpfK)

    plot(Lvacan2e.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(Lvacan2e.bpf$cycle[c(warmUp + 1 : Tmax)])],
         type = "l", col = "green", main = title, sub = subTitle, xlab = "Time", ylab = "")
    lines(Aavg2e.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(Aavg2e.bpf$cycle[c(warmUp + 1 : Tmax)])],
          type = "l", col = "blue")
    lines(Ue.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(Ue.bpf$cycle[c(warmUp + 1 : Tmax)])],
          type = "l", col = "red")
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("Vacancy", "Productivity", "Unemployment"),
           lty = 1, lwd = 2.5, col = c("green", "blue", "red"))

    for(j in 1 : nSize){  # Execute for every Monte Carlo run

      # Monte carlo average growth rates
      gdp.growth[j] <- (log0(mcData[[k]][nTsteps,"GDP",j]) - log0(mcData[[k]][1,"GDP",j])) / nTsteps
      cReal.growth[j] <- (log0(mcData[[k]][nTsteps,"Creal",j]) - log0(mcData[[k]][1,"Creal",j])) / nTsteps
      iR.growth[j] <- (log0(mcData[[k]][nTsteps,"Ir",j]) - log0(mcData[[k]][1,"Ir",j])) / nTsteps
      Am.growth[j] <- (log0(mcData[[k]][nTsteps,"Am",j]) - log0(mcData[[k]][1,"Am",j])) / nTsteps
      Aavg2e.growth[j] <- (log0(mcData[[k]][nTsteps,"Aavg2e",j]) - log0(mcData[[k]][1,"Aavg2e",j])) / nTsteps
      wAvgEmp.growth[j] <- (log0(mcData[[k]][nTsteps,"wAvgEmp",j]) - log0(mcData[[k]][1,"wAvgEmp",j])) / nTsteps

      # Apply Baxter-King filter to the series
      gdp.bpf <- bkfilter(log0(mcData[[k]][ ,"GDP",j]), pl = lowP, pu = highP, nfix = bpfK)
      cReal.bpf <- bkfilter(log0(mcData[[k]][ ,"Creal",j]), pl = lowP, pu = highP, nfix = bpfK)
      iR.bpf <- bkfilter(log0(mcData[[k]][ ,"Ir",j]), pl = lowP, pu = highP, nfix = bpfK)
      Am.bpf <- bkfilter(log0(mcData[[k]][ ,"Am",j]), pl = lowP, pu = highP, nfix = bpfK)
      Aavg2e.bpf <- bkfilter(log0(mcData[[k]][ ,"Aavg2e",j]), pl = lowP, pu = highP, nfix = bpfK)
      wAvgEmp.bpf <- bkfilter(log0(mcData[[k]][ ,"wAvgEmp",j]), pl = lowP, pu = highP, nfix = bpfK)
      totDeb.bpf <- bkfilter(log0(mcData[[k]][ ,"Debtot1",j] + mcData[[k]][ ,"Debtot2",j]),
                             pl = lowP, pu = highP, nfix = bpfK)
      liqSale.bpf <- bkfilter((mcData[[k]][ ,"Wtot1",j] + mcData[[k]][ ,"Wtot2",j]) /
                                (mcData[[k]][ ,"Stot1",j] + mcData[[k]][ ,"Stot2",j]),
                              pl = lowP, pu = highP, nfix = bpfK)
      bankrup.bpf <- bkfilter(mcData[[k]][ ,"next2",j] / N2, pl = lowP, pu = highP, nfix = bpfK)
      EItot.bpf <- bkfilter(log0(mcData[[k]][ ,"EItot",j]), pl = lowP, pu = highP, nfix = bpfK)
      dNtot.bpf <- bkfilter(mcData[[k]][ ,"dNtot",j], pl = lowP, pu = highP, nfix = bpfK)
      Mutot.bpf <- bkfilter(mcData[[k]][ ,"Mutot",j], pl = lowP, pu = highP, nfix = bpfK)
      Ue.bpf <- bkfilter(mcData[[k]][ ,"Ue",j], pl = lowP, pu = highP, nfix = bpfK)
      Lvacan2e.bpf <- bkfilter(mcData[[k]][ ,"Lvacan2e",j], pl = lowP, pu = highP, nfix = bpfK)
      Lentry2e.bpf<- bkfilter(mcData[[k]][ ,"Lexit2e",j], pl = lowP, pu = highP, nfix = bpfK)
      Lexit2e.bpf<- bkfilter(mcData[[k]][ ,"Lexit2e",j], pl = lowP, pu = highP, nfix = bpfK)

      # Augmented Dickey-Fuller tests for unit roots
      gdp.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"GDP",j]))
      gdp.bpf.adf[[j]] <- adf.test(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      cReal.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Creal",j]))
      cReal.bpf.adf[[j]] <- adf.test(cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      iR.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Ir",j]))
      iR.bpf.adf[[j]] <- adf.test(iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Am.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Am",j]))
      Am.bpf.adf[[j]] <- adf.test(Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Aavg2e.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Aavg2e",j]))
      Aavg2e.bpf.adf[[j]] <- adf.test(Aavg2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      wAvgEmp.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"wAvgEmp",j]))
      wAvgEmp.bpf.adf[[j]] <- adf.test(wAvgEmp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])

      # Standard deviations of filtered series
      gdp.sd[j] <- sd(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      cReal.sd[j] <- sd(cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      iR.sd[j] <- sd(iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Am.sd[j] <- sd(Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Aavg2e.sd[j] <- sd(Aavg2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      wAvgEmp.sd[j] <- sd(wAvgEmp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])

      # Build the correlation structures
      gdp.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                          gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      cReal.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                            cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      iR.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                         iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Am.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                         Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Aavg2e.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                             Aavg2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      wAvgEmp.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                              wAvgEmp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)

      totDeb.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                             totDeb.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      liqSale.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                              liqSale.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      bankrup.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                              bankrup.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      EItot.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                            EItot.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      dNtot.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                            dNtot.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Mutot.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                            Mutot.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Ue.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                         Ue.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Lvacan2e.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                               Lvacan2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Lentry2e.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                               Lentry2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Lexit2e.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                              Lexit2e.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
    }

    # Applies t test to the mean lag results to test their significance (H0: lag < critCorr)
    for(i in 1 : (2 * lags + 1)){ #do for all lags
      if(i != lags + 1)  # don't try to compute autocorrelation at lag 0
        gdp.gdp.pval[i] <- t.test0(abs(unname(sapply(gdp.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      cReal.gdp.pval[i] <- t.test0(abs(unname(sapply(cReal.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      iR.gdp.pval[i] <- t.test0(abs(unname(sapply(iR.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Am.gdp.pval[i] <- t.test0(abs(unname(sapply(Am.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Aavg2e.gdp.pval[i] <- t.test0(abs(unname(sapply(Aavg2e.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      wAvgEmp.gdp.pval[i]<- t.test0(abs(unname(sapply(wAvgEmp.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      totDeb.gdp.pval[i] <- t.test0(abs(unname(sapply(totDeb.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      liqSale.gdp.pval[i] <- t.test0(abs(unname(sapply(liqSale.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      bankrup.gdp.pval[i] <- t.test0(abs(unname(sapply(bankrup.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      EItot.gdp.pval[i] <- t.test0(abs(unname(sapply(EItot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      dNtot.gdp.pval[i] <- t.test0(abs(unname(sapply(dNtot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Mutot.gdp.pval[i] <- t.test0(abs(unname(sapply(Mutot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Ue.gdp.pval[i] <- t.test0(abs(unname(sapply(Ue.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Lvacan2e.gdp.pval[i] <- t.test0(abs(unname(sapply(Lvacan2e.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Lentry2e.gdp.pval[i] <- t.test0(abs(unname(sapply(Lentry2e.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Lexit2e.gdp.pval[i] <- t.test0(abs(unname(sapply(Lexit2e.gdp, `[[`, "acf"))[i,]), critCorr, CI)
    }

    # Build summary statistics table (averages and standard errors)
    key.stats <- matrix(c(mean(gdp.growth), mean(cReal.growth), mean(iR.growth),
                          mean(Am.growth), mean(Aavg2e.growth), mean(wAvgEmp.growth),

                          sd(gdp.growth) / sqrt(nSize), sd(cReal.growth) / sqrt(nSize),
                          sd(iR.growth) / sqrt(nSize), sd(Am.growth) / sqrt(nSize),
                          sd(Aavg2e.growth)/ sqrt(nSize), sd(wAvgEmp.growth)/ sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Aavg2e.adf, `[[`, "statistic"))),
                          mean(unname(sapply(wAvgEmp.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Aavg2e.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(wAvgEmp.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Aavg2e.adf, `[[`, "p.value"))),
                          mean(unname(sapply(wAvgEmp.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Aavg2e.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(wAvgEmp.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Aavg2e.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(wAvgEmp.bpf.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Aavg2e.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(wAvgEmp.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Aavg2e.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(wAvgEmp.bpf.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Aavg2e.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(wAvgEmp.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(gdp.sd), mean(cReal.sd), mean(iR.sd), mean(Am.sd),
                          mean(Aavg2e.sd), mean(wAvgEmp.sd),

                          sd(gdp.sd) / sqrt(nSize), sd(cReal.sd) / sqrt(nSize),
                          sd(iR.sd) / sqrt(nSize), sd(Am.sd) / sqrt(nSize),
                          sd(Aavg2e.sd) / sqrt(nSize), sd(wAvgEmp.sd) / sqrt(nSize),

                          1, mean(cReal.sd) / mean(gdp.sd), mean(iR.sd) / mean(gdp.sd),
                          mean(Am.sd) / mean(gdp.sd), mean(Aavg2e.sd) / mean(gdp.sd),
                          mean(wAvgEmp.sd) / mean(gdp.sd) ),

                        ncol = 6, byrow = T)
    colnames( key.stats ) <- c( "GDP (output)", "Consumption", "Investment", "Prod. (all)", "Prod. (S. 2)", "Wage")
    rownames( key.stats ) <- c( "avg. growth rate", " (s.e.)",
                                "ADF test (logs)", " (s.e.)", " (p-val.)", " (s.e.)",
                                "ADF test (bpf)", " (s.e.)", " (p-val.)", " (s.e.)",
                                " s.d. (bpf)", " (s.e.)",
                                " relative s.d. (GDP)" )

    textplot( format( round( key.stats, digits = 4), nsmall = 4 ), cmar = 2, cex = 1.0 )
    title <- as.expression( paste( "Key statistics and unit roots tests for cycles (", legends[k], ")" ) )
    subTitle <- paste( eval( bquote(paste0( "( bpf: Baxter-King bandpass-filtered series, low = ", .(lowP),
                                            "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                            " / MC runs = ", .(nSize), " )" ) ) ),
                       eval( bquote( paste0( "( ADF test H0: there are unit roots / non-stationary at ",
                                             .( (1 - CI) * 100),"% level )" ) ) ), sep ="\n" )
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

                            colMeans(t(unname(sapply(Ue.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Ue.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Ue.gdp.pval,

                            colMeans(t(unname(sapply(Aavg2e.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Aavg2e.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Aavg2e.gdp.pval,


                            colMeans(t(unname(sapply(wAvgEmp.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(wAvgEmp.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            wAvgEmp.gdp.pval,


                            colMeans(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Mutot.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Mutot.gdp.pval,

                            colMeans(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(totDeb.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            totDeb.gdp.pval,

                            colMeans(t(unname(sapply(Lvacan2e.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Lvacan2e.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Lvacan2e.gdp.pval,

                            colMeans(t(unname(sapply(Lentry2e.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Lentry2e.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Lentry2e.gdp.pval,

                            colMeans(t(unname(sapply(Lexit2e.gdp, `[[`, "acf"))), na.rm = T),
                            colSds(t(unname(sapply(Lexit2e.gdp, `[[`, "acf"))), na.rm = T) / sqrt(nSize),
                            Lexit2e.gdp.pval),

                            ncol = 2 * lags + 1, byrow = T)
    colnames( corr.struct ) <- gdp.gdp[[1]]$lag
    rownames( corr.struct ) <- c( "GDP (output)", " (s.e.)", " (p-val.)",
                                  "Consumption", " (s.e.)", " (p-val.)",
                                  "Investment", " (s.e.)", " (p-val.)",
                                  "Unempl. rate", " (s.e.)", " (p-val.)",
                                  "Prod. (Sector 2)", " (s.e.)", " (p-val.)",
                                  "Wage", " (s.e.)", " (p-val.)",
                                  "Mark-up", " (s.e.)", " (p-val.)",
                                  "Total firm debt", " (s.e.)", " (p-val.)",
                                  "Vacancy rate", " (s.e.)", " (p-val.)",
                                  "Hiring rate", " (s.e.)", " (p-val.)",
                                  "Firing rate", " (s.e.)", " (p-val.)")

    textplot( format( round( corr.struct, digits = 4), nsmall = 4 ), cmar = 1, cex = 1.0 )
    title <- as.expression( paste( "Correlation structure for GDP (", legends[k], ")" ) )
    subTitle <- paste( eval( bquote( paste0( "( non-rate/ratio series are Baxter-King bandpass-filtered, low = ",
                                             .(lowP), "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                             " / MC runs = ", .(nSize), " )" ) ) ),
                       eval( bquote ( paste0( "( test H0: lag coefficient is not significant at ",
                                              .( (1 - CI) * 100),"% level )" ) ) ), sep ="\n" )
    title( main = title, sub = subTitle )

    # Write tables to the disk as CSV files for Excel
    write.csv(key.stats, paste0(folder, "/", baseName, "", k, "_key_stats.csv"))
    write.csv(corr.struct, paste0(folder, "/", baseName, "", k, "_corr_struct.csv"))
  }

  #
  # ======= Sensitivity analysis of experiments on regimes =======
  #

  cat( "Running sensitivity analysis...\n")

  numStats <- 10 # number of statistics to run sensitivity analysis

  stats <- array(dim = c(numStats, 4, nExp))
  labels <- list()
  temp <- matrix(nrow = nTsteps - warmUp, ncol = nSize)

  # Collect the data for each experiment

  for(k in 1 : nExp){

    labels[[1]] <- "GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in ( warmUp + 1 ) : nTsteps)
        if(i == 1) temp[i - warmUp,j] <- 0 else temp[i - warmUp,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                                                         log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[1, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[2]] <- "Std. dev. of GDP growth rate"
    # Calculates periodic GDP growth rates for each MC series
    for(j in 1 : nSize)
      for(i in ( warmUp + 1 ) : nTsteps)
        if(i == 1)
          temp[i - warmUp,j] <- 0 else temp[i - warmUp,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                                                log0(mcData[[k]][i - 1,"GDP",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[2, ,k] <- c(mean(colSds(temp)), sd(colSds(temp)),
                      min(colSds(temp)), max(colSds(temp)))

    labels[[3]] <- "Likelihood of crises in GDP"
    # Mark crises periods (= 1) when GDP growth is less than -3%
    for(j in 1 : nSize){
      for(i in ( warmUp + 1 ) : nTsteps){
        if(i == 1){
          temp[i - warmUp,j] <- 0
        }
        else{
          if(log0(mcData[[k]][i,"GDP",j]) - log0(mcData[[k]][i - 1,"GDP",j]) < -0.03){
            temp[i - warmUp,j] <- 1
          }
          else{
            temp[i - warmUp,j] <- 0
          }
        }
      }
    }
    # Save full statistics
    stats[3, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[4]] <- "Prod. growth rate (Sector 2)"
    # Calculates periodic productivity growth rates for each MC series
    for(j in 1 : nSize)
      for(i in ( warmUp + 1 ) : nTsteps)
        if(i == 1) temp[i - warmUp,j] <- 0 else temp[i - warmUp,j] <- (log0(mcData[[k]][i,"Aavg2e",j]) -
                                                                         log0(mcData[[k]][i - 1,"Aavg2e",j]))
    # Remove +/-infinite values and replace by +/-10
    temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
    # Save full statistics
    stats[4, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[5]] <- "Unemployment rate"
    # Save full statistics directly
    stats[5, ,k] <- c(mean(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Ue", ])), sd(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Ue", ])),
                      min(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Ue", ])), max(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Ue", ])))

    labels[[6]] <- "Freq. of full employment"
    # Format full employment MC series (1 = full employment, 0 = otherwise)
    for(j in 1 : nSize)
      for(i in ( warmUp + 1 ) : nTsteps)
        if(mcData[[k]][i,"Ue",j] == 0) temp[i - warmUp,j] <- 1 else temp[i - warmUp,j] <- 0
    # Save full employment statistics
    stats[6, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                      min(colMeans(temp)), max(colMeans(temp)))

    labels[[7]] <- "Employment time"
    # Save full statistics directly
    stats[7, ,k] <- c(mean(colMeans(mcData[[k]][ - ( 0 : warmUp ),"TeAvg", ])), sd(colMeans(mcData[[k]][ - ( 0 : warmUp ),"TeAvg", ])),
                      min(colMeans(mcData[[k]][ - ( 0 : warmUp ),"TeAvg", ])), max(colMeans(mcData[[k]][ - ( 0 : warmUp ),"TeAvg", ])))

    labels[[8]] <- "Vacancy rate"
    # Save full statistics directly
    stats[8, ,k] <- c(mean(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Lvacan2e", ])), sd(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Lvacan2e", ])),
                      min(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Lvacan2e", ])), max(colMeans(mcData[[k]][ - ( 0 : warmUp ),"Lvacan2e", ])))

    labels[[9]] <- "Std. dev. of log wage"
    # Save full statistics directly
    temp <- mcData[[k]][ - ( 0 : warmUp ),"wLogSDEmp", ]
    temp[ ! is.finite( temp ) ] <- NA
    stats[9, ,k] <- c( mean(colMeans(temp, na.rm = T)), sd(colMeans(temp, na.rm = T)),
                       min(colMeans(temp, na.rm = T)), max(colMeans(temp, na.rm = T)) )

    labels[[10]] <- "Inflation rate"
    # Save full statistics directly
    stats[10, ,k] <- c(mean(colMeans(mcData[[k]][ - ( 0 : warmUp ),"diff_cpi", ])), sd(colMeans(mcData[[k]][ - ( 0 : warmUp ),"diff_cpi", ])),
                       min(colMeans(mcData[[k]][ - ( 0 : warmUp ),"diff_cpi", ])), max(colMeans(mcData[[k]][ - ( 0 : warmUp ),"diff_cpi", ])))
  }

  rm(temp)

  # Build case statistics table

  cases.stats <- stats[ , , 1 ]
  cases.labels <- c( "Avg[1]", "SD[1]", "Min[1]", "Max[1]" )

  if( nExp > 1 ){

    # Print graphics for each statistics

    for(k in 1 : numStats){

      title <- labels[k]
      subTitle <- as.expression(bquote(paste("(", .(CI *100), "% confidence band in gray, min/max values in light gray)")))
      plot( stats[k,1, ], xaxt = "n", type = "l", main = title, sub = subTitle, xlab = "Regime",
            ylab = "", ylim = c( min( stats[ k, 3, ] ), max( stats[ k, 4, ] ) ) )
      axis( 1, at = 1 : nExp, labels = expVal[ 1 : nExp ] )
      polygon( c( 1 : nExp, rev( 1 : nExp ) ), c( stats[ k, 3, ], rev( stats[ k, 4, ] ) ),
               col = "gray90", border = NA )
      polygon( c( 1 : nExp, rev( 1 : nExp ) ),
               c( stats[ k, 1, ] + qnorm( 1 - ( 1 - CI ) / 2 ) * stats[ k, 2, ] / sqrt( nTsteps ),
                  rev( stats[ k, 1, ] - qnorm( 1 - ( 1 - CI ) / 2) * stats[ k, 2, ] / sqrt( nTsteps ) ) ),
               col = "gray70", border = NA)
      lines( stats[ k, 1, ], type = "l" )
    }

    # Create 2D stats table

    for(k in 2 : nExp){
      cases.stats <- cbind( cases.stats, stats[ , , k ] )
      cases.labels <- cbind( cases.labels, c( paste0( "Avg[", k, "]" ), paste0( "SD[", k, "]" ),
                                              paste0( "Min[", k, "]" ), paste0( "Max[", k, "]" ) ) )
    }
  }

  # Print cases table
  colnames( cases.stats ) <- cases.labels
  rownames( cases.stats ) <- labels

  textplot( format( round( cases.stats, digits = 4), nsmall = 4 ), cmar = 1, cex = 1.0 )
  title <- as.expression( paste( "Sensitivity Analysis ( all cases )" ) )
  subTitle <- ""
  title( main = title, sub = subTitle )

  # Write table to the disk as CSV files for Excel
  write.csv( cases.stats, paste0(folder, "/", baseName, "", k, "_cases_stats.csv"))

  #
  # ======= Shimer 2005 analysis of experiments =======
  #

  cat( "Running Shimer analysis...\n" )

  smoothing <- 1e5    # HP filter smoothing factor (lambda)
  numStats <- 7       # number of Shimer statistics to create

  shimer.stats <- shimer.trends <- array( dim = c( numStats, nTsteps - warmUp, nExp ) )
  temp.stats <- temp.trends <- array( dim = c( numStats, nTsteps - warmUp ) )
  shimer.labels <- list( "u", "v", "v/u", "f", "s", "p", "w" )

  # Calculate the data for each experiment and present it

  for( k in 1 : nExp ){

    # compute statistics and find a nice case to present

    R2.total <- -1
    for( j in 1 : nSize ){

      laborForce <- mcData[[k]][ - ( 0 : warmUp ), "Le", j ]

      # Calculates detrended unemployment for selected MC series
      temp.trends[ 1, ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "Ue", j ] * laborForce, smoothing )$trend )
      for( i in ( warmUp + 1 ) : nTsteps )
        temp.stats[ 1, i - warmUp ] <- log0( mcData[[k]][ i, "Ue", j ] * laborForce[ i - warmUp ] ) - temp.trends[ 1, i - warmUp ]

      # Calculates detrended job vacancies for selected MC series
      temp.trends[ 2, ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "Lvacan2e", j ] * laborForce, smoothing )$trend )
      for( i in ( warmUp + 1 ) : nTsteps )
        temp.stats[ 2, i - warmUp ] <- log0( mcData[[k]][ i, "Lvacan2e", j ] * laborForce[ i - warmUp ] ) - temp.trends[ 2, i - warmUp ]

      # Calculates detrended job vacancies/unemployment ratio for selected MC series
      temp.trends[ 3, ] <- hpfilter( temp.stats[ 2, ] - temp.stats[ 1, ], smoothing )$trend
      temp.stats[ 3, ] <- temp.stats[ 2, ] - temp.stats[ 1, ]

      # Calculates detrended job-finding rate for selected MC series
      temp.trends[ 4, ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "Lentry2e", j ] * laborForce, smoothing )$trend )
      for( i in ( warmUp + 1 ) : nTsteps )
        temp.stats[ 4, i - warmUp ] <- log0( mcData[[k]][ i, "Lentry2e", j ] * laborForce[ i - warmUp ] ) - temp.trends[ 4, i - warmUp ]

      # Calculates detrended wage for selected MC series
      temp.trends[ 7, ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "wAvgRealEmp", j ], smoothing )$trend )
      for( i in ( warmUp + 1 ) : nTsteps )
        temp.stats[ 7, i - warmUp ] <- log0( mcData[[k]][ i, "wAvgRealEmp", j ] ) - temp.trends[ 7, i - warmUp ]

      R2.bever <- summary( lm( temp.stats[ 2, ] ~ temp.stats[ 1, ] ) )$adj.r.squared
      R2.match <- summary( lm( temp.stats[ 4, ] ~ temp.stats[ 3, ] ) )$adj.r.squared
      R2.wagec <- summary( lm( temp.stats[ 7, ] ~ temp.stats[ 1, ] ) )$adj.r.squared
      if( ( R2.bever + R2.match + R2.wagec ) > R2.total ){
        mcCase <- j
        shimer.trends[ , , k ] <- temp.trends
        shimer.stats[ , , k ] <- temp.stats
        R2.total <- R2.bever + R2.match + R2.wagec
      }
    }

    cat( " Experiment", k, ": MC run #", mcCase, "selected\n" )

    # Calculates detrended separation rate for selected MC series
    shimer.trends[ 5, , k ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "Lexit2e", mcCase ] * laborForce, smoothing )$trend )
    for( i in ( warmUp + 1 ) : nTsteps )
      shimer.stats[ 5, i - warmUp, k ] <- log0( mcData[[k]][ i, "Lexit2e", mcCase ] * laborForce[ i - warmUp ] ) - shimer.trends[ 5, i - warmUp , k ]

    # Calculates detrended per worker production for selected MC series
    shimer.trends[ 6, , k ] <- log0( hpfilter( mcData[[k]][ - ( 0 : warmUp ), "Aavg2e", mcCase ], smoothing )$trend )
    for( i in ( warmUp + 1 ) : nTsteps )
      shimer.stats[ 6, i - warmUp, k ] <- log0( mcData[[k]][ i, "Aavg2e", mcCase ] ) - shimer.trends[ 6, i - warmUp , k ]

    # Plot graphs

    plot( shimer.stats[ 1, , k ], shimer.stats[ 2, , k ], xlim = c( -2, 2 ), ylim = c( -2, 2),
          main = paste( "Beveridge Curve (", legends[k], ")" ),
          sub = paste( "( MC case selected:", mcCase, ")" ),
          xlab = "Unemployment rate", ylab = "Vacancy rate" )
    abline( lm( shimer.stats[ 2, , k ] ~ shimer.stats[ 1, , k ] ), col = "gray70" )
    legend( x = "topright", inset = 0.03, cex = 0.8, adj = 0.1,
            sprintf( "Adj. R-squared = %.2f",
                     summary( lm( shimer.stats[ 2, , k ] ~ shimer.stats[ 1, , k ] ) )$adj.r.squared ) )

    plot( shimer.stats[ 3, , k ], shimer.stats[ 4, , k ], xlim = c( -2, 2 ), ylim = c( -1, 1),
          main = paste( "Matching Function (", legends[k], ")" ),
          sub = paste( "( MC case selected:", mcCase, ")" ),
          xlab = "Vacancies/unemployment ratio", ylab = "Job-finding rate" )
    abline( lm( shimer.stats[ 4, , k ] ~ shimer.stats[ 3, , k ] ), col = "gray70" )
    legend( x = "topright", inset = 0.03, cex = 0.8, adj = 0.1,
            sprintf( "Adj. R-squared = %.2f",
                     summary( lm( shimer.stats[ 4, , k ] ~ shimer.stats[ 3, , k ] ) )$adj.r.squared ) )

    plot( exp( shimer.trends[ 5, , k ] + shimer.stats[ 5, , k ] ) / laborForce, type = "l",
          main = paste( "Periodic Separation Probability(", legends[k], ")" ),
          sub = paste( "( MC case selected:", mcCase, ")" ),
          xlab = "", ylab = "" )
    lines( exp( shimer.trends[ 5, , k ] ) / laborForce, type = "l", lwd = 2 )

    plot( shimer.trends[ 6, , k ] + shimer.stats[ 6, , k ], type = "l",
          main = paste( "Average Labor Productivity (", legends[k], ")" ),
          sub = paste( "( MC case selected:", mcCase, "/ Sector 2 only )" ),
          xlab = "", ylab = "Logs" )
    lines( shimer.trends[ 6, , k ], type = "l", lwd = 2 )

    twoord.plot( 1 : ( nTsteps - warmUp ), shimer.stats[ 3, , k ],
                 1 : ( nTsteps - warmUp ), shimer.stats[ 6, , k ], type = "l",
                 main = paste( "Vacancy-Unemployment & Productivity (", legends[k], ")" ),
                 sub = paste( "( MC case selected:", mcCase, "/ Sector 2 productivity )" ),
                 xlab = "", ylab = "Vacancy-unemployment rate",
                 rylab = "Average labor productivity", rcol = "blue",
                 lylim = c( -8, 8 ), rylim = c( -0.2, 0.2 ) )
    legend( x = "topleft", inset = 0.03, cex = 0.8,
           legend = c("Vacancy-unemployment", "Productivity"),
           lwd = 2.5, col = c( "black", "blue" ) )

    plot( shimer.stats[ 1, , k ], shimer.stats[ 7, , k ], xlim = c( -2, 2 ), ylim = c( -0.2, 0.2 ),
          main = paste( "Wage Curve (", legends[k], ")" ),
          sub = paste( "( MC case selected:", mcCase, ")" ),
          xlab = "Unemployment rate", ylab = "Real wage (logs)" )
    abline( lm( shimer.stats[ 7, , k ] ~ shimer.stats[ 1, , k ] ), col = "gray70" )
    legend( x = "topright", inset = 0.03, cex = 0.8, adj = 0.1,
            sprintf( "Adj. R-squared = %.2f",
                     summary( lm( shimer.stats[ 7, , k ] ~ shimer.stats[ 1, , k ] ) )$adj.r.squared ) )

    shimer.results <- matrix( c(
      sd( shimer.stats[ 1, , k ] ), sd( shimer.stats[ 2, , k ] ), sd( shimer.stats[ 3, , k ] ),
      sd( shimer.stats[ 4, , k ] ), sd( shimer.stats[ 5, , k ] ), sd( shimer.stats[ 6, , k ] ),

      acf( shimer.stats[ 1, , k ], plot = F )$acf[2], acf( shimer.stats[ 2, , k ], plot = F )$acf[2], acf( shimer.stats[ 3, , k ], plot = F )$acf[2],
      acf( shimer.stats[ 4, , k ], plot = F )$acf[2], acf( shimer.stats[ 5, , k ], plot = F )$acf[2], acf( shimer.stats[ 6, , k ], plot = F )$acf[2],

      1, cor(  shimer.stats[ 1, , k ], shimer.stats[ 2, , k ] ), cor(  shimer.stats[ 1, , k ], shimer.stats[ 3, , k ] ),
      cor(  shimer.stats[ 1, , k ], shimer.stats[ 4, , k ] ), cor(  shimer.stats[ 1, , k ], shimer.stats[ 5, , k ] ),
      cor(  shimer.stats[ 1, , k ], shimer.stats[ 6, , k ] ),

      NA, 1, cor(  shimer.stats[ 2, , k ], shimer.stats[ 3, , k ] ), cor(  shimer.stats[ 2, , k ], shimer.stats[ 4, , k ] ),
      cor(  shimer.stats[ 2, , k ], shimer.stats[ 5, , k ] ), cor(  shimer.stats[ 2, , k ], shimer.stats[ 6, , k ] ),

      NA, NA, 1, cor(  shimer.stats[ 3, , k ], shimer.stats[ 4, , k ] ), cor(  shimer.stats[ 3, , k ], shimer.stats[ 5, , k ] ),
      cor(  shimer.stats[ 3, , k ], shimer.stats[ 6, , k ] ),

      NA, NA, NA, 1, cor(  shimer.stats[ 4, , k ], shimer.stats[ 5, , k ] ), cor(  shimer.stats[ 4, , k ], shimer.stats[ 6, , k ] ),

      NA, NA, NA, NA, 1, cor(  shimer.stats[ 5, , k ], shimer.stats[ 6, , k ] ),

      NA, NA, NA, NA, NA, 1
    ), ncol = 6, byrow = T )

    # Print cases table

    colnames( shimer.results ) <- unlist( shimer.labels )[ 1 : 6 ]
    rownames( shimer.results ) <- cbind( c( "Standard deviation", "Quarterly autocorrelation",
                                            unlist( shimer.labels )[ 1 : 6 ] ) )
    plot.results <- format( round( shimer.results, digits = 3), nsmall = 3 )
    plot.results[ grep( "NA", plot.results ) ] <- ""
    textplot( plot.results, cmar = 1, cex = 1.0 )
    title <- as.expression( paste( "Summary Statistics (", legends[k], ")" ) )
    subTitle <- ""
    title( main = title, sub = subTitle )
  }

  rm( temp.stats, temp.trends )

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