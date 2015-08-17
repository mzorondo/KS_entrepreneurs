#******************************************************************
#
# --------------- K+S 2010 LSD Statistical Analysis ---------------
#
#******************************************************************

#******************************************************************
#
# ------------ Read Monte Carlo experiment files ----------------
#
#******************************************************************

folder   <- "data"                    # data files folder
baseName <- "Sim1"                    # data files base name (same as .lsd file)
baseName <- "JEDC2010_configuration_3_MC_runs"
nExp <- 1                             # number of experiments (partially build)
iniDrop <- 0                          # initial time steps to drop from analysis (0=none)
nKeep <- -1                           # number of time steps to keep (-1=all)

expName <- ""                         # experiment name
expVal <- c( "", "", "", "", "" )     # case parameter values

# Aggregated variables to use
aggrVars <- c( "GDP", "EItot", "SItot", "Ntot", "dNtot", "Qtot1", "Qtot2", "Creal",
               "Ir", "Debtot1", "Debtot2", "Pitot1", "Pitot2", "Wtot1", "Wtot2",
               "LD", "U", "w", "diff_w", "ppi", "cpi", "diff_cpi", "Am", "A_sd",
               "Am1", "Am2", "next1", "next2", "rw", "Mutot", "G", "Tax", "Def",
               "Deb", "DefonGDP", "DebonGDP", "H1", "H2", "N2lI", "N2hI", "N2lEI",
               "N2hEI", "DF1", "DF2", "Stot1", "Stot2" )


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
    myFiles <- list.files( path = folder, pattern = paste0( baseName, "_", k, "_[0-9]+.res" ),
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
  write.csv( Adata[[ k ]], paste0( folder, "/", baseName, "_", k, "_aggr_avg.csv" ),
             row.names = FALSE )
  write.csv( Sdata[[ k ]], paste0( folder, "/", baseName, "_", k, "_aggr_sd.csv" ),
             row.names = FALSE )
  write.csv( Mdata[[ k ]], paste0( folder, "/", baseName, "_", k, "_aggr_max.csv" ),
             row.names = FALSE )
  write.csv( mdata[[ k ]], paste0( folder, "/", baseName, "_", k, "_aggr_min.csv" ),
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
    legends[k] <- paste( expName, expVal[k] )
}

# Number of periods to show in graphics
Tmax <- nTsteps - warmUp

# Calculates the critical correlation limit for significance (under heroic assumptions!)
critCorr <- qnorm(1-(1-CI)/2) / sqrt(nTsteps)


# ==== Main code ====

# Create vectors and lists to hold the Monte Carlo results
gdp.growth <- cReal.growth <- iR.growth <- Am.growth <-
  gdp.sd <- cReal.sd <- iR.sd <- Am.sd <- vector(mode = "numeric", length = nSize)
gdp.gdp.pval <- cReal.gdp.pval <- iR.gdp.pval <- Am.gdp.pval <- totDeb.gdp.pval <-
  liqSale.gdp.pval <- bankrup.gdp.pval <- EItot.gdp.pval <- dNtot.gdp.pval <-
  Mutot.gdp.pval <- U.gdp.pval <- vector(mode = "numeric", length = nExp)
gdp.adf <- cReal.adf <- iR.adf <- Am.adf <- gdp.bpf.adf <- cReal.bpf.adf <-
  iR.bpf.adf <- Am.bpf.adf <- gdp.gdp <- cReal.gdp <- iR.gdp <- Am.gdp <-
  totDeb.gdp <- liqSale.gdp <- bankrup.gdp <- EItot.gdp <- dNtot.gdp <-
  Mutot.gdp <- U.gdp <- list()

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
        main = "GDP, Consumption and Investment ( all experiments )", xlab = "Time", ylab = "Logs",
        col = colors[1], ylim = c( log0( min( Adata[[1]]$Ir[ Adata[[1]]$t > warmUp ] ) ),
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
  # === GDP, consumption, investment and productivity analysis, bandpass filter and lag structure ===
  #

  for(k in 1 : nExp){ # Experiment k

    # filtered GDP, consumption and investment cycles graphic
    title <- as.expression( paste( "GDP cycles (", legends[k], ")" ) )
    subTitle <- "( Baxter-King bandpass-filtered, low = 6Q / high = 32Q / order = 12 )"

    gdp.bpf <- bkfilter(log0(Adata[[k]]$GDP), pl = lowP, pu = highP, nfix = bpfK)
    cReal.bpf <- bkfilter(log0(Adata[[k]]$Creal), pl = lowP, pu = highP, nfix = bpfK)
    iR.bpf <- bkfilter(log0(Adata[[k]]$Ir), pl = lowP, pu = highP, nfix = bpfK)
    Am.bpf <- bkfilter(log0(Adata[[k]]$Am), pl = lowP, pu = highP, nfix = bpfK)
    plot(iR.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(iR.bpf$cycle[c(warmUp + 1 : Tmax)])],
         type = "l", col = "green", main = title, sub = subTitle, xlab = "Time", ylab = "")
    lines(cReal.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(cReal.bpf$cycle[c(warmUp + 1 : Tmax)])],
          type = "l", col = "red")
    lines(gdp.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(gdp.bpf$cycle[c(warmUp + 1 : Tmax)])],
          type = "l", col = "black")
    lines(Am.bpf$cycle[c(warmUp + 1 : Tmax)][!is.nan(Am.bpf$cycle[c(warmUp + 1 : Tmax)])],
          type = "l", col = "blue")
    legend(x = "topleft", inset = 0.03, cex = 0.8, legend = c("GDP", "Cons.", "Inv.", "Prod."),
           lty = 1, lwd = 2.5, col = c("black", "red", "green", "blue"))

    for(j in 1 : nSize){  # Execute for every Monte Carlo run

      # Monte carlo average growth rates
      gdp.growth[j] <- (log0(mcData[[k]][nTsteps,"GDP",j]) - log0(mcData[[k]][1,"GDP",j])) / nTsteps
      cReal.growth[j] <- (log0(mcData[[k]][nTsteps,"Creal",j]) - log0(mcData[[k]][1,"Creal",j])) / nTsteps
      iR.growth[j] <- (log0(mcData[[k]][nTsteps,"Ir",j]) - log0(mcData[[k]][1,"Ir",j])) / nTsteps
      Am.growth[j] <- (log0(mcData[[k]][nTsteps,"Am",j]) - log0(mcData[[k]][1,"Am",j])) / nTsteps

      # Apply Baxter-King filter to the series
      gdp.bpf <- bkfilter(log0(mcData[[k]][ ,"GDP",j]), pl = lowP, pu = highP, nfix = bpfK)
      cReal.bpf <- bkfilter(log0(mcData[[k]][ ,"Creal",j]), pl = lowP, pu = highP, nfix = bpfK)
      iR.bpf <- bkfilter(log0(mcData[[k]][ ,"Ir",j]), pl = lowP, pu = highP, nfix = bpfK)
      Am.bpf <- bkfilter(log0(mcData[[k]][ ,"Am",j]), pl = lowP, pu = highP, nfix = bpfK)
      totDeb.bpf <- bkfilter(log0(mcData[[k]][ ,"Debtot1",j] + mcData[[k]][ ,"Debtot2",j]),
                             pl = lowP, pu = highP, nfix = bpfK)
      liqSale.bpf <- bkfilter((mcData[[k]][ ,"Wtot1",j] + mcData[[k]][ ,"Wtot2",j]) /
                                (mcData[[k]][ ,"Stot1",j] + mcData[[k]][ ,"Stot2",j]),
                              pl = lowP, pu = highP, nfix = bpfK)
      bankrup.bpf <- bkfilter(mcData[[k]][ ,"next2",j] / N2, pl = lowP, pu = highP, nfix = bpfK)
      EItot.bpf <- bkfilter(log0(mcData[[k]][ ,"EItot",j]), pl = lowP, pu = highP, nfix = bpfK)
      dNtot.bpf <- bkfilter(mcData[[k]][ ,"dNtot",j], pl = lowP, pu = highP, nfix = bpfK)
      Mutot.bpf <- bkfilter(mcData[[k]][ ,"Mutot",j], pl = lowP, pu = highP, nfix = bpfK)
      U.bpf <- bkfilter(mcData[[k]][ ,"U",j], pl = lowP, pu = highP, nfix = bpfK)

      # Augmented Dickey-Fuller tests for unit roots
      gdp.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"GDP",j]))
      gdp.bpf.adf[[j]] <- adf.test(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      cReal.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Creal",j]))
      cReal.bpf.adf[[j]] <- adf.test(cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      iR.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Ir",j]))
      iR.bpf.adf[[j]] <- adf.test(iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Am.adf[[j]] <- adf.test(log0(mcData[[k]][ ,"Am",j]))
      Am.bpf.adf[[j]] <- adf.test(Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])

      # Standard deviations of filtered series
      gdp.sd[j] <- sd(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      cReal.sd[j] <- sd(cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      iR.sd[j] <- sd(iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])
      Am.sd[j] <- sd(Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1])

      # Build the correlation structures
      gdp.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                          gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      cReal.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                            cReal.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      iR.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                         iR.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
      Am.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                         Am.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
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
      U.gdp[[j]] <- ccf(gdp.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1],
                        U.bpf$cycle[(bpfK + 1) : (nTsteps - bpfK), 1], lag.max = lags, plot = F)
    }

    # Applies t test to the mean lag results to test their significance (H0: lag < critCorr)
    for(i in 1 : (2 * lags + 1)){ #do for all lags
      if(i != lags + 1)  # don't try to compute autocorrelation at lag 0
        gdp.gdp.pval[i] <- t.test0(abs(unname(sapply(gdp.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      cReal.gdp.pval[i] <- t.test0(abs(unname(sapply(cReal.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      iR.gdp.pval[i] <- t.test0(abs(unname(sapply(iR.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Am.gdp.pval[i] <- t.test0(abs(unname(sapply(Am.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      totDeb.gdp.pval[i] <- t.test0(abs(unname(sapply(totDeb.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      liqSale.gdp.pval[i] <- t.test0(abs(unname(sapply(liqSale.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      bankrup.gdp.pval[i] <- t.test0(abs(unname(sapply(bankrup.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      EItot.gdp.pval[i] <- t.test0(abs(unname(sapply(EItot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      dNtot.gdp.pval[i] <- t.test0(abs(unname(sapply(dNtot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      Mutot.gdp.pval[i] <- t.test0(abs(unname(sapply(Mutot.gdp, `[[`, "acf"))[i,]), critCorr, CI)
      U.gdp.pval[i] <- t.test0(abs(unname(sapply(U.gdp, `[[`, "acf"))[i,]), critCorr, CI)
    }

    # Build summary statistics table (averages and standard errors)
    key.stats <- matrix(c(mean(gdp.growth), mean(cReal.growth), mean(iR.growth), mean(Am.growth),

                          sd(gdp.growth) / sqrt(nSize), sd(cReal.growth) / sqrt(nSize),
                          sd(iR.growth) / sqrt(nSize), sd(Am.growth) / sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "statistic"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "statistic"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "statistic"))) / sqrt(nSize),

                          mean(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(iR.bpf.adf, `[[`, "p.value"))),
                          mean(unname(sapply(Am.bpf.adf, `[[`, "p.value"))),

                          sd(unname(sapply(gdp.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(cReal.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(iR.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),
                          sd(unname(sapply(Am.bpf.adf, `[[`, "p.value"))) / sqrt(nSize),

                          mean(gdp.sd), mean(cReal.sd), mean(iR.sd), mean(Am.sd),

                          sd(gdp.sd) / sqrt(nSize), sd(cReal.sd) / sqrt(nSize),
                          sd(iR.sd) / sqrt(nSize), sd(Am.sd) / sqrt(nSize),

                          1, mean(cReal.sd) / mean(gdp.sd), mean(iR.sd) / mean(gdp.sd),
                          mean(Am.sd) / mean(gdp.sd)),
                        ncol = 4, byrow = T)
    colnames( key.stats ) <- c( "GDP (output)", "Consumption", "Investment", "Productivity")
    rownames( key.stats ) <- c( "avg. growth rate", " (s.e.)",
                                "ADF test (logs)", " (s.e.)", " (p-val.)", " (s.e.)",
                                "ADF test (bpf)", " (s.e.)", " (p-val.)", " (s.e.)",
                                " s.d. (bpf)", " (s.e.)",
                                " relative s.d. (GDP)" )

    textplot( format( round( key.stats, digits = 4), nsmall = 4 ), cmar = 3, cex = 1.0 )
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
    colnames( corr.struct ) <- gdp.gdp[[1]]$lag
    rownames( corr.struct ) <- c( "GDP (output)", " (s.e.)", " (p-val.)",
                                  "Consumption", " (s.e.)", " (p-val.)",
                                  "Investment", " (s.e.)", " (p-val.)",
                                  "Net investment", " (s.e.)", " (p-val.)",
                                  "Ch. in invent.", " (s.e.)", " (p-val.)",
                                  "Unempl. rate", " (s.e.)", " (p-val.)",
                                  "Productivity", " (s.e.)", " (p-val.)",
                                  "Mark-up", " (s.e.)", " (p-val.)",
                                  "Total firm debt", " (s.e.)", " (p-val.)",
                                  "Liquidity-to-sales ratio", " (s.e.)", " (p-val.)",
                                  "Bankruptcy rate", " (s.e.)", " (p-val.)" )

    textplot( format( round( corr.struct, digits = 4), nsmall = 4 ), cmar = 1, cex = 1.0 )
    title <- as.expression( paste( "Correlation structure for GDP (", legends[k], ")" ) )
    subTitle <- paste( eval( bquote( paste0( "( non-rate/ratio series are Baxter-King bandpass-filtered, low = ",
                                             .(lowP), "Q / high = ", .(highP), "Q / order = ", .(bpfK),
                                             " / MC runs = ", .(nSize), " )" ) ) ),
                       eval( bquote ( paste0( "( test H0: lag coefficient is not significant at ",
                                              .( (1 - CI) * 100),"% level )" ) ) ), sep ="\n" )
    title( main = title, sub = subTitle )

    # Write tables to the disk as CSV files for Excel
    write.csv(key.stats, paste0(folder, "/", baseName, "_", k, "_key_stats.csv"))
    write.csv(corr.struct, paste0(folder, "/", baseName, "_", k, "_corr_struct.csv"))
  }


  #
  # ======= Sensitivity analysis of experiments on markup =======
  #

  if( nExp > 1 ){

    cat( "Running sensitivity analysis...\n")

    numStats <- 6 # number of statistics to run sensitivity analysis

    stats <- array(dim = c(numStats, 4, nExp))
    labels <- list()
    temp <- matrix(nrow = nTsteps, ncol = nSize)

    # Collect the data for each experiment

    for(k in 1 : nExp){

      labels[[1]] <- "Frequency of full employment"
      # Format full employment MC series (1 = full employment, 0 = otherwise)
      for(j in 1 : nSize)
        for(i in 1 : nTsteps)
          if(mcData[[k]][i,"U",j] == 0) temp[i,j] <- 1 else temp[i,j] <- 0
      # Save full employment statistics
      stats[1, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                        min(colMeans(temp)), max(colMeans(temp)))

      labels[[2]] <- "Standard deviation of GDP growth rate"
      # Calculates periodic GDP growth rates for each MC series
      for(j in 1 : nSize)
        for(i in 1 : nTsteps)
          if(i == 1) temp[i,j] <- 0 else temp[i,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                                         log0(mcData[[k]][i - 1,"GDP",j]))
      # Remove +/-infinite values and replace by +/-10
      temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
      # Save full statistics
      stats[2, ,k] <- c(mean(colSds(temp)), sd(colSds(temp)),
                        min(colSds(temp)), max(colSds(temp)))

      labels[[3]] <- "Likelihood of crises in GDP"
      # Mark crises periods (= 1) when GDP growth is less than -3%
      for(j in 1 : nSize){
        for(i in 1 : nTsteps){
          if(i == 1){
            temp[i,j] <- 0
          }
          else{
            if(log0(mcData[[k]][i,"GDP",j]) - log0(mcData[[k]][i - 1,"GDP",j]) < -0.03){
              temp[i,j] <- 1
            }
            else{
              temp[i,j] <- 0
            }
          }
        }
      }
      # Save full statistics
      stats[3, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                        min(colMeans(temp)), max(colMeans(temp)))

      labels[[4]] <- "Unemployment rate"
      # Save full statistics directly
      stats[4, ,k] <- c(mean(colMeans(mcData[[k]][ ,"U", ])), sd(colMeans(mcData[[k]][ ,"U", ])),
                        min(colMeans(mcData[[k]][ ,"U", ])), max(colMeans(mcData[[k]][ ,"U", ])))

      labels[[5]] <- "Average GDP growth rates"
      # Calculates periodic GDP growth rates for each MC series
      for(j in 1 : nSize)
        for(i in 1 : nTsteps)
          if(i == 1) temp[i,j] <- 0 else temp[i,j] <- (log0(mcData[[k]][i,"GDP",j]) -
                                                         log0(mcData[[k]][i - 1,"GDP",j]))
      # Remove +/-infinite values and replace by +/-10
      temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
      # Save full statistics
      stats[5, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                        min(colMeans(temp)), max(colMeans(temp)))

      labels[[6]] <- "Average productivity growth rates"
      # Calculates periodic productivity growth rates for each MC series
      for(j in 1 : nSize)
        for(i in 1 : nTsteps)
          if(i == 1) temp[i,j] <- 0 else temp[i,j] <- (log0(mcData[[k]][i,"Am",j]) -
                                                         log0(mcData[[k]][i - 1,"Am",j]))
      # Remove +/-infinite values and replace by +/-10
      temp[is.infinite(temp)] <- 10 * sign(temp[is.infinite(temp)])
      # Save full statistics
      stats[6, ,k] <- c(mean(colMeans(temp)), sd(colMeans(temp)),
                        min(colMeans(temp)), max(colMeans(temp)))

    }

    rm(temp)

    # Print graphics for each statistics

    for(k in 1 : numStats){

      title <- labels[k]
      subTitle <- as.expression(bquote(paste("(", .(CI *100), "% confidence band in gray, min/max values in light gray)")))
      plot(expVal[1:nExp], stats[k,1, ], type = "l", main = title, sub = subTitle, xlab = "Mark-Up Rate",
           ylab = "", ylim = c(min(stats[k,3, ]), max(stats[k,4, ])))
      polygon(c(expVal[1:nExp], rev(expVal[1:nExp])), c(stats[k,3, ], rev(stats[k,4, ])), col="gray90", border=NA)
      polygon(c(expVal[1:nExp], rev(expVal[1:nExp])), c(stats[k,1, ] + qnorm(1 - (1 - CI) / 2) * stats[k,2, ] / sqrt(nTsteps),
                                                        rev(stats[k,1, ] - qnorm(1 - (1 - CI) / 2) * stats[k,2, ] / sqrt(nTsteps))),
              col="gray70", border=NA)
      lines(expVal[1:nExp], stats[k,1, ], type = "l")
      legend(x = "bottom", inset = 0.03, cex = 0.8,
             legend = "benchmark", lty = 1, lwd = 2.5, col = "black")
    }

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