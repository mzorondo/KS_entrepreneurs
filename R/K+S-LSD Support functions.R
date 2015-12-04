#******************************************************************
#
# ------------- Plot, fit and support functions -----------------
#
#******************************************************************

# ==== User parameters ====

useSubbotools <- TRUE          # use Subbotools (T) or normalp package (F)
subboMaxSample <- 5000         # maximum sample size in Subbotin fits (speed control)
subboMinSample <- 20           # minimum sample size in Subbotin fits (significance control)
subboBlimit <- 5               # maximum limit for b to be considered valid (0=no limit)


# ==== Required libraries (order is relevant!) ====

require( normalp, warn.conflicts = FALSE, quietly = TRUE )
require( rmutil, warn.conflicts = FALSE, quietly = TRUE )
require( nortest, warn.conflicts = FALSE, quietly = TRUE )
require( mFilter, warn.conflicts = FALSE, quietly = TRUE )
require( matrixStats, warn.conflicts = FALSE, quietly = TRUE )
require( tseries, warn.conflicts = FALSE, quietly = TRUE )
require( gplots, warn.conflicts = FALSE, quietly = TRUE )
require( plotrix, warn.conflicts = FALSE, quietly = TRUE )

# subbotools location (leave blank in linux/Mac)
if( tolower( .Platform$OS.type ) == "windows" ){
  subbotoolsFolder <- "subbotools-1.2-win64\\"
} else{
  subbotoolsFolder <- ""
}


# ==== Basic functions ====

# Redefine log with NA instead of -Inf
logNA <- function(x){
  y <- log(x)
  y[!is.finite(y)] <- NA
  return(y)
}

# Redefine log with zero floor
log0 <- function(x){
  y <- log(x)
  y[y < 0] <- 0
  y[!is.finite(y)] <- 0
  return(y)
}

# Redefine t-test with critCorr to use 0 in case of NaN
t.test0 <- function( x, mu = 0, conf.level = 0.95 ){
  x[ is.nan( x ) ] <- 0
  return( t.test( x, mu = mu, alternative = "greater",
                  conf.level = conf.level )$p.value )
}

# Standard error for a sample
se <- function( x ){
  return( sd( x, na.rm = TRUE ) / sqrt( length( x[ ! is.na( x ) ] ) ) )
}


#
# ====== function [] = plot_lognorm(x,xlab,ylab,tit,subtit) ======
# Output:
#  rank-size plot against Lognormal distribution
#
# Input:
#   x: vector of data (not in log!)
#   xlab, ylab: label of x and y axes
#   tit, subtit: title/subtitle of the plot
#

plot_lognorm <- function( x, xlab, ylab, tit, subtit ){
  xx <- sort( as.vector( x[!is.na( x )] ) )  # ascending order

  n <- length( xx )             # number of observations

  if( n == 0 ){
    warning( "no data to plot" )
    return
  }

  rank <- n - c( 1 : n )        # rank support for distribution
  mxx <- mean( log( xx ) )      # parameters of observed data
  sxx <- sd( log ( xx ) )
  fit <- n * ( 1 - plnorm( xx, meanlog = mxx, sdlog = sxx ) )
  # compute fitted theoretical distribution

  plot( xx, rank, log = "xy", type = "p", pch = ".",
        main = tit, sub = subtit, xlab = xlab, ylab = ylab )
  lines( xx, fit, col = "gray", lty = 2 )
  legend(x = "bottomleft", legend = c( "Model", "Log-normal" ),
         inset = 0.03, cex = 0.8, lty = c( 1, 2 ), lwd = 2.5,
         col = c( "black", "gray"), adj = 0.1)
}

#
# ====== function [] = plot_norm(x,xlab,ylab,tit,subtit) ======
# Output:
#  binned densities plot against normal distribution
#
# Input:
#   x: vector of data
#   xlab, ylab: label of x and y axes
#   tit, subtit: title/subtitle of the plot
#   outLim: limit for outliers (0=nolimit)
#

plot_norm <- function( x, xlab, ylab, tit, subtit, outLim, nBins ){
  xx <- sort( as.vector( x[!is.na( x )] ) )  # ascending order
  iniLen <- length( xx )

  if( outLim > 0 )
    xx <- xx[abs( xx ) < outLim]  # remove outliers
  outPerc <- ( iniLen - length( xx ) ) / iniLen
  if( outPerc > 0.01 )
    warning("Too many outliers (more than 1%)")

  if( length( xx ) == 0 ){
    warning( "No remaining data to plot" )
    return
  }

  bins <- hist( xx, breaks = nBins, plot = F )
  mxx <- mean( xx )           # parameters of observed data
  sxx <- sd( xx )
  fit <- dnorm( xx, mean = mxx, sd = sxx )  # compute theoretical distribution

  plot( bins$mids, bins$density, log = "y", type = "p", pch = 4,
        main = tit, sub = subtit, xlab = xlab, ylab = ylab )
  lines( xx, fit, col = "gray" )
  legend(x = "topleft", legend = c( "Model", "Normal" ),
         inset = 0.03, cex = 0.8, lwd = 2.5,
         col = c( "black", "gray"), adj = 0.1)
}

#
# ====== function [] = plot_laplace(x,xlab,ylab,tit,subtit) ======
# Output:
#  binned densities plot against Laplace distribution
#
# Input:
#   x: vector of data
#   xlab, ylab: label of x and y axes
#   tit, subtit: title/subtitle of the plot
#   outLim: limit for outliers (0=nolimit)
#

plot_laplace <- function( x, xlab, ylab, tit, subtit, outLim, nBins ){
  xx <- sort( as.vector( x[!is.na( x )] ) )  # ascending order
  iniLen <- length( xx )

  if( outLim > 0 )
    xx <- xx[abs( xx ) < outLim]  # remove outliers
  outPerc <- ( iniLen - length( xx ) ) / iniLen
  if( outPerc > 0.01 )
    warning("Too many outliers (more than 1%)")

  if( length( xx ) == 0 ){
    warning( "No remaining data to plot" )
    return
  }

  bins <- hist( xx, breaks = nBins, plot = F )
  mxx <- median( xx )           # parameters of observed data
  sxx <- sum( abs( xx - mxx ) ) / length( xx )
  fit <- dlaplace( xx, m = mxx, s = sxx )  # compute theoretical distribution

  plot( bins$mids, bins$density, log = "y", type = "p", pch = 4,
        main = tit, sub = subtit, xlab = xlab, ylab = ylab )
  lines( xx, fit, col = "gray" )
  legend(x = "topleft", legend = c( "Model", "Laplace" ),
         inset = 0.03, cex = 0.8, lwd = 2.5,
         col = c( "black", "gray"), adj = 0.1)
}

#
# ------------ Fit parameters to symmetric Subbotin distribution ------------
#

fit_subbotin <- function( x ){
  # default return in case of error
  subboFit <- c( as.numeric( NA ), as.numeric( NA ), as.numeric( NA ) )

  if( ! exists( "folder" ) )  # folder where to run Subbotools defined?
    folder <- "."

  # prepare valid data for Subbotools (no NA's & limited sample size)
  x <- x[ !is.na( x ) ]
  if( length( x ) > subboMaxSample )
    x <- sample( x, subboMaxSample )
  if( length( x ) < subboMinSample ){
    return( list( b = subboFit[1], a = subboFit[2], m = subboFit[3] ) )
    warning( "Too few observations to fit Subbotin: returning NA")
  }

  if( useSubbotools ){
    cat( "", as.character( Sys.time( ) ), "-> Launching Subbotools (symmetric fit)...\n " )
    write( x, file = paste0( folder, "/subbodata.txt") )
    outStr <- system2( paste0( subbotoolsFolder, "subbofit" ),
                       stdin = paste0( folder, "/subbodata.txt"),
                       stdout = TRUE, stderr = FALSE )
    try( subboFit <- scan( textConnection ( outStr ), quiet = TRUE ), silent = TRUE )
    file.remove( paste0( folder, "/subbodata.txt") )
  }
  else{       # Alternative calculation using the normalp package
    sf <- paramp( x )
    sf$p <- estimatep( x, mu = sf$mean, method = "direct" )
    subboFit <- c( sf$p, sf$sp, sf$mp )
  }

  # check for degenerated distribution
  if( subboBlimit != 0 && ! is.na( subboFit[1] ) && subboFit[1] > subboBlimit ){
    subboFit <- c( as.numeric( NA ), as.numeric( NA ), as.numeric( NA ) )
    warning( "Degenerated Subbotin distribution: returning NA")
  }

  return( list( b = subboFit[1], a = subboFit[2], m = subboFit[3] ) )
}

#
# ====== function [] = comp_stats( x, ... ) ======
# Output:
#  several statistics obtained from x (in this order):
#   mean, std. deviation, symmetric subbotin fit,
#   jarque-bera normality test, lilliefors n. test,
#   anderson-darling n. test
#
# Input:
#   x: vector or matrix of data
#

comp_stats <- function ( x ){
  x <- as.vector( x )
  x <- x[ ! is.na( x ) ]

  # define default (NA) values in case of error
  jbx <- list( statistic = as.numeric( NA ), parameter = as.numeric( NA ),
               p.value = as.numeric( NA ), method = "", data.name ="" )
  llx <- list( statistic = as.numeric( NA ), p.value = as.numeric( NA ),
               method = "", data.name ="" )
  adx <- list( statistic = as.numeric( NA ), p.value = as.numeric( NA ),
               method = "", data.name ="" )
  acfx <- c( as.numeric( NA ), as.numeric( NA ), as.numeric( NA ) )

  # run calculations
  mx <- mean( x )
  if( is.nan( mx ) )
    mx <- as.numeric( NA )
  sx <- sd( x )
  if( is.nan( sx ) )
    sx <- as.numeric( NA )
  subbox <- fit_subbotin( x )
  try( jbx <- jarque.bera.test( x ), silent = TRUE )
  try( llx <- lillie.test( x ), silent = TRUE )
  try( adx <- ad.test( x ), silent = TRUE )
  try( acfx <- acf( x, plot = FALSE )$acf, silent = TRUE )    # autocorrelation lags

  # check for infinite/NaN results
  if( ! is.finite( jbx$statistic ) ) jbx$statistic <- as.numeric( NA )
  if( ! is.finite( jbx$p.value ) ) jbx$p.value <- as.numeric( NA )
  if( ! is.finite( llx$statistic ) ) llx$statistic <- as.numeric( NA )
  if( ! is.finite( jbx$p.value ) ) jbx$p.value <- as.numeric( NA )
  if( ! is.finite( adx$statistic ) ) adx$statistic <- as.numeric( NA )
  if( ! is.finite( adx$p.value ) ) adx$p.value <- as.numeric( NA )
  if( ! is.finite( acfx[2] ) ) acfx[2] <- as.numeric( NA )
  if( ! is.finite( acfx[3] ) ) acfx[3] <- as.numeric( NA )

  return( list( avg = mx, sd = sx, subbo = subbox,
                jb = jbx, ll = llx,  ad = adx,
                ac = list ( t1 = acfx[2], t2 = acfx[3] ) ) )
}

#
# ====== function [] = comp_MC_stats( x, ... ) ======
# Output:
#  statistics obtained from a set of Monte
#   Carlo runs:  mean, std. deviation, maximum,
#   minimum
#
# Input:
#   x: list of MC data
#

comp_MC_stats <- function ( x ){

  # build list with Monte Carlo average of runs for selected variables
  avg.avg <- mean( sapply( x, '[[', "avg" ), na.rm = TRUE )
  avg.sd <- mean( sapply( x, '[[', "sd" ), na.rm = TRUE )
  avg.subbo <- list( b = mean( simplify2array( sapply( x, '[[', "subbo" )[ "b", ] ), na.rm = TRUE ),
                     a = mean( simplify2array( sapply( x, '[[', "subbo" )[ "a", ] ), na.rm = TRUE ),
                     m = mean( simplify2array( sapply( x, '[[', "subbo" )[ "m", ] ), na.rm = TRUE ) )
  avg.jb <- list( statistic = mean( simplify2array( sapply( x, '[[', "jb" )[ "statistic", ] ), na.rm = TRUE ),
                       p.value = mean( simplify2array( sapply( x, '[[', "jb" )[ "p.value", ] ), na.rm = TRUE ) )
  avg.ll <- list( statistic = mean( simplify2array( sapply( x, '[[', "ll" )[ "statistic", ] ), na.rm = TRUE ),
                  p.value = mean( simplify2array( sapply( x, '[[', "ll" )[ "p.value", ] ), na.rm = TRUE ) )
  avg.ad <- list( statistic = mean( simplify2array( sapply( x, '[[', "ad" )[ "statistic", ] ), na.rm = TRUE ),
                  p.value = mean( simplify2array( sapply( x, '[[', "ad" )[ "p.value", ] ), na.rm = TRUE ) )
  avg.ac <- list( t1 = mean( simplify2array( sapply( x, '[[', "ac" )[ "t1", ] ), na.rm = TRUE ),
                  t2 = mean( simplify2array( sapply( x, '[[', "ac" )[ "t2", ] ), na.rm = TRUE ) )

  avg.x <- list( avg = avg.avg, sd = avg.sd, subbo = avg.subbo,
                 jb = avg.jb, ll = avg.ll, ad = avg.ad, ac = avg.ac  )

  # build list with Monte Carlo std. dev. of runs for selected variables
  sd.avg <- sd( sapply( x, '[[', "avg" ), na.rm = TRUE )
  sd.sd <- sd( sapply( x, '[[', "sd" ), na.rm = TRUE )
  sd.subbo <- list( b = sd( simplify2array( sapply( x, '[[', "subbo" )[ "b", ] ), na.rm = TRUE ),
                    a = sd( simplify2array( sapply( x, '[[', "subbo" )[ "a", ] ), na.rm = TRUE ),
                    m = sd( simplify2array( sapply( x, '[[', "subbo" )[ "m", ] ), na.rm = TRUE ) )
  sd.jb <- list( statistic = sd( simplify2array( sapply( x, '[[', "jb" )[ "statistic", ] ), na.rm = TRUE ),
                 p.value = sd( simplify2array( sapply( x, '[[', "jb" )[ "p.value", ] ), na.rm = TRUE ) )
  sd.ll <- list( statistic = sd( simplify2array( sapply( x, '[[', "ll" )[ "statistic", ] ), na.rm = TRUE ),
                 p.value = sd( simplify2array( sapply( x, '[[', "ll" )[ "p.value", ] ), na.rm = TRUE ) )
  sd.ad <- list( statistic = sd( simplify2array( sapply( x, '[[', "ad" )[ "statistic", ] ), na.rm = TRUE ),
                 p.value = sd( simplify2array( sapply( x, '[[', "ad" )[ "p.value", ] ), na.rm = TRUE ) )
  sd.ac <- list( t1 = sd( simplify2array( sapply( x, '[[', "ac" )[ "t1", ] ), na.rm = TRUE ),
                 t2 = sd( simplify2array( sapply( x, '[[', "ac" )[ "t2", ] ), na.rm = TRUE ) )

  sd.x <- list( avg = sd.avg, sd = sd.sd, subbo = sd.subbo,
                jb = sd.jb, ll = sd.ll, ad = sd.ad, ac = sd.ac  )

  # build list with Monte Carlo std. error of runs for selected variables
  se.avg <- se( sapply( x, '[[', "avg" ) )
  se.sd <- se( sapply( x, '[[', "sd" ) )
  se.subbo <- list( b = se( simplify2array( sapply( x, '[[', "subbo" )[ "b", ] ) ),
                    a = se( simplify2array( sapply( x, '[[', "subbo" )[ "a", ] ) ),
                    m = se( simplify2array( sapply( x, '[[', "subbo" )[ "m", ] ) ) )
  se.jb <- list( statistic = se( simplify2array( sapply( x, '[[', "jb" )[ "statistic", ] ) ),
                 p.value = se( simplify2array( sapply( x, '[[', "jb" )[ "p.value", ] ) ) )
  se.ll <- list( statistic = se( simplify2array( sapply( x, '[[', "ll" )[ "statistic", ] ) ),
                 p.value = se( simplify2array( sapply( x, '[[', "ll" )[ "p.value", ] ) ) )
  se.ad <- list( statistic = se( simplify2array( sapply( x, '[[', "ad" )[ "statistic", ] ) ),
                 p.value = se( simplify2array( sapply( x, '[[', "ad" )[ "p.value", ] ) ) )
  se.ac <- list( t1 = se( simplify2array( sapply( x, '[[', "ac" )[ "t1", ] ) ),
                 t2 = se( simplify2array( sapply( x, '[[', "ac" )[ "t2", ] ) ) )

  se.x <- list( avg = se.avg, sd = se.sd, subbo = se.subbo,
                jb = se.jb, ll = se.ll, ad = se.ad, ac = se.ac  )

  return( list( avg = avg.x, sd = sd.x, se =  se.x ) )
}
