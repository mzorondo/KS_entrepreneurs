#******************************************************************
#
# ---------------- K+S aggregates time plots --------------------
#
#******************************************************************

# remove warnings for support functions
# !diagnostics suppress = log0, plot_lists, hpfilter, colSds, colMins, colMaxs


time_plots <- function( mcData, Adata, mdata, Mdata, Sdata, nExp, nSize, nTsteps,
                        TmaskPlot, CI, legends, colors, lTypes, transMk, smoothing ) {

  # ------ GDP, consumption and investment cases comparison charts ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] ),
                       log0( Adata[[ k ]]$Ir[ TmaskPlot ] ),
                       log0( Adata[[ k ]]$Creal[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[ k ]] <- list( log0( mdata[[ k ]]$GDP[ TmaskPlot ] ),
                      log0( mdata[[ k ]]$Ir[ TmaskPlot ] ),
                      log0( mdata[[ k ]]$Creal[ TmaskPlot ] ) )
    max[[ k ]] <- list( log0( Mdata[[ k ]]$GDP[ TmaskPlot ] ),
                      log0( Mdata[[ k ]]$Ir[ TmaskPlot ] ),
                      log0( Mdata[[ k ]]$Creal[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$Ir[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Ir[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$Creal[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Creal[ TmaskPlot ]  / sqrt( nSize ) ) )
    hi[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$Ir[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Ir[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$Creal[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Creal[ TmaskPlot ]  / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Logs",
              tit = "GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )


  # ------ GDP Graphs ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ) {

    # create the GDP @ 100% utilization series
    Sgdp100 <- sqrt( Sdata[[ k ]]$GDP ^ 2 + Sdata[[ k ]]$Qu2 ^ 2 ) # very crude approximation
    Agdp100 <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[ k ]]$Qu2[ i ] ) && Adata[[ k ]]$Qu2[ i ] != 0 )
        Agdp100[ i ] <- Adata[[ k ]]$GDP[ i ] / Adata[[ k ]]$Qu2[ i ]
      else
        Agdp100[ i ] <- NA
    }
    # MC averages
    exps[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] ),
                       log0( Agdp100[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[ k ]] <- list( log0( mdata[[ k ]]$GDP[ TmaskPlot ] ),
                      log0( mdata[[ k ]]$GDP[ TmaskPlot ] ) )
    max[[ k ]] <- list( log0( Mdata[[ k ]]$GDP[ TmaskPlot ] ),
                      log0( Mdata[[ k ]]$GDP[ TmaskPlot ] /
                        min( Adata[[ k ]]$Qu2[ TmaskPlot ], na.rm = TRUE ) ) )
    # MC confidence interval
    lo[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Agdp100[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sgdp100[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[ k ]] <- list( log0( Adata[[ k ]]$GDP[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Agdp100[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sgdp100[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log GDP",
              tit = "GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Effective GDP", "GDP @ 100% utilization" ) )


  # ------ Tax & government expenditures in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Tax[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                       Adata[[ k ]]$G[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                       Adata[[ k ]]$Gtrain[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Tax[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                      mdata[[ k ]]$G[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                      mdata[[ k ]]$Gtrain[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Tax[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                      Mdata[[ k ]]$G[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                      Mdata[[ k ]]$Gtrain[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Tax[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Tax[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$G[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$G[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$Gtrain[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Gtrain[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Tax[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Tax[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$G[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$G[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$Gtrain[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Gtrain[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log government tax income and expenditure over GDP",
              tit = "Government income and expenditure on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Tax", "Total expenditure", "Training expenditure" ) )


  # ------ Government deficit in GDP terms------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Def[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Def[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Def[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Def[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Def[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Def[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Def[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Government deficit over GDP",
              tit = "Government deficit on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Deficit" ) )


  # ------ Government debt in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[k]] <- list( Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[k]] <- list( mdata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    max[[k]] <- list( Mdata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[k]] <- list( Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Deb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[k]] <- list( Adata[[k]]$Deb[ TmaskPlot ] / Adata[[k]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI) / 2) * Sdata[[k]]$Deb[ TmaskPlot ] /
                       Adata[[k]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Government debt over GDP",
              tit = "Government debt on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Gov. debt" ) )


  # ------ Total credit supply and loans in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$TC[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                         Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$TC[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                        mdata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$TC[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                        Mdata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$TC[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$TC[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                       Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Loans[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$TC[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$TC[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                       Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Loans[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total banks credit supply and firms loans debt over GDP",
              tit = "Total credit supply and loans on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Total credit", "Loans" ) )


  # ------ Loans and bad debt in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                         Adata[[ k ]]$BadDeb[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                        mdata[[ k ]]$BadDeb[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ],
                        Mdata[[ k ]]$BadDeb[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Loans[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                       Adata[[ k ]]$BadDeb[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$BadDeb[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Loans[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Loans[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ),
                       Adata[[ k ]]$BadDeb[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                         qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$BadDeb[ TmaskPlot ] /
                         Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total banks loans and bad debt over GDP",
              tit = "Total loans and bad debt on GDP", subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Loans", "Bad debt" ) )


  # ------ Banks fragility (Bda) ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Bda[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Bda[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Bda[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Bda[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Bda[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Bda[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Bda[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Accumulated banks bad debt over assets",
              tit = "Financial fragility",
              subtit = paste( "MC runs =", nSize ) )


  # ------ Capacity utilization and labor market participation rates ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Qu2[ TmaskPlot ],
                       Adata[[ k ]]$part[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Qu2[ TmaskPlot ],
                      mdata[[ k ]]$part[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Qu2[ TmaskPlot ],
                      Mdata[[ k ]]$part[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Qu2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Qu2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$part[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$part[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Qu2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Qu2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$part[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$part[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Rate",
              tit = "Capacity utilization and participation rates",
              subtit = paste( "capacity in sector 2 only / MC runs =", nSize ),
              leg2 = c( "Utilization", "Participation" ) )


  # ------ Unemployment and vacancy rates ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$U[ TmaskPlot ],
                       Adata[[ k ]]$V[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$U[ TmaskPlot ],
                      mdata[[ k ]]$V[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$U[ TmaskPlot ],
                      Mdata[[ k ]]$V[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$U[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$U[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$V[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$V[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$U[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$U[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$V[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$V[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Rate",
              tit = "Unemployment and vacancy rates",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Unemployment", "Vacancy" ) )


  # ------ Real wages ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( log0( Adata[[ k ]]$rw[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[ k ]] <- list( log0( mdata[[ k ]]$rw[ TmaskPlot ] ) )
    max[[ k ]] <- list( log0( Mdata[[ k ]]$rw[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[ k ]] <- list( log0( Adata[[ k ]]$rw[ TmaskPlot ] -
                           qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rw[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[ k ]] <- list( log0( Adata[[ k ]]$rw[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rw[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log wages",
              tit = "Real wages average",
              subtit = paste( "MC runs =", nSize ) )


  # ------ Wages dispersion ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$wSD[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$wSD[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$wSD[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$wSD[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$wSD[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$wSD[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$wSD[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Standard deviation of log wages",
              tit = "Real wages dispersion",
              subtit = paste( "MC runs =", nSize ) )


  # ------ Real wages by firm type in sector 2 ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( log0( Adata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] ),
                       log0( Adata[[ k ]]$rwAvgPostChg2[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[ k ]] <- list( log0( mdata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] ),
                      log0( mdata[[ k ]]$rwAvgPostChg2[ TmaskPlot ] ) )
    max[[ k ]] <- list( log0( Mdata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] ),
                      log0( Mdata[[ k ]]$rwAvgPostChg2[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[ k ]] <- list( log0( Adata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$rwAvgPostChg2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rwAvgPostChg2[ TmaskPlot ]  / sqrt( nSize ) ) )
    hi[[ k ]] <- list( log0( Adata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rwAvgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$rwAvgPostChg2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$rwAvgPostChg2[ TmaskPlot ]  / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log real wages",
              tit = "Real wages by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )


  # ------ Real wages share in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    SWreal <- sqrt( Sdata[[ k ]]$W1 ^ 2 + Sdata[[ k ]]$W2 ^ 2 ) / Adata[[ k ]]$cpi # very crude approximation
    AWreal <- MWreal <- mWreal <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[ k ]]$cpi[ i ] ) && Adata[[ k ]]$cpi[ i ] != 0 ) {
        AWreal[ i ] <- ( Adata[[ k ]]$W1[ i ] + Adata[[ k ]]$W2[ i ] ) / Adata[[ k ]]$cpi[ i ]
        MWreal[ i ] <- ( Mdata[[ k ]]$W1[ i ] + Mdata[[ k ]]$W2[ i ] ) / Adata[[ k ]]$cpi[ i ]
        mWreal[ i ] <- ( mdata[[ k ]]$W1[ i ] + mdata[[ k ]]$W2[ i ] ) / Adata[[ k ]]$cpi[ i ]
      } else {
        AWreal[ i ] <- NA
        MWreal[ i ] <- NA
        mWreal[ i ] <- NA
      }
    }
    # MC averages
    exps[[ k ]] <- list( AWreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mWreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( MWreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( AWreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * SWreal[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( AWreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * SWreal[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total real wages on GDP",
              tit = "Wage share", subtit = paste( "MC runs =", nSize ) )


  # ------ Real bonuses share in GDP terms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    SBreal <- Sdata[[ k ]]$B2 / Adata[[ k ]]$cpi
    ABreal <- MBreal <- mBreal <- vector( "numeric", length = nTsteps )
    for( i in 1 : nTsteps ) {
      if( is.finite( Adata[[ k ]]$cpi[ i ] ) && Adata[[ k ]]$cpi[ i ] != 0 ) {
        ABreal[ i ] <- Adata[[ k ]]$B2[ i ] / Adata[[ k ]]$cpi[ i ]
        MBreal[ i ] <- Mdata[[ k ]]$B2[ i ] / Adata[[ k ]]$cpi[ i ]
        mBreal[ i ] <- mdata[[ k ]]$B2[ i ] / Adata[[ k ]]$cpi[ i ]
      } else {
        ABreal[ i ] <- NA
        MBreal[ i ] <- NA
        mBreal[ i ] <- NA
      }
    }
    # MC averages
    exps[[ k ]] <- list( ABreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mBreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    max[[ k ]] <- list( MBreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( ABreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * SBreal[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( ABreal[ TmaskPlot ] / Adata[[ k ]]$GDP[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * SBreal[ TmaskPlot ] /
                       Adata[[ k ]]$GDP[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Total real bonuses on GDP",
              tit = "Bonus share", subtit = paste( "MC runs =", nSize ) )


  # ------ Gini index ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$wGini[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$wGini[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$wGini[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$wGini[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$wGini[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$wGini[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$wGini[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Workers' income Gini index",
              tit = "Gini index",
              subtit = paste( "MC runs =", nSize ) )


  # ------ Average tenure and vintage skills ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$sTavg[ TmaskPlot ],
                       Adata[[ k ]]$sVavg[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$sTavg[ TmaskPlot ],
                      mdata[[ k ]]$sVavg[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$sTavg[ TmaskPlot ],
                      Mdata[[ k ]]$sVavg[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$sTavg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$sTavg[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$sVavg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$sVavg[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$sTavg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$sTavg[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$sVavg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$sVavg[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Average skills level",
              tit = "Workers skills",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Tenure skills", "Vintage skills" ) )


  # ------ Innovation and imitation in sector 1 ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Inntot2[ TmaskPlot ],
                       Adata[[ k ]]$Immtot2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Inntot2[ TmaskPlot ],
                      mdata[[ k ]]$Immtot2[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Inntot2[ TmaskPlot ],
                      Mdata[[ k ]]$Immtot2[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Inntot2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Inntot2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$Immtot2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Immtot2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Inntot2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Inntot2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$Immtot2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Immtot2[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Share of innovating and imitating firms",
              tit = "Innovation and imitation",
              subtit = paste( "sector 1 only / MC runs =", nSize ),
              leg2 = c( "Innovation", "Imitation" ) )


  # ------ Productivity by firm type in sector 2 ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( log0( Adata[[ k ]]$AavgPreChg2[ TmaskPlot ] ),
                       log0( Adata[[ k ]]$AavgPostChg2[ TmaskPlot ] ) )
    # minimum and maximum MC runs
    min[[ k ]] <- list( log0( mdata[[ k ]]$AavgPreChg2[ TmaskPlot ] ),
                      log0( mdata[[ k ]]$AavgPostChg2[ TmaskPlot ] ) )
    max[[ k ]] <- list( log0( Mdata[[ k ]]$AavgPreChg2[ TmaskPlot ] ),
                      log0( Mdata[[ k ]]$AavgPostChg2[ TmaskPlot ] ) )
    # MC confidence interval
    lo[[ k ]] <- list( log0( Adata[[ k ]]$AavgPreChg2[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$AavgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$AavgPostChg2[ TmaskPlot ] -
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$AavgPostChg2[ TmaskPlot ] / sqrt( nSize ) ) )
    hi[[ k ]] <- list( log0( Adata[[ k ]]$AavgPreChg2[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$AavgPreChg2[ TmaskPlot ] / sqrt( nSize ) ),
                     log0( Adata[[ k ]]$AavgPostChg2[ TmaskPlot ] +
                             qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$AavgPostChg2[ TmaskPlot ] / sqrt( nSize ) ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Log productivity",
              tit = "Productivity by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )


  # ------ Productivity SD by firm type in sector 2 ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$AsdPreChg2[ TmaskPlot ],
                       Adata[[ k ]]$AsdPostChg2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$AsdPreChg2[ TmaskPlot ],
                      mdata[[ k ]]$AsdPostChg2[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$AsdPreChg2[ TmaskPlot ],
                      Mdata[[ k ]]$AsdPostChg2[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$AsdPreChg2[ TmaskPlot ] -
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[ k ]]$AsdPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$AsdPostChg2[ TmaskPlot ] -
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[ k ]]$AsdPostChg2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$AsdPreChg2[ TmaskPlot ] +
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[ k ]]$AsdPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$AsdPostChg2[ TmaskPlot ] +
                             qnorm( 1 - ( 1 - CI ) / 2 ) *
                             Sdata[[ k ]]$AsdPostChg2[ TmaskPlot ] / sqrt( nSize ) )
  }
  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Standard deviation of log productivity",
              tit = "Productivity standard deviation by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )


  # ------ Quality by firm type in sector 2 ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$qAvgPreChg2[ TmaskPlot ],
                       Adata[[ k ]]$qAvgPostChg2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$qAvgPreChg2[ TmaskPlot ],
                      mdata[[ k ]]$qAvgPostChg2[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$qAvgPreChg2[ TmaskPlot ],
                      Mdata[[ k ]]$qAvgPostChg2[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$qAvgPreChg2[ TmaskPlot ] -
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[ k ]]$qAvgPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$qAvgPostChg2[ TmaskPlot ] -
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[ k ]]$qAvgPostChg2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$qAvgPreChg2[ TmaskPlot ] +
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[ k ]]$qAvgPreChg2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$qAvgPostChg2[ TmaskPlot ] +
                       qnorm( 1 - ( 1 - CI ) / 2 ) *
                       Sdata[[ k ]]$qAvgPostChg2[ TmaskPlot ] / sqrt( nSize ) )
  }
  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Consumer-good quality index",
              tit = "Product quality by firm type",
              subtit = paste( "sector 2 only / MC runs =", nSize ),
              leg2 = c( "Pre-change firms", "Post-change firms" ) )


  # ------ Market share of post-change firms ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$f2postChg[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$f2postChg[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$f2postChg[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$f2postChg[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$f2postChg[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$f2postChg[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$f2postChg[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time",
              ylab = "Market share",
              tit = "Market share of post-change firms",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )


  # ------ Firms in the market ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$F2[ TmaskPlot ],
                       Adata[[ k ]]$F1[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$F2[ TmaskPlot ],
                      mdata[[ k ]]$F1[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$F2[ TmaskPlot ],
                      Mdata[[ k ]]$F1[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$F2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$F2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$F1[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$F1[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$F2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$F2[ TmaskPlot ] / sqrt( nSize ),
                     Adata[[ k ]]$F1[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$F1[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Number of firms",
              tit = "Firms operating in the market",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Consumption-good sector", "Capital-good sector" ) )


  # ------ Firms net entry trend in the market ------

  netEntTrd1 <- netEntTrd2 <- list( )
  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ) {

    # calculate net entry rate trends per MC sample
    netEntTrd1[[ k ]] <- netEntTrd2[[ k ]] <- matrix( nrow = 0, ncol = nTsteps )
    for( j in 1 : nSize ) {   # for each MC case
      netEntTrd1[[ k ]] <- rbind( netEntTrd1[[ k ]],
                           hpfilter( mcData[[ k ]][ , "nent1", j ] - mcData[[ k ]][ , "next1", j ],
                                     smoothing ) $ trend[ , 1 ] )
      netEntTrd2[[ k ]] <- rbind( netEntTrd2[[ k ]],
                           hpfilter( mcData[[ k ]][ , "nent2", j ] - mcData[[ k ]][ , "next2", j ],
                                     smoothing ) $ trend[ , 1 ] )
    }

    # calculate MC results
    AnetEntrTrd1 <- colMeans( netEntTrd1[[ k ]], na.rm = TRUE )
    AnetEntrTrd2 <- colMeans( netEntTrd2[[ k ]], na.rm = TRUE )
    SnetEntrTrd1 <- colSds( netEntTrd1[[ k ]], na.rm = TRUE )
    SnetEntrTrd2 <- colSds( netEntTrd2[[ k ]], na.rm = TRUE )
    mnetEntrTrd1 <- colMins( netEntTrd1[[ k ]], na.rm = TRUE )
    mnetEntrTrd2 <- colMins( netEntTrd2[[ k ]], na.rm = TRUE )
    MnetEntrTrd1 <- colMaxs( netEntTrd1[[ k ]], na.rm = TRUE )
    MnetEntrTrd2 <- colMaxs( netEntTrd2[[ k ]], na.rm = TRUE )

    # MC averages
    exps[[ k ]] <- list( AnetEntrTrd2[ TmaskPlot ],
                       AnetEntrTrd1[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mnetEntrTrd2[ TmaskPlot ],
                      mnetEntrTrd1[ TmaskPlot ] )
    max[[ k ]] <- list( MnetEntrTrd2[ TmaskPlot ],
                      MnetEntrTrd1[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( AnetEntrTrd2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * SnetEntrTrd2[ TmaskPlot ] / sqrt( nSize ),
                     AnetEntrTrd1[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * SnetEntrTrd1[ TmaskPlot ]  / sqrt( nSize ) )
    hi[[ k ]] <- list( AnetEntrTrd2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * SnetEntrTrd2[ TmaskPlot ] / sqrt( nSize ),
                     AnetEntrTrd1[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * SnetEntrTrd1[ TmaskPlot ]  / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Number of net entrant firms (HP-filtered)",
              tit = "Net entry of firms trend",
              subtit = paste( "MC runs =", nSize ),
              leg2 = c( "Consumption-good sector", "Capital-good sector" ) )


  # ------ Concentration ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$H2[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$H2[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$H2[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$H2[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$H2[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$H2[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$H2[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time",
              ylab = "Standardized Herfindahl-Hirschman index",
              tit = "Market concentration",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )


  # ------ Markup ------

  exps <- min <- max <- lo <- hi <- list( )
  # select data to plot
  for( k in 1 : nExp ){
    # MC averages
    exps[[ k ]] <- list( Adata[[ k ]]$Mutot[ TmaskPlot ] )
    # minimum and maximum MC runs
    min[[ k ]] <- list( mdata[[ k ]]$Mutot[ TmaskPlot ] )
    max[[ k ]] <- list( Mdata[[ k ]]$Mutot[ TmaskPlot ] )
    # MC confidence interval
    lo[[ k ]] <- list( Adata[[ k ]]$Mutot[ TmaskPlot ] -
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Mutot[ TmaskPlot ] / sqrt( nSize ) )
    hi[[ k ]] <- list( Adata[[ k ]]$Mutot[ TmaskPlot ] +
                       qnorm(1 - (1 - CI ) / 2) * Sdata[[ k ]]$Mutot[ TmaskPlot ] / sqrt( nSize ) )
  }

  plot_lists( exps, min, max, lo, hi, leg = legends, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Weighted average mark-up rate",
              tit = "Mark-up average",
              subtit = paste( "Sector 2 only / MC runs =", nSize ) )

}
