#******************************************************************
#
# ---------------- K+S aggregates time plots --------------------
#
#   Written by Marcelo C. Pereira, University of Campinas
#
#   Copyright Marcelo C. Pereira
#   Distributed under the GNU General Public License
#
#   Script used by KS-aggregates.R
#   This script should not be executed directly.
#
#******************************************************************

# remove warnings for support functions
# !diagnostics suppress = log0, plot_lists, hpfilter, colSds, colMins, colMaxs

time_plots <- function( mcData, Pdata, Xdata, mdata, Mdata, Sdata, cdata, Cdata,
                        mcStat, nExp, nSize, nTsteps, mCnt, TmaskPlot, CI, Ptag,
                        Xtag, legends, cntLeg, colors, lTypes, smoothing,
                        transMk, firmTypes ) {

  if( all( Xtag == mcStat ) )
    XtagAll <- mcStat
  else
    XtagAll <- paste( Xtag, collapse = "|" )

  # ------ Real GDP, consumption and investment ------

  plot_lists( c( "GDPreal", "Ireal", "Creal" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              col = colors, mrk = transMk, lty = lTypes,
              xlab = "Time", ylab = "Log real (initial prices) aggregate",
              tit = "Real GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )


  # ------ Nominal GDP, consumption and investment ------

  plot_lists( c( "GDPnom", "Inom", "C" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              col = colors, mrk = transMk, lty = lTypes,
              xlab = "Time", ylab = "Log nominal (current prices) aggregate",
              tit = "Nominal GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )


  # ------ GDP gap ------

  if ( nExp > 1 ) {

    var <- "GDPreal"
    varNew <- "GDPgap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        log0( Xdata[[ k ]][ , var ] ) - log0( Xdata[[ k + 1 ]][ , var ] )
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      log0( Xdata[[ nExp ]][ , var ] ) - log0( Xdata[[ nExp - 1 ]][ , var ] )
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    plot_lists( varNew, Xdata, mdata, Mdata, sdMC = Sdata,
                statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
                CI = CI, col = colors, mrk = transMk, lty = lTypes,
                mCnt = mCnt, xlab = "Time", ylab = "Log gross domestic product gap",
                tit = "GDP gap",
                subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ) )
  }


  # ------ Capacity utilization ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "GDP100" ] <- Xdata[[ k ]]$GDPreal / Xdata[[ k ]]$Q2u
    mdata[[ k ]][ "GDP100" ] <- mdata[[ k ]]$GDPreal / Xdata[[ k ]]$Q2u
    Mdata[[ k ]][ "GDP100" ] <- Mdata[[ k ]]$GDPreal / Xdata[[ k ]]$Q2u
    Sdata[[ k ]][ "GDP100" ] <- sqrt( Sdata[[ k ]]$GDPreal ^ 2 + Sdata[[ k ]]$Q2u ^ 2 )
  }

  plot_lists( c( "GDPreal", "GDP100" ), Xdata, mdata, Mdata, sdMC = Sdata,
              statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, col = colors, mrk = transMk, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log real (initial prices) GDP",
              tit = "Capacity utilization",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Effective GDP", "GDP @ 100% utilization" ) )


  # ------ International trade ------

  plot_lists( c( "X1", "Im2" ), Xdata, mdata, Mdata, sdMC = Sdata,
              statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, col = colors, mrk = transMk, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log monetary values",
              tit = "International trade",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Exports", "Imports" ) )


  # ------ Trade balance in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "XnetGDP" ] <- Xdata[[ k ]]$Xnet / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "XnetGDP" ] <- mdata[[ k ]]$Xnet / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "XnetGDP" ] <- Mdata[[ k ]]$Xnet / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "XnetGDP" ] <- cdata[[ k ]]$Xnet / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "XnetGDP" ] <- Cdata[[ k ]]$Xnet / Xdata[[ k ]]$GDPnom
  }

  plot_lists( "XnetGDP", Xdata, mdata, Mdata, sdMC = Sdata, statMC = mcStat,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              col = colors, mrk = transMk, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Exports minus imports over GDP",
              tit = "Balance of trade",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ) )


  # ------ Tax & government expenditures in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "TaxGDP" ] <- Xdata[[ k ]]$Tax / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "TaxGDP" ] <- mdata[[ k ]]$Tax / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "TaxGDP" ] <- Mdata[[ k ]]$Tax / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "TaxGDP" ] <- cdata[[ k ]]$Tax / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "TaxGDP" ] <- Cdata[[ k ]]$Tax / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "GGDP" ] <- Xdata[[ k ]]$G / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GGDP" ] <- mdata[[ k ]]$G / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GGDP" ] <- Mdata[[ k ]]$G / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GGDP" ] <- cdata[[ k ]]$G / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GGDP" ] <- Cdata[[ k ]]$G / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "GbailGDP" ] <- Xdata[[ k ]]$Gbail / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GbailGDP" ] <- mdata[[ k ]]$Gbail / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GbailGDP" ] <- Mdata[[ k ]]$Gbail / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GbailGDP" ] <- cdata[[ k ]]$Gbail / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GedGDP" ] <- Cdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "GedGDP" ] <- Xdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GedGDP" ] <- mdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GedGDP" ] <- Mdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GedGDP" ] <- cdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GedGDP" ] <- Cdata[[ k ]]$Ged / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "GtrainGDP" ] <- Xdata[[ k ]]$Gtrain / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GtrainGDP" ] <- mdata[[ k ]]$Gtrain / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GtrainGDP" ] <- Mdata[[ k ]]$Gtrain / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GtrainGDP" ] <- cdata[[ k ]]$Gtrain / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GtrainGDP" ] <- Cdata[[ k ]]$Gtrain / Xdata[[ k ]]$GDPnom
  }

  plot_lists( c( "TaxGDP", "GGDP", "GbailGDP", "GedGDP", "GtrainGDP" ), Xdata, mdata,
              Mdata, cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Government tax income and expenditure over GDP",
              tit = "Government income and expenditure",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Tax", "Gov. expenditure", "Bank bail-out",
                        "Education exp.", "Training exp." ) )


  # ------ Government deficit in GDP terms------

  plot_lists( c( "DefGDP", "DefPgdp" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Government deficit over GDP",
              tit = "Government deficit",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Total", "Primary" ), trend = "loess" )


  # ------ Government debt in GDP terms ------

  plot_lists( "DebGDP", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Government debt over GDP",
              tit = "Government debt",
              subtit = paste( "MC runs =", nSize, "/ MC", Ptag[ "DebGDP" ],
                              cntLeg ),
              trend = "linear" )


  # ------ Total credit supply and loans in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "TCGDP" ] <- Xdata[[ k ]]$TC / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "TCGDP" ] <- mdata[[ k ]]$TC / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "TCGDP" ] <- Mdata[[ k ]]$TC / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "TCGDP" ] <- cdata[[ k ]]$TC / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "TCGDP" ] <- Cdata[[ k ]]$TC / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "LoansGDP" ] <- Xdata[[ k ]]$Loans / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "LoansGDP" ] <- mdata[[ k ]]$Loans / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "LoansGDP" ] <- Mdata[[ k ]]$Loans / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "LoansGDP" ] <- cdata[[ k ]]$Loans / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "LoansGDP" ] <- Cdata[[ k ]]$Loans / Xdata[[ k ]]$GDPnom
  }

  plot_lists( c( "TCGDP", "LoansGDP" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Total bank credit available and firm debt stock over GDP",
              tit = "Bank credit supply and firm loans",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Credit available", "Loans" ) )


  # ------ Credit demand and supply in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "CDGDP" ] <- Xdata[[ k ]]$CD / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "CDGDP" ] <- mdata[[ k ]]$CD / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "CDGDP" ] <- Mdata[[ k ]]$CD / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "CDGDP" ] <- cdata[[ k ]]$CD / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "CDGDP" ] <- Cdata[[ k ]]$CD / Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "CSGDP" ] <- Xdata[[ k ]]$CS / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "CSGDP" ] <- mdata[[ k ]]$CS / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "CSGDP" ] <- Mdata[[ k ]]$CS / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "CSGDP" ] <- cdata[[ k ]]$CS / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "CSGDP" ] <- Cdata[[ k ]]$CS / Xdata[[ k ]]$GDPnom
  }

  plot_lists( c( "CDGDP", "CSGDP" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Effective total firm credit demand and bank credit supply over GDP",
              tit = "Credit demand and supply flow on GDP",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Demand", "Supply" ) )


  # ------ Loans and bad debt in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "BadDebGDP" ] <- Xdata[[ k ]]$BadDeb / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "BadDebGDP" ] <- mdata[[ k ]]$BadDeb / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "BadDebGDP" ] <- Mdata[[ k ]]$BadDeb / Xdata[[ k ]]$GDPnom
    cdata[[ k ]][ "BadDebGDP" ] <- cdata[[ k ]]$BadDeb / Xdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "BadDebGDP" ] <- Cdata[[ k ]]$BadDeb / Xdata[[ k ]]$GDPnom
  }

  plot_lists( c( "LoansGDP", "BadDebGDP" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Firm debt stock and bad-debt on period over GDP",
              tit = "Firm loans and bank bad debt",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Loans", "Bad debt" ) )


  # ------ Bank fragility ------

  plot_lists( "Bda", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Accumulated banks bad debt over assets",
              tit = "Bank fragility",
              subtit = paste( "MC runs =", nSize, "/ MC", Ptag[ "Bda" ], cntLeg ),
              trend = "loess" )


  # ------ Capacity utilization and labor market participation rates ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "Lpart" ] <- Xdata[[ k ]]$L / Xdata[[ k ]]$Ls
    mdata[[ k ]][ "Lpart" ] <- mdata[[ k ]]$L / Xdata[[ k ]]$Ls
    Mdata[[ k ]][ "Lpart" ] <- Mdata[[ k ]]$L / Xdata[[ k ]]$Ls
    cdata[[ k ]][ "Lpart" ] <- cdata[[ k ]]$L / Xdata[[ k ]]$Ls
    Cdata[[ k ]][ "Lpart" ] <- Cdata[[ k ]]$L / Xdata[[ k ]]$Ls
  }

  plot_lists( c( "Q2u", "Lpart" ), Xdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Rates of capital utilization and labor participation",
              tit = "Capacity utilization and labor participation",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Capacity utilization", "Labor participation" ),
              trend = "loess" )


  # ------ Unemployment and vacancy rates ------

  plot_lists( c( "U", "V" ), Xdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Overall unemployment and vacancy rates",
              tit = "Unemployment and vacancy",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Unemployment", "Vacancy" ) )


  # ------ Unemployment rates by category ------

  plot_lists( c( "U1", "U2", "U3" ), Xdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time", ylab = "Unemployment rates",
              tit = "Unemployment by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Unemployment gap by category ------

  if ( nExp > 1 ) {

    var <- "U1"
    varNew <- "U1gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "U2"
    varNew <- "U2gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "U3"
    varNew <- "U3gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    plot_lists( c( "U1gap", "U2gap", "U3gap" ), Xdata, mdata, Mdata, sdMC = Sdata,
                statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
                CI = CI, col = colors, mrk = transMk, lty = lTypes,
                mCnt = mCnt, xlab = "Time", ylab = "Unemployment ratio gap",
                tit = "Unemployment gap",
                subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
                leg2 = c( "Primary education", "Secondary education",
                          "Tertiary education" ) )
  }


  # ------ Vacancy rates by category ------

  plot_lists( c( "V1", "V2", "V3" ), Xdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time", ylab = "Vacancy rates",
              tit = "Vacancy by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Vacancy gap by category ------

  if ( nExp > 1 ) {

    var <- "V1"
    varNew <- "V1gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "V2"
    varNew <- "V2gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "V3"
    varNew <- "V3gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        Xdata[[ k ]][ , var ] - Xdata[[ k + 1 ]][ , var ]
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      Xdata[[ nExp ]][ , var ] - Xdata[[ nExp - 1 ]][ , var ]
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    plot_lists( c( "V1gap", "V2gap", "V3gap" ), Xdata, mdata, Mdata, sdMC = Sdata,
                statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
                CI = CI, col = colors, mrk = transMk, lty = lTypes,
                mCnt = mCnt, xlab = "Time", ylab = "Vacancy ratio gap",
                tit = "Vacancy gap",
                subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
                leg2 = c( "Primary education", "Secondary education",
                          "Tertiary education" ) )
  }


  # ------ Real wages ------

  plot_lists( "wAvgReal", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Log average real wage", tit = "Real wage",
              subtit = paste( "MC runs =", nSize, "/ MC", Ptag[ "wAvgReal" ],
                              cntLeg ) )

  # ------ Real wages by category ------

  plot_lists( c( "wAvg1real", "wAvg2real", "wAvg3real" ), Xdata, mdata, Mdata,
              cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, mrk = transMk, col = colors, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log average real wage",
              tit = "Wages by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Wage gap by category ------

  if ( nExp > 1 ) {

    var <- "wAvg1real"
    varNew <- "w1gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        log0( Xdata[[ k ]][ , var ] ) - log0( Xdata[[ k + 1 ]][ , var ] )
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      log0( Xdata[[ nExp ]][ , var ] ) - log0(  Xdata[[ nExp - 1 ]][ , var ] )
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "wAvg2real"
    varNew <- "w2gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        log0( Xdata[[ k ]][ , var ] ) - log0( Xdata[[ k + 1 ]][ , var ] )
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      log0( Xdata[[ nExp ]][ , var ] ) - log0(  Xdata[[ nExp - 1 ]][ , var ] )
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    var <- "wAvg3real"
    varNew <- "w3gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        log0( Xdata[[ k ]][ , var ] ) - log0( Xdata[[ k + 1 ]][ , var ] )
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      log0( Xdata[[ nExp ]][ , var ] ) - log0(  Xdata[[ nExp - 1 ]][ , var ] )
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    plot_lists( c( "w1gap", "w2gap", "w3gap" ), Xdata, mdata, Mdata, sdMC = Sdata,
            statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
            CI = CI, col = colors, mrk = transMk, lty = lTypes,
            mCnt = mCnt, xlab = "Time", ylab = "Log average real wage gap",
            tit = "Wage gap",
            subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
            leg2 = c( "Primary education", "Secondary education",
                      "Tertiary education" ) )
  }


  # ------ Real wages by firm type ------

  plot_lists( c( "w2realPreChg", "w2realPosChg" ), Xdata, mdata, Mdata,
              cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, mrk = transMk, col = colors, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log average real wage",
              tit = "Wages by firm type",
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = firmTypes )


  # ------ Wage and bonus share in GDP terms ------

  for( k in 1 : nExp ) {
    Xdata[[ k ]][ "WGDP" ] <- ( Xdata[[ k ]]$W1 + Xdata[[ k ]]$W2 ) /
      Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "WGDP" ] <- ( mdata[[ k ]]$W1 + mdata[[ k ]]$W2 ) /
      Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "WGDP" ] <- ( Mdata[[ k ]]$W1 + Mdata[[ k ]]$W2 ) /
      Xdata[[ k ]]$GDPnom
    Sdata[[ k ]][ "WGDP" ] <- sqrt( Sdata[[ k ]]$W1 ^ 2 + Sdata[[ k ]]$W2 ^ 2 ) /
      Xdata[[ k ]]$GDPnom
    Xdata[[ k ]][ "Bon2GDP" ] <- Xdata[[ k ]]$Bon2 / Xdata[[ k ]]$GDPnom
    mdata[[ k ]][ "Bon2GDP" ] <- mdata[[ k ]]$Bon2 / Xdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "Bon2GDP" ] <- Mdata[[ k ]]$Bon2 / Xdata[[ k ]]$GDPnom
    Sdata[[ k ]][ "Bon2GDP" ] <- Sdata[[ k ]]$Bon2 / Xdata[[ k ]]$GDPnom
  }

  plot_lists( c( "WGDP", "Bon2GDP" ), Xdata, mdata, Mdata, sdMC = Sdata,
              leg = legends, statMC = mcStat, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Total wages and bonus on GDP",
              tit = "Wage share",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Wages", "Bonus" ), trend = "loess" )


  # ------ Wages spread ------

  plot_lists( "wLogSD", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Standard deviation of log real wage", tit = "Wage spread",
              subtit = paste( "MC runs =", nSize, "/ MC", Ptag[ "wLogSD" ],
                              cntLeg ),
              trend = "loess" )


  # ------ Gini index ------

  plot_lists( c( "Gini", "wGini" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Gini index", tit = "Gini index",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Total income", "Wage income only" ),
              trend = "loess" )


  # ------ Average tenure and vintage skills ------

  plot_lists( c( "sTavg", "sVavg" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Average worker skills level",
              tit = "Workers' skills",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Tenure skills", "Vintage skills" ) )


  # ------ Innovation and imitation ------

  plot_lists( c( "inn", "imi" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Share of innovating and imitating firms",
              tit = "Innovation and imitation",
              subtit = paste( "Capital-good sector only / MC runs =", nSize,
                              "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Innovation", "Imitation" ), trend = "loess" )


  # ------ Productivity by sector ------

  plot_lists( c( "A", "A1", "A2" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log = TRUE,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Average log labor productivity",
              tit = "Productivity by sector",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Overall", "Capital-good sector", "Consumption-good sector" ) )


  # ------ Productivity gap ------

  if ( nExp > 1 ) {

    var <- "A1"
    varNew <- "A1gap"

    for( k in 1 : ( nExp - 1 ) ) {
      Xdata[[ k ]][ varNew ] <- mdata[[ k ]][ varNew ] <- Mdata[[ k ]][ varNew ] <-
        log0( Xdata[[ k ]][ , var ] ) - log0( Xdata[[ k + 1 ]][ , var ] )
      Sdata[[ k ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )
    }

    Xdata[[ nExp ]][ varNew ] <- mdata[[ nExp ]][ varNew ] <- Mdata[[ nExp ]][ varNew ] <-
      log0( Xdata[[ nExp ]][ , var ] ) - log0( Xdata[[ nExp - 1 ]][ , var ] )
    Sdata[[ nExp ]][ varNew ] <- rep( 0, length( Xdata[[ k ]][ , var ] ) )

    plot_lists( varNew, Xdata, mdata, Mdata, sdMC = Sdata,
                statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
                CI = CI, col = colors, mrk = transMk, lty = lTypes,
                mCnt = mCnt, xlab = "Time", ylab = "Capital-good log labor productivity gap",
                tit = "Productivity gap",
                subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ) )
  }


  # ------ Productivity by firm type ------

  plot_lists( c( "A2preChg", "A2posChg" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Average log labor productivity",
              tit = "Productivity by firm type",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = firmTypes )


  # ------ Productivity spread by firm type ------

  plot_lists( c( "A2sdPreChg", "A2sdPosChg" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Standard deviation of firm log productivity",
              tit = "Productivity spread",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = firmTypes )


  # ------ Product quality by firm type ------

  plot_lists( c( "q2preChg", "q2posChg" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time",
              ylab = "Weighted average consumer-goods reference quality",
              tit = "Product quality",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = firmTypes, trend = "loess" )


  # ------ Market share of post-change firms ------

  plot_lists( "f2posChg", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = paste( "Market share of", firmTypes[2] ),
              tit = paste( "Market share of", firmTypes[2] ),
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", Ptag[ "f2posChg" ], cntLeg ) )


  # ------ Firms in the market ------

  plot_lists( c( "F2", "F1" ), Xdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Number of firms",
              tit = "Firms operating in the market",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Consumption goods", "Capital goods" ) )


  # ------ Firm entry and exit in the consumer market ------

  plot_lists( c( "entry2", "exit2" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time",
              ylab = "Share of total firms",
              tit = "Firm entry and exit in the consumption-goods market",
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Entry", "Exit" ), trend = "loess" )


  # ------ Firms net entry trend in the market ------

  for( k in 1 : nExp ) {
    # calculate net entry rate trends per MC sample
    nEntT1 <- nEntT2 <- matrix( nrow = 0, ncol = nTsteps )
    for( j in 1 : nSize ) {   # for each MC case
      nEntT1 <- rbind( nEntT1, hpfilter( mcData[[ k ]][ , "entry1exit", j ],
                                         smoothing ) $ trend[ , 1 ] )
      nEntT2 <- rbind( nEntT2, hpfilter( mcData[[ k ]][ , "entry2exit", j ],
                                         smoothing ) $ trend[ , 1 ] )
    }

    Xdata[[ k ]][ "nEntT1" ] <- colMeans( nEntT1, na.rm = TRUE )
    mdata[[ k ]][ "nEntT1" ] <- colMins( nEntT1, na.rm = TRUE )
    Mdata[[ k ]][ "nEntT1" ] <- colMaxs( nEntT1, na.rm = TRUE )
    Sdata[[ k ]][ "nEntT1" ] <- colSds( nEntT1, na.rm = TRUE )
    Xdata[[ k ]][ "nEntT2" ] <- colMeans( nEntT2, na.rm = TRUE )
    mdata[[ k ]][ "nEntT2" ] <- colMins( nEntT2, na.rm = TRUE )
    Mdata[[ k ]][ "nEntT2" ] <- colMaxs( nEntT2, na.rm = TRUE )
    Sdata[[ k ]][ "nEntT2" ] <- colSds( nEntT2, na.rm = TRUE )
  }

  plot_lists( c( "nEntT1", "nEntT2" ), Xdata, mdata, Mdata, sdMC = Sdata,
              leg = legends, statMC = mcStat, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Number of net entrant firms (HP-filtered)",
              tit = "Net entry of firms trend",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ) )


  # ------ Market-share turbulence ------

  plot_lists( c( "HP1", "HP2" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Hymer-Pashigian index",
              tit = "Market-share turbulence",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ),
              trend = "loess" )


  # ------ Concentration ------

  plot_lists( c( "HH1", "HH2" ), Xdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Standardized Herfindahl-Hirschman index",
              tit = "Market concentration",
              subtit = paste( "MC runs =", nSize, "/ MC", XtagAll, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ),
              trend = "loess" )


  # ------ Markup ------

  plot_lists( "mu2avg", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Weighted average mark-up rate",
              tit = "Mark-up",
              subtit = paste( "Consumption-good sector only / MC runs =", nSize,
                              "/ MC", Ptag[ "mu2avg" ], cntLeg ) )
}
