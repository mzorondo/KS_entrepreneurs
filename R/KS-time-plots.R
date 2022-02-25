#******************************************************************
#
# ---------------- K+S aggregates time plots --------------------
#
#******************************************************************

# remove warnings for support functions
# !diagnostics suppress = log0, plot_lists, hpfilter, colSds, colMins, colMaxs

time_plots <- function( mcData, Pdata, mdata, Mdata, Sdata, cdata, Cdata, mcStat,
                        nExp, nSize, nTsteps, mCnt, TmaskPlot, CI, legends,
                        cntLeg, colors, lTypes, smoothing, transMk, firmTypes ) {

  # ------ Real GDP, consumption and investment ------

  plot_lists( c( "GDPreal", "Ireal", "Creal" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              col = colors, mrk = transMk, lty = lTypes,
              xlab = "Time", ylab = "Log real (initial prices) aggregate",
              tit = "Real GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )


  # ------ Nominal GDP, consumption and investment ------

  plot_lists( c( "GDPnom", "Inom", "C" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              col = colors, mrk = transMk, lty = lTypes,
              xlab = "Time", ylab = "Log nominal (current prices) aggregate",
              tit = "Nominal GDP, investment and consumption",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "GDP", "Investment", "Consumption" ) )


  # ------ Capacity utilization ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "GDP100" ] <- Pdata[[ k ]]$GDPreal / Pdata[[ k ]]$Q2u
    mdata[[ k ]][ "GDP100" ] <- mdata[[ k ]]$GDPreal / Pdata[[ k ]]$Q2u
    Mdata[[ k ]][ "GDP100" ] <- Mdata[[ k ]]$GDPreal / Pdata[[ k ]]$Q2u
    Sdata[[ k ]][ "GDP100" ] <- sqrt( Sdata[[ k ]]$GDPreal ^ 2 + Sdata[[ k ]]$Q2u ^ 2 )
  }

  plot_lists( c( "GDPreal", "GDP100" ), Pdata, mdata, Mdata, sdMC = Sdata,
              statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, col = colors, mrk = transMk, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log real (initial prices) GDP",
              tit = "Capacity utilization",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Effective GDP", "GDP @ 100% utilization" ) )


  # ------ International trade ------

  plot_lists( c( "X1", "Im2" ), Pdata, mdata, Mdata, sdMC = Sdata,
              statMC = mcStat, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, col = colors, mrk = transMk, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log monetary values",
              tit = "International trade",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Exports", "Imports" ) )


  # ------ Trade balance in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "XnetGDP" ] <- Pdata[[ k ]]$Xnet / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "XnetGDP" ] <- mdata[[ k ]]$Xnet / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "XnetGDP" ] <- Mdata[[ k ]]$Xnet / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "XnetGDP" ] <- cdata[[ k ]]$Xnet / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "XnetGDP" ] <- Cdata[[ k ]]$Xnet / Pdata[[ k ]]$GDPnom
  }

  plot_lists( "XnetGDP", Pdata, mdata, Mdata, sdMC = Sdata, statMC = mcStat,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              col = colors, mrk = transMk, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Exports minus imports over GDP",
              tit = "Balance of trade",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ) )


  # ------ Tax & government expenditures in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "TaxGDP" ] <- Pdata[[ k ]]$Tax / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "TaxGDP" ] <- mdata[[ k ]]$Tax / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "TaxGDP" ] <- Mdata[[ k ]]$Tax / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "TaxGDP" ] <- cdata[[ k ]]$Tax / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "TaxGDP" ] <- Cdata[[ k ]]$Tax / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "GGDP" ] <- Pdata[[ k ]]$G / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GGDP" ] <- mdata[[ k ]]$G / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GGDP" ] <- Mdata[[ k ]]$G / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GGDP" ] <- cdata[[ k ]]$G / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GGDP" ] <- Cdata[[ k ]]$G / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "GbailGDP" ] <- Pdata[[ k ]]$Gbail / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GbailGDP" ] <- mdata[[ k ]]$Gbail / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GbailGDP" ] <- Mdata[[ k ]]$Gbail / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GbailGDP" ] <- cdata[[ k ]]$Gbail / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GedGDP" ] <- Cdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "GedGDP" ] <- Pdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GedGDP" ] <- mdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GedGDP" ] <- Mdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GedGDP" ] <- cdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GedGDP" ] <- Cdata[[ k ]]$Ged / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "GtrainGDP" ] <- Pdata[[ k ]]$Gtrain / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "GtrainGDP" ] <- mdata[[ k ]]$Gtrain / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "GtrainGDP" ] <- Mdata[[ k ]]$Gtrain / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "GtrainGDP" ] <- cdata[[ k ]]$Gtrain / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "GtrainGDP" ] <- Cdata[[ k ]]$Gtrain / Pdata[[ k ]]$GDPnom
  }

  plot_lists( c( "TaxGDP", "GGDP", "GbailGDP", "GedGDP", "GtrainGDP" ), Pdata, mdata,
              Mdata, cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Government tax income and expenditure over GDP",
              tit = "Government income and expenditure",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Tax", "Gov. expenditure", "Bank bail-out",
                        "Education exp.", "Training exp." ) )


  # ------ Government deficit in GDP terms------

  plot_lists( c( "DefGDP", "DefPgdp" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Government deficit over GDP",
              tit = "Government deficit",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Total", "Primary" ), trend = "loess" )


  # ------ Government debt in GDP terms ------

  plot_lists( "DebGDP", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, xlab = "Time", ylab = "Government debt over GDP",
              tit = "Government debt",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              trend = "linear" )


  # ------ Total credit supply and loans in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "TCGDP" ] <- Pdata[[ k ]]$TC / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "TCGDP" ] <- mdata[[ k ]]$TC / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "TCGDP" ] <- Mdata[[ k ]]$TC / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "TCGDP" ] <- cdata[[ k ]]$TC / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "TCGDP" ] <- Cdata[[ k ]]$TC / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "LoansGDP" ] <- Pdata[[ k ]]$Loans / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "LoansGDP" ] <- mdata[[ k ]]$Loans / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "LoansGDP" ] <- Mdata[[ k ]]$Loans / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "LoansGDP" ] <- cdata[[ k ]]$Loans / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "LoansGDP" ] <- Cdata[[ k ]]$Loans / Pdata[[ k ]]$GDPnom
  }

  plot_lists( c( "TCGDP", "LoansGDP" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Total bank credit available and firm debt stock over GDP",
              tit = "Bank credit supply and firm loans",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Credit available", "Loans" ) )


  # ------ Credit demand and supply in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "CDGDP" ] <- Pdata[[ k ]]$CD / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "CDGDP" ] <- mdata[[ k ]]$CD / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "CDGDP" ] <- Mdata[[ k ]]$CD / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "CDGDP" ] <- cdata[[ k ]]$CD / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "CDGDP" ] <- Cdata[[ k ]]$CD / Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "CSGDP" ] <- Pdata[[ k ]]$CS / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "CSGDP" ] <- mdata[[ k ]]$CS / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "CSGDP" ] <- Mdata[[ k ]]$CS / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "CSGDP" ] <- cdata[[ k ]]$CS / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "CSGDP" ] <- Cdata[[ k ]]$CS / Pdata[[ k ]]$GDPnom
  }

  plot_lists( c( "CDGDP", "CSGDP" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Effective total firm credit demand and bank credit supply over GDP",
              tit = "Credit demand and supply flow on GDP",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Demand", "Supply" ) )


  # ------ Loans and bad debt in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "BadDebGDP" ] <- Pdata[[ k ]]$BadDeb / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "BadDebGDP" ] <- mdata[[ k ]]$BadDeb / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "BadDebGDP" ] <- Mdata[[ k ]]$BadDeb / Pdata[[ k ]]$GDPnom
    cdata[[ k ]][ "BadDebGDP" ] <- cdata[[ k ]]$BadDeb / Pdata[[ k ]]$GDPnom
    Cdata[[ k ]][ "BadDebGDP" ] <- Cdata[[ k ]]$BadDeb / Pdata[[ k ]]$GDPnom
  }

  plot_lists( c( "LoansGDP", "BadDebGDP" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Firm debt stock and bad-debt on period over GDP",
              tit = "Firm loans and bank bad debt",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Loans", "Bad debt" ) )


  # ------ Bank fragility ------

  plot_lists( "Bda", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Accumulated banks bad debt over assets",
              tit = "Bank fragility",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              trend = "loess" )


  # ------ Capacity utilization and labor market participation rates ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "Lpart" ] <- Pdata[[ k ]]$L / Pdata[[ k ]]$Ls
    mdata[[ k ]][ "Lpart" ] <- mdata[[ k ]]$L / Pdata[[ k ]]$Ls
    Mdata[[ k ]][ "Lpart" ] <- Mdata[[ k ]]$L / Pdata[[ k ]]$Ls
    cdata[[ k ]][ "Lpart" ] <- cdata[[ k ]]$L / Pdata[[ k ]]$Ls
    Cdata[[ k ]][ "Lpart" ] <- Cdata[[ k ]]$L / Pdata[[ k ]]$Ls
  }

  plot_lists( c( "Q2u", "Lpart" ), Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Rates of capital utilization and labor participation",
              tit = "Capacity utilization and labor participation",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Capacity utilization", "Labor participation" ),
              trend = "loess" )


  # ------ Unemployment and vacancy rates ------

  plot_lists( c( "U", "V" ), Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Overall unemployment and vacancy rates",
              tit = "Unemployment and vacancy",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Unemployment", "Vacancy" ) )


  # ------ Unemployment rates by category ------

  plot_lists( c( "U1", "U2", "U3" ), Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time", ylab = "Unemployment rates",
              tit = "Unemployment by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Vacancy rates by category ------

  plot_lists( c( "V1", "V2", "V3" ), Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk, col = colors,
              lty = lTypes, mCnt = mCnt, xlab = "Time", ylab = "Vacancy rates",
              tit = "Vacancy by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Real wages ------

  plot_lists( "wAvgReal", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Log average real wage", tit = "Real wage",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ) )


  # ------ Real wages by category ------

  plot_lists( c( "wAvg1real", "wAvg2real", "wAvg3real" ), Pdata, mdata, Mdata,
              cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, mrk = transMk, col = colors, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log average real wage",
              tit = "Wages by education level",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Primary education", "Secondary education",
                        "Tertiary education" ) )


  # ------ Real wages by firm type ------

  plot_lists( c( "w2realPreChg", "w2realPosChg" ), Pdata, mdata, Mdata,
              cdata, Cdata, leg = legends, mask = TmaskPlot, nMC = nSize,
              CI = CI, log0 = TRUE, mrk = transMk, col = colors, lty = lTypes,
              mCnt = mCnt, xlab = "Time", ylab = "Log average real wage",
              tit = "Wages by firm type",
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", mcStat, cntLeg ),
              leg2 = firmTypes )


  # ------ Wage and bonus share in GDP terms ------

  for( k in 1 : nExp ) {
    Pdata[[ k ]][ "WGDP" ] <- ( Pdata[[ k ]]$W1 + Pdata[[ k ]]$W2 ) /
      Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "WGDP" ] <- ( mdata[[ k ]]$W1 + mdata[[ k ]]$W2 ) /
      Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "WGDP" ] <- ( Mdata[[ k ]]$W1 + Mdata[[ k ]]$W2 ) /
      Pdata[[ k ]]$GDPnom
    Sdata[[ k ]][ "WGDP" ] <- sqrt( Sdata[[ k ]]$W1 ^ 2 + Sdata[[ k ]]$W2 ^ 2 ) /
      Pdata[[ k ]]$GDPnom
    Pdata[[ k ]][ "Bon2GDP" ] <- Pdata[[ k ]]$Bon2 / Pdata[[ k ]]$GDPnom
    mdata[[ k ]][ "Bon2GDP" ] <- mdata[[ k ]]$Bon2 / Pdata[[ k ]]$GDPnom
    Mdata[[ k ]][ "Bon2GDP" ] <- Mdata[[ k ]]$Bon2 / Pdata[[ k ]]$GDPnom
    Sdata[[ k ]][ "Bon2GDP" ] <- Sdata[[ k ]]$Bon2 / Pdata[[ k ]]$GDPnom
  }

  plot_lists( c( "WGDP", "Bon2GDP" ), Pdata, mdata, Mdata, sdMC = Sdata,
              leg = legends, statMC = mcStat, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Total wages and bonus on GDP",
              tit = "Wage share",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Wages", "Bonus" ), trend = "loess" )


  # ------ Wages spread ------

  plot_lists( "wLogSD", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Standard deviation of log real wage", tit = "Wage spread",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              trend = "loess" )


  # ------ Gini index ------

  plot_lists( c( "Gini", "wGini" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Gini index", tit = "Gini index",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Total income", "Wage income only" ),
              trend = "loess" )


  # ------ Average tenure and vintage skills ------

  plot_lists( c( "sTavg", "sVavg" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Average worker skills level",
              tit = "Workers' skills",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Tenure skills", "Vintage skills" ) )


  # ------ Innovation and imitation ------

  plot_lists( c( "inn", "imi" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Share of innovating and imitating firms",
              tit = "Innovation and imitation",
              subtit = paste( "Capital-good sector only / MC runs =", nSize,
                              "/ MC", mcStat, cntLeg ),
              leg2 = c( "Innovation", "Imitation" ), trend = "loess" )


  # ------ Productivity by sector ------

  plot_lists( c( "A", "A1", "A2" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log = TRUE,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Relative average log labor productivity",
              tit = "Productivity by sector",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Overall", "Capital-good sector", "Consumption-good sector" ) )


  # ------ Productivity by firm type ------

  plot_lists( c( "A2preChg", "A2posChg" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI, log0 = TRUE,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Relative average log labor productivity",
              tit = "Productivity by firm type",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = firmTypes )


  # ------ Productivity spread by firm type ------

  plot_lists( c( "A2sdPreChg", "A2sdPosChg" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Standard deviation of firm log productivity",
              tit = "Productivity spread",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = firmTypes )


  # ------ Product quality by firm type ------

  plot_lists( c( "q2preChg", "q2posChg" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time",
              ylab = "Weighted average consumer-goods reference quality",
              tit = "Product quality",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = firmTypes, trend = "loess" )


  # ------ Market share of post-change firms ------

  plot_lists( "f2posChg", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = paste( "Market share of", firmTypes[2] ),
              tit = paste( "Market share of", firmTypes[2] ),
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", mcStat, cntLeg ) )


  # ------ Firms in the market ------

  plot_lists( c( "F2", "F1" ), Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Number of firms",
              tit = "Firms operating in the market",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Consumption goods", "Capital goods" ) )


  # ------ Firm entry and exit in the consumer market ------

  plot_lists( c( "entry2", "exit2" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time",
              ylab = "Share of total firms",
              tit = "Firm entry and exit in the consumption-goods market",
              subtit = paste( "Consumption-good sector only / MC runs =",
                              nSize, "/ MC", mcStat, cntLeg ),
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

    Pdata[[ k ]][ "nEntT1" ] <- colMeans( nEntT1, na.rm = TRUE )
    mdata[[ k ]][ "nEntT1" ] <- colMins( nEntT1, na.rm = TRUE )
    Mdata[[ k ]][ "nEntT1" ] <- colMaxs( nEntT1, na.rm = TRUE )
    Sdata[[ k ]][ "nEntT1" ] <- colSds( nEntT1, na.rm = TRUE )
    Pdata[[ k ]][ "nEntT2" ] <- colMeans( nEntT2, na.rm = TRUE )
    mdata[[ k ]][ "nEntT2" ] <- colMins( nEntT2, na.rm = TRUE )
    Mdata[[ k ]][ "nEntT2" ] <- colMaxs( nEntT2, na.rm = TRUE )
    Sdata[[ k ]][ "nEntT2" ] <- colSds( nEntT2, na.rm = TRUE )
  }

  plot_lists( c( "nEntT1", "nEntT2" ), Pdata, mdata, Mdata, sdMC = Sdata,
              leg = legends, statMC = mcStat, mask = TmaskPlot, nMC = nSize,
              CI = CI, mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Number of net entrant firms (HP-filtered)",
              tit = "Net entry of firms trend",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ) )


  # ------ Market-share turbulence ------

  plot_lists( c( "HP1", "HP2" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Hymer-Pashigian index",
              tit = "Market-share turbulence",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ),
              trend = "loess" )


  # ------ Concentration ------

  plot_lists( c( "HH1", "HH2" ), Pdata, mdata, Mdata, cdata, Cdata,
              leg = legends, mask = TmaskPlot, nMC = nSize, CI = CI,
              mrk = transMk, col = colors, lty = lTypes, mCnt = mCnt,
              xlab = "Time", ylab = "Standardized Herfindahl-Hirschman index",
              tit = "Market concentration",
              subtit = paste( "MC runs =", nSize, "/ MC", mcStat, cntLeg ),
              leg2 = c( "Capital-good sector", "Consumption-good sector" ),
              trend = "loess" )


  # ------ Markup ------

  plot_lists( "mu2avg", Pdata, mdata, Mdata, cdata, Cdata, leg = legends,
              mask = TmaskPlot, nMC = nSize, CI = CI, mrk = transMk,
              col = colors, lty = lTypes, mCnt = mCnt, xlab = "Time",
              ylab = "Weighted average mark-up rate",
              tit = "Mark-up",
              subtit = paste( "Consumption-good sector only / MC runs =", nSize,
                              "/ MC", mcStat, cntLeg ) )
}
