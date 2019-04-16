/******************************************************************************

	K+S LSD COUNTRY BRIDGES
	-----------------------
	
	The bridges between common variables among legacy and LSD code are 
	defined below.
 
 ******************************************************************************/

/*========== BRIDGES TO EXISTING VARIABLES IN K+S (COUNTRY LEVEL) ============*/

EQUATION( "Aleg" )
/*
Average productivity.
*/
RESULT( DO_EXT( KScountry, Am, 1 ) )

EQUATION( "Cleg" )
/*
Nominal aggregated Consumption.
*/
RESULT( V_EXT( KScountry, C ) )

EQUATION( "CrLeg" )
/*
Real aggregated Consumption.
*/
RESULT( V_EXT( KScountry, Creal ) )

EQUATION( "DebLeg" )
/*
Government accumulated debt.
*/
RESULT( V_EXT( KScountry, Deb ) )

EQUATION( "DefLeg" )
/*
Government deficit.
*/
RESULT( V_EXT( KScountry, Def ) )

EQUATION( "Gleg" )
/*
Government expenditure (exogenous demand).
*/
RESULT( DO_EXT( KScountry, G, 1 ) )

EQUATION( "GDPleg" )
/*
Gross Domestic Product (expenditure approach).
*/
RESULT( DO_EXT( KScountry, GDP1, 1 ) )

EQUATION( "GDPnomLeg" )
/*
Gross Domestic Product in monetary terms.
*/
RESULT( V_EXT( KScountry, GDPnom ) )

EQUATION( "IrLeg" )
/*
Real aggregated investment.
*/
RESULT( V_EXT( KScountry, Ireal ) )

EQUATION( "Nleg" )
/*
Total Inventories.
*/
RESULT( V_EXT( KScountry, Ntot ) )

EQUATION( "SavLeg" )
/*
Current consumers savings (unfulfilled consumption).
*/
RESULT( V_EXT( KScountry, Sav ) )

EQUATION( "SavAccLeg" )
/*
Accumulated consumers savings (unfulfilled consumption).
Does not include current period savings (Sav).
*/
RESULT( V_EXT( KScountry, SavAcc ) )

EQUATION( "TaxLeg" )
/*
Government tax income.
*/
RESULT( DO_EXT( KScountry, Tax, 1 ) )

EQUATION( "cEntryLeg" )
/*
Entry investment in both sectors for the period.
*/
RESULT( V_EXT( KScountry, cEntry ) )

EQUATION( "cExitLeg" )
/*
Exit costs in both sectors for the period.
*/
RESULT( V_EXT( KScountry, cExit ) )

EQUATION( "dAleg" )
/*
Average productivity rate of change (bounded)
*/
RESULT( V_EXT( KScountry, dAm ) )

EQUATION( "dGDPleg" )
/*
Gross Domestic Product growth (expenditure  approach).
*/
v[0] = DO_EXT( KScountry, GDP1, 1 );
v[1] = DO_EXT( KScountry, GDP1, 2 );
if ( v[0] > 0 && v[1] > 0 )
	v[0] = log( v[0] ) - log( v[1] );
else
	v[0] = 0.0;
RESULT( v[0] )

EQUATION( "dNleg" )
/*
Changes (delta) in Inventories.
*/
RESULT( V_EXT( KScountry, dNtot ) )


/*=========== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR LEVEL) ============*/

EQUATION( "A1leg" )
/*
Average productivity of sector 1.
*/
RESULT( V_EXTS( PARENT, KScountry, Am1 ) )

EQUATION( "Deb1leg" )
/*
Total Debt of sector 1.
*/
RESULT( V_EXTS( PARENT, KScountry, Deb1tot ) )

EQUATION( "F1leg" )
/*
Number of operating firms in sector 1.
*/
RESULT( DO_EXTS( PARENT, KScountry, F1, 2 ) )

EQUATION( "L1dLeg" )
/*
Desired labor demand for sector 1 (before shortages).
*/
RESULT( V_EXTS( PARENT, KScountry, L1dTot ) )

EQUATION( "L1rdLeg" )
/*
Final R&D labor demand for sector 1.
*/
RESULT( V_EXTS( PARENT, KScountry, L1rdTot ) )

EQUATION( "NW1leg" )
/*
Total net Worth of sector 1.
*/
RESULT( V_EXTS( PARENT, KScountry, NW1tot ) )

EQUATION( "PPIleg" )
/*
Production Price Index.
*/
RESULT( DO_EXTS( PARENT, KScountry, PPI, 1 ) )

EQUATION( "A2leg" )
/*
Average productivity of sector 2.
*/
RESULT( V_EXTS( PARENT, KScountry, Am2 ) )

EQUATION( "CPIleg" )
/*
Consumption Price Index.
*/
RESULT( DO_EXTS( PARENT, KScountry, CPI, 1 ) )

EQUATION( "Deb2leg" )
/*
Total Debt of sector 2.
*/
RESULT( V_EXTS( PARENT, KScountry, Deb2tot ) )

EQUATION( "D2leg" )
/*
Total Demand for sector 2.
*/
RESULT( V_EXTS( PARENT, KScountry, D2tot ) )

EQUATION( "F2leg" )
/*
Number of operating firms in sector 2.
*/
RESULT( DO_EXTS( PARENT, KScountry, F2, 2 ) )

EQUATION( "L2d0leg" )
/*
Desired labor demand for sector 2 (before shortages).
*/
RESULT( V_EXTS( PARENT, KScountry, L2dTot ) )

EQUATION( "NW2leg" )
/*
Total net Worth of sector 2.
*/
RESULT( V_EXTS( PARENT, KScountry, NW2tot ) )

EQUATION( "SIrLeg" )
/*
Real total Substitution Investment.
*/
RESULT( V_EXTS( PARENT, KScountry, SItot ) )

EQUATION( "dCPIleg" )
/*
CPI first difference (in log).
*/
RESULT( DO_EXTS( PARENT, KScountry, dCPI, 1 ) )

EQUATION( "wLeg" )
/*
Average nominal wage.
*/
RESULT( DO_EXTS( PARENT, KScountry, w, 2 ) )


/*========= BRIDGES TO EXISTING VARIABLES IN K+S (MACRO STATISTICS) ==========*/

EQUATION( "DebGDPleg" )
/*
Government Debt on GDP ratio.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, DebGDP ) )

EQUATION( "DefGDPleg" )
/*
Government Deficit on GDP ratio.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, DefGDP ) )

EQUATION( "DivTotLeg" )
/*
Total dividends paid by firms.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, DivTot, 1 ) )

EQUATION( "GbailLeg" )
/*
Government expenditure with bailouts (banks and consumers).
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Gbail ) )


/*======= BRIDGES TO EXISTING VARIABLES IN K+S (SECTORAL STATISTICS) =========*/

EQUATION( "A2sdLeg" )
/*
Standard deviation of productivity in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Am2sd ) )

EQUATION( "D1leg" )
/*
Total Demand for sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, D1tot ) )

EQUATION( "EIrLeg" )
/*
Real total Expansion Investment.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, EItot ) )

EQUATION( "HH1leg" )
/*
Herfindahl-Hirschman Index for sector 1
Sum of squares of market share
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, H1 ) )

EQUATION( "HH2leg" )
/*
Herfindahl-Hirschman Index for sector 2
Sum of squares of market share
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, H2 ) )

EQUATION( "HP1leg" )
/*
Hymer-Pashigian index for sector 1
Sum of market share changes (delta)
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, dF1 ) )

EQUATION( "HP2leg" )
/*
Hymer-Pashigian index for sector 2
Sum of market share changes (delta)
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, dF2 ) )

EQUATION( "ImiLeg" )
/*
Percentage of firms that succesfully imitate in sector 1
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, ImiTot ) )

EQUATION( "InnLeg" )
/*
Percentage of firms that succesfully innovate in sector 1
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, InnTot ) )

EQUATION( "Pi1leg" )
/*
Total Profits of sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Pi1tot ) )

EQUATION( "Pi2leg" )
/*
Total Profits of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Pi2tot ) )

EQUATION( "Q1eLeg" )
/*
Total Production of sector 1 (real).
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Q1tot ) )

EQUATION( "S1leg" )
/*
Total sales of sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, S1tot ) )

EQUATION( "S2leg" )
/*
Total sales of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, S2tot ) )

EQUATION( "mu2avgLeg" )
/*
Average Markup of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, Mu2avg ) )

EQUATION( "n1entLeg" )
/*
Number of entering firms in sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, n1ent ) )

EQUATION( "n2entLeg" )
/*
Number of entering firms in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, n2ent ) )

EQUATION( "n1extLeg" )
/*
Number of exiting firms in sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, n1ext ) )

EQUATION( "n2extLeg" )
/*
Number of exiting firms in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, n2ext ) )


/*========= BRIDGES TO EXISTING VARIABLES IN K+S (LABOR STATISTICS) ==========*/

EQUATION( "Uleg" )
/*
Unemployment rate.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, U, 1 ) )

EQUATION( "LDleg" )
/*
Labor aggregated Demand.
*/
RESULT( V_EXTS( GRANDPARENT, KScountry, LD ) )


/*======== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR 1 FIRM LEVEL) ========*/

EQUATION( "_AtauLeg" )
/*
Productivity of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, B1, V( "_ID1" ) ) )

EQUATION( "_BtauLeg" )
/*
Productivity of machines produced by a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, A1, V( "_ID1" ) ) )

EQUATION( "_Deb1leg" )
/*
Stock of bank debt of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Deb1, 1, V( "_ID1" ) ) )

EQUATION( "_BCleg" )
/*
Number of buying clients of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, nclient, 1, V( "_ID1" ) ) )

EQUATION( "_L1dLeg" )
/*
Total desired workers (production + R&D) in firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Ld1d, V( "_ID1" ) ) )

EQUATION( "_NW1leg" )
/*
Net wealth (free cash) of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, NW1, 1, V( "_ID1" ) ) )

EQUATION( "_Pi1leg" )
/*
Profit of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Pi1, V( "_ID1" ) ) )

EQUATION( "_Q1eLeg" )
/*
Size of a firm (output) in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, size1, 1, V( "_ID1" ) ) )

EQUATION( "_S1leg" )
/*
Sales of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, S1, 1, V( "_ID1" ) ) )

EQUATION( "_c1leg" )
/*
Unit cost of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, c1, V( "_ID1" ) ) )

EQUATION( "_p1leg" )
/*
Price of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, p1, 1, V( "_ID1" ) ) )


/*======== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR 2 FIRM LEVEL) ========*/

EQUATION( "_A2leg" )
/*
Productivity of a firm in sector 2.
*/
v[0] = V( "_ID2" );
if ( DO_EXTS( GRANDPARENT, KScountry, Ke, v[0] ) == 0 )
	v[1] = DO_EXTS( GRANDPARENT, KScountry, A2, v[0] );
else
	v[1] = 0;
RESULT( v[1] == 0 ? NAN : v[1] )

EQUATION( "_B2leg" )
/*
Total bonus paid by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, B2, V( "_ID2" ) ) )

EQUATION( "_D2leg" )
/*
Effective demand (delivered) for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, D2, 1, V( "_ID2" ) ) )

EQUATION( "_D2eLeg" )
/*
Expected demand of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, De, 1, V( "_ID2" ) ) )

EQUATION( "_D2pLeg" )
/*
Potential demand (consumer requests) for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, D2pot, 1, V( "_ID2" ) ) )

EQUATION( "_Deb2leg" )
/*
Stock of bank debt of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Deb2, 1, V( "_ID2" ) ) )

EQUATION( "_EIleg" )
/*
Expansion investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, EI, 1, V( "_ID2" ) ) )

EQUATION( "_EIdLeg" )
/*
Expansion investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, EId, V( "_ID2" ) ) )

EQUATION( "_KdLeg" )
/*
Desired capital of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Kd, V( "_ID2" ) ) )

EQUATION( "_Kleg" )
/*
Capital employed by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, K, V( "_ID2" ) ) )

EQUATION( "_Nleg" )
/*
Inventories (unsold output) of firm in consumption-good sector
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, N, 1, V( "_ID2" ) ) )

EQUATION( "_NW2leg" )
/*
Net wealth (free cash) of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, NW2, 1, V( "_ID2" ) ) )

EQUATION( "_Pi2leg" )
/*
Profits of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Pi2, V( "_ID2" ) ) )

EQUATION( "_Q2leg" )
/*
Effective production volume for a firm in sector 2 (after financial, macro labor
& market labor constraints)
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Q2, 1, V( "_ID2" ) ) )

EQUATION( "_Q2dLeg" )
/*
Desired production volume for a firm in sector 2 (after financial & macro labor
constraints)
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Q2d, V( "_ID2" ) ) )

EQUATION( "_Q2fLeg" )
/*
Production volume before labor/financial constraint for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, Qd, V( "_ID2" ) ) )

EQUATION( "_S2leg" )
/*
Sales of a firm in sector 2.
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, S2, 1, V( "_ID2" ) ) )

EQUATION( "_SIdLeg" )
/*
Substitution investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, SId, V( "_ID2" ) ) )

EQUATION( "_SIleg" )
/*
Substitution investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, SI, 1, V( "_ID2" ) ) )

EQUATION( "_entrant2leg" )
/*
Indicates entry in market this period (=1) or not (=0) in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, ind_ee2, V( "_ID2" ) ) )

EQUATION( "_c2eLeg" )
/*
Effective unit cost of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, c2e, V( "_ID2" ) ) )

EQUATION( "_f2leg" )
/*
Market share of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, f2, 1, V( "_ID2" ) ) )

EQUATION( "_l2leg" )
/*
Unfilled demand for goods from a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, l2, V( "_ID2" ) ) )

EQUATION( "_p2leg" )
/*
Price of goods from a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, KScountry, p2, 1, V( "_ID2" ) ) )

EQUATION( "_supplierLeg" )
/*
Machine supplier for a firm in sector 2 during the period
If no supplier is defined yet, select a random one and update K+S
*/
j = V( "_ID2" );
i = DO_EXTS( GRANDPARENT, KScountry, fornit, j );
if ( i < 1 || i > V_EXTS( GRANDPARENT, KScountry, F1max ) )
{	
	i = DO_EXTS( GRANDPARENT, KScountry, DRAW_FIRM, 1, false );
	WRITE_ARG_EXTS( GRANDPARENT, KScountry, fornit, i, j );
	WRITE_ARG_EXTS( GRANDPARENT, KScountry, Match, 1, j, i );
}
RESULT( i )
