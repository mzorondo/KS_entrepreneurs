/******************************************************************************

	K+S LSD COUNTRY BRIDGES
	-----------------------
	
	The bridges between common variables among legacy and LSD code are 
	defined below.
 
 ******************************************************************************/

/*========== BRIDGES FROM LSD TO EXISTING VARIABLES IN LEGACY K+S ============*/

EQUATION( "feedLaborMkt" )
/*
Feed labor market results back into main K+S country object
*/

// first make sure labor market is closed for the period
VS( LABMKTL0, "retires" );								// process retirements
VS( LABMKTL0, "quits" );								// process quits
v[1] = VS( CAPMKTL0, "fires1" );						// process firing sector 1
v[2] = VS( CONSMKTL0, "fires2" );						// process firing sector 2
v[3] = VS( CAPMKTL0, "hires1" );						// process hiring sector 1
v[4] = VS( CONSMKTL0, "hires2" );						// process hiring sector 2

WRITE_EXT( country, fires1tot, v[1] + VS( CAPMKTL0, "quits1" ) + 
		   VS( CAPMKTL0, "retires1" ) );				// leaves in sector 1
WRITE_EXT( country, fires2tot, v[2] + VS( CONSMKTL0, "quits2" ) + 
		   VS( CONSMKTL0, "retires2" ) );				// leaves in sector 2
WRITE_EXT( country, hires1tot, v[3] );				// hires in sector 1
WRITE_EXT( country, hires2tot, v[4] );				// hires in sector 2
WRITE_EXT( country, LS, VS( LABMKTL0,  "Ls" ) );		// total labor supply
WRITE_EXT( country, LD, VS( LABMKTL0,  "L" ) );		// total labor demand
WRITE_EXT( country, LDprod, v[5] - VS( CAPMKTL0, "L1rd" ) );// demand except R&D
WRITE_EXT( country, L1tot, VS( CAPMKTL0, "L1" ) );	// labor demand in sector 1
WRITE_EXT( country, L2tot, VS( CONSMKTL0, "L2" ) );	// labor demand in sector 2
WRITE_EXT( country, L1dTot, VS( CAPMKTL0, "L1d" ) );	// desired labor demand sector 2
WRITE_EXT( country, L2dTot, VS( CONSMKTL0, "L2d" ) );	// desired labor demand sector 2
WRITE_EXT( country, L1ent, VS( CAPMKTL0, "L1ent" ) );	// labor entry rate in sector 1
WRITE_EXT( country, L2ent, VS( CONSMKTL0, "L2ent" ) );// labor entry rate in sector 2
WRITE_EXT( country, L1ext, VS( CAPMKTL0, "L1ext" ) );	// labor exit rate in sector 1
WRITE_EXT( country, L2ext, VS( CONSMKTL0, "L2ext" ) );// labor exit rate in sector 2
WRITE_EXT( country, L1vac, VS( CAPMKTL0, "L1vac" ) );	// labor vacan. rate in sector 1
WRITE_EXT( country, L2vac, VS( CONSMKTL0, "L2vac" ) );// labor vacan. rate in sector 2
WRITE_EXT( country, tenure, VS( LABMKTL0, "TeAvg" ) );// average tenure in job
WRITE_EXT( country, Ushort, VS( LABMKTL0, "Us" ) );	// Short term (1 per.) unempl.
WRITE_EXT( country, wSD, VS( LABMKTL0, "wLogSDEmp" ) );// Std. Dev. of log wages empl.
WRITE_EXT( country, Wtot1, VS( CAPMKTL0, "W1" ) );	// total wages in sector 1
WRITE_EXT( country, Wtot2, VS( CONSMKTL0, "W2" ) );	// total wages in sector 2
WRITE_EXT( country, Pi2rateAvg, VS( CONSMKTL0, "Pi2rateAvg" ) );// avg profit rate sector 2
WRITE_EXT( country, r, VS( FINMKTL0, "r" ) );			// interest rate (central bank)
WRITE_EXT( country, rDeb, VS( FINMKTL0, "rDeb" ) );	// interest rate (bank debt)
WRITE_EXT( country, rRes, VS( FINMKTL0, "rRes" ) );	// interest rate (bank reserves)
WRITE_EXT( country, phi, VS( FINMKTL0, "phi" ) );		// unemployment benefit rate
WRITE_EXT( country, GbailB, VLS( FINMKTL0, "GbailB", 1 ) );// banks bailout in t-1
WRITE_ARG_EXT( country, w, VS( LABMKTL0, "wAvgEmp" ), 1 );// average wage for employed
WRITE_ARG_EXT( country, Em2, VS( CONSMKTL0, "Eavg" ), 1 );// average competitiveness

// inject firm level data

v[7] = VS( CAPMKTL0, "w1avg" );							// average wage in sector 1
CYCLES( CAPMKTL0, cur, "Firm1" )						// sector 1 firms
{
	i = VS( cur, "_ID1" );								// firm ID
	WRITE_ARG_EXT( country, w1, v[7], i );			// average wage
}

VS( CONSMKTL0, "f2avg" );								// make sure m.s. are rescaled

v[8] = VS( CONSMKTL0, "b" );							// pre-change payback
v[9] = VS( CONSMKTL0, "bChg" );							// post-change payback
CYCLES( CONSMKTL0, cur, "Firm2" )						// sector 2 firms
{
	j = VS( cur, "_ID2" );								// firm ID
	WRITE_ARG_EXT( country, Ld2, VS( cur, "_L2" ), 1, j );// firm eff. labor
	WRITE_ARG_EXT( country, f2, VS( cur, "_f2" ), 1, j );// firm market share
	WRITE_ARG_EXT( country, w2, VS( cur, "_w2avg" ), j );// firm avg. wage
	WRITE_ARG_EXT( country, W2, VS( cur, "_W2" ), j ); // total firm wages
	
	if ( VS( cur, "_postChg" ) )
		WRITE_ARG_EXT( country, b, v[9], j );			// post-change payback
	else
		WRITE_ARG_EXT( country, b, v[8], j );			// pre-change payback
}

VS( CONSMKTL0, "f2rescale" );							// rescale all m.s. legacy lags

RESULT( 1 )


EQUATION( "f2rescale" )
/*
Rescales K+S market shares (3 lags) in consumption-good sector to make sure 
they add to 1 not considering non-operating firms
*/

list < int >::iterator it2;						// iterator to operating list

v[1] = v[2] = v[3] = 0;							// accumulators

for ( it2 = EXEC_EXTS( PARENT, country, op2, begin ); 
	  it2 != EXEC_EXTS( PARENT, country, op2, end ); ++it2 )
												// consider all operating firms
	if ( DO_EXTS( PARENT, country, Ke, *it2 ) > 0 )
	{
		WRITE_ARG_EXTS( PARENT, country, f2, 0, 1, *it2 );
		WRITE_ARG_EXTS( PARENT, country, f2, 0, 2, *it2 );
		WRITE_ARG_EXTS( PARENT, country, f2, 0, 3, *it2 );
	}
	else										// zero entering firms m.s.
	{
		v[1] += DO_EXTS( PARENT, country, f2, 1, *it2 ); 
		v[2] += DO_EXTS( PARENT, country, f2, 2, *it2 );
		v[3] += DO_EXTS( PARENT, country, f2, 3, *it2 );
	}

if ( v[1] <= 0 || v[2] <= 0 || v[3] <= 0 )
	END_EQUATION( -1 );							// invalid market shares

for ( it2 = EXEC_EXTS( PARENT, country, op2, begin ); 
	  it2 != EXEC_EXTS( PARENT, country, op2, end ); ++it2 )
{												// consider all op. firms again
	v[4] = DO_EXTS( PARENT, country, f2, 1, *it2 );
	v[5] = DO_EXTS( PARENT, country, f2, 2, *it2 );
	v[6] = DO_EXTS( PARENT, country, f2, 3, *it2 );
	WRITE_ARG_EXTS( PARENT, country, f2, v[4] / v[1], 1, *it2 );
	WRITE_ARG_EXTS( PARENT, country, f2, v[5] / v[2], 2, *it2 );
	WRITE_ARG_EXTS( PARENT, country, f2, v[6] / v[3], 3, *it2 );
}

CYCLE( cur, "Firm2" )							// sync with LSD m.s. variable
	WRITES( cur, "_f2", DO_EXTS( PARENT, country, f2, 1, VS( cur, "_ID2" ) ) );

// average absolute error
RESULT( ( fabs( v[1] ) + fabs( v[2] ) + fabs( v[3] ) ) / 3 - 1 )


/*========== BRIDGES TO EXISTING VARIABLES IN K+S (COUNTRY LEVEL) ============*/

EQUATION( "Aleg" )
/*
Average productivity.
*/
RESULT( DO_EXT( country, Am, 1 ) )

EQUATION( "Cleg" )
/*
Nominal aggregated Consumption.
*/
RESULT( V_EXT( country, C ) )

EQUATION( "CrLeg" )
/*
Real aggregated Consumption.
*/
RESULT( V_EXT( country, Creal ) )

EQUATION( "DebLeg" )
/*
Government accumulated debt.
*/
RESULT( V_EXT( country, Deb ) )

EQUATION( "DefLeg" )
/*
Government deficit.
*/
RESULT( V_EXT( country, Def ) )

EQUATION( "Gleg" )
/*
Government expenditure (exogenous demand).
*/
RESULT( DO_EXT( country, G, 1 ) )

EQUATION( "GDPleg" )
/*
Gross Domestic Product (expenditure approach).
*/
RESULT( DO_EXT( country, GDP1, 1 ) )

EQUATION( "GDPnomLeg" )
/*
Gross Domestic Product in monetary terms.
*/
RESULT( V_EXT( country, GDPnom ) )

EQUATION( "IrLeg" )
/*
Real aggregated investment.
*/
RESULT( V_EXT( country, Ireal ) )

EQUATION( "Nleg" )
/*
Total Inventories.
*/
RESULT( V_EXT( country, Ntot ) )

EQUATION( "SavLeg" )
/*
Current consumers savings (unfulfilled consumption).
*/
RESULT( V_EXT( country, Sav ) )

EQUATION( "SavAccLeg" )
/*
Accumulated consumers savings (unfulfilled consumption).
Does not include current period savings (Sav).
*/
RESULT( V_EXT( country, SavAcc ) )

EQUATION( "TaxLeg" )
/*
Government tax income.
*/
RESULT( DO_EXT( country, Tax, 1 ) )

EQUATION( "cEntryLeg" )
/*
Entry investment in both sectors for the period.
*/
RESULT( V_EXT( country, cEntry ) )

EQUATION( "cExitLeg" )
/*
Exit costs in both sectors for the period.
*/
RESULT( V_EXT( country, cExit ) )

EQUATION( "dAleg" )
/*
Average productivity rate of change (bounded)
*/
RESULT( V_EXT( country, dAm ) )

EQUATION( "dGDPleg" )
/*
Gross Domestic Product growth (expenditure  approach).
*/
v[0] = DO_EXT( country, GDP1, 1 );
v[1] = DO_EXT( country, GDP1, 2 );
if ( v[0] > 0 && v[1] > 0 )
	v[0] = log( v[0] ) - log( v[1] );
else
	v[0] = 0.0;
RESULT( v[0] )

EQUATION( "dNleg" )
/*
Changes (delta) in Inventories.
*/
RESULT( V_EXT( country, dNtot ) )


/*=========== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR LEVEL) ============*/

EQUATION( "A1leg" )
/*
Average productivity of sector 1.
*/
RESULT( V_EXTS( PARENT, country, Am1 ) )

EQUATION( "Deb1leg" )
/*
Total Debt of sector 1.
*/
RESULT( V_EXTS( PARENT, country, Deb1tot ) )

EQUATION( "F1leg" )
/*
Number of operating firms in sector 1.
*/
RESULT( DO_EXTS( PARENT, country, F1, 2 ) )

EQUATION( "L1dLeg" )
/*
Desired labor demand for sector 1 (before shortages).
*/
RESULT( V_EXTS( PARENT, country, L1dTot ) )

EQUATION( "L1rdLeg" )
/*
Final R&D labor demand for sector 1.
*/
RESULT( V_EXTS( PARENT, country, L1rdTot ) )

EQUATION( "NW1leg" )
/*
Total net Worth of sector 1.
*/
RESULT( V_EXTS( PARENT, country, NW1tot ) )

EQUATION( "PPIleg" )
/*
Production Price Index.
*/
RESULT( DO_EXTS( PARENT, country, PPI, 1 ) )

EQUATION( "A2leg" )
/*
Average productivity of sector 2.
*/
RESULT( V_EXTS( PARENT, country, Am2 ) )

EQUATION( "CPIleg" )
/*
Consumption Price Index.
*/
RESULT( DO_EXTS( PARENT, country, CPI, 1 ) )

EQUATION( "Deb2leg" )
/*
Total Debt of sector 2.
*/
RESULT( V_EXTS( PARENT, country, Deb2tot ) )

EQUATION( "D2leg" )
/*
Total Demand for sector 2.
*/
RESULT( V_EXTS( PARENT, country, D2tot ) )

EQUATION( "F2leg" )
/*
Number of operating firms in sector 2.
*/
RESULT( DO_EXTS( PARENT, country, F2, 2 ) )

EQUATION( "L2d0leg" )
/*
Desired labor demand for sector 2 (before shortages).
*/
RESULT( V_EXTS( PARENT, country, L2dTot ) )

EQUATION( "NW2leg" )
/*
Total net Worth of sector 2.
*/
RESULT( V_EXTS( PARENT, country, NW2tot ) )

EQUATION( "SIrLeg" )
/*
Real total Substitution Investment.
*/
RESULT( V_EXTS( PARENT, country, SItot ) )

EQUATION( "dCPIleg" )
/*
CPI first difference (in log).
*/
RESULT( DO_EXTS( PARENT, country, dCPI, 1 ) )

EQUATION( "wLeg" )
/*
Average nominal wage.
*/
RESULT( DO_EXTS( PARENT, country, w, 2 ) )


/*========= BRIDGES TO EXISTING VARIABLES IN K+S (MACRO STATISTICS) ==========*/

EQUATION( "DebGDPleg" )
/*
Government Debt on GDP ratio.
*/
RESULT( V_EXTS( GRANDPARENT, country, DebGDP ) )

EQUATION( "DefGDPleg" )
/*
Government Deficit on GDP ratio.
*/
RESULT( V_EXTS( GRANDPARENT, country, DefGDP ) )

EQUATION( "DivTotLeg" )
/*
Total dividends paid by firms.
*/
RESULT( DO_EXTS( GRANDPARENT, country, DivTot, 1 ) )

EQUATION( "GbailLeg" )
/*
Government expenditure with bailouts (banks and consumers).
*/
RESULT( V_EXTS( GRANDPARENT, country, Gbail ) )


/*======= BRIDGES TO EXISTING VARIABLES IN K+S (SECTORAL STATISTICS) =========*/

EQUATION( "A2sdLeg" )
/*
Standard deviation of productivity in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, Am2sd ) )

EQUATION( "D1leg" )
/*
Total Demand for sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, country, D1tot ) )

EQUATION( "EIrLeg" )
/*
Real total Expansion Investment.
*/
RESULT( V_EXTS( GRANDPARENT, country, EItot ) )

EQUATION( "HH1leg" )
/*
Herfindahl-Hirschman Index for sector 1
Sum of squares of market share
*/
RESULT( V_EXTS( GRANDPARENT, country, H1 ) )

EQUATION( "HH2leg" )
/*
Herfindahl-Hirschman Index for sector 2
Sum of squares of market share
*/
RESULT( V_EXTS( GRANDPARENT, country, H2 ) )

EQUATION( "HP1leg" )
/*
Hymer-Pashigian index for sector 1
Sum of market share changes (delta)
*/
RESULT( V_EXTS( GRANDPARENT, country, dF1 ) )

EQUATION( "HP2leg" )
/*
Hymer-Pashigian index for sector 2
Sum of market share changes (delta)
*/
RESULT( V_EXTS( GRANDPARENT, country, dF2 ) )

EQUATION( "ImiLeg" )
/*
Percentage of firms that succesfully imitate in sector 1
*/
RESULT( V_EXTS( GRANDPARENT, country, ImiTot ) )

EQUATION( "InnLeg" )
/*
Percentage of firms that succesfully innovate in sector 1
*/
RESULT( V_EXTS( GRANDPARENT, country, InnTot ) )

EQUATION( "Pi1leg" )
/*
Total Profits of sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, country, Pi1tot ) )

EQUATION( "Pi2leg" )
/*
Total Profits of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, Pi2tot ) )

EQUATION( "Q1eLeg" )
/*
Total Production of sector 1 (real).
*/
RESULT( V_EXTS( GRANDPARENT, country, Q1tot ) )

EQUATION( "S1leg" )
/*
Total sales of sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, country, S1tot ) )

EQUATION( "S2leg" )
/*
Total sales of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, S2tot ) )

EQUATION( "mu2avgLeg" )
/*
Average Markup of sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, Mu2avg ) )

EQUATION( "n1entLeg" )
/*
Number of entering firms in sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, country, n1ent ) )

EQUATION( "n2entLeg" )
/*
Number of entering firms in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, n2ent ) )

EQUATION( "n1extLeg" )
/*
Number of exiting firms in sector 1.
*/
RESULT( V_EXTS( GRANDPARENT, country, n1ext ) )

EQUATION( "n2extLeg" )
/*
Number of exiting firms in sector 2.
*/
RESULT( V_EXTS( GRANDPARENT, country, n2ext ) )


/*========= BRIDGES TO EXISTING VARIABLES IN K+S (LABOR STATISTICS) ==========*/

EQUATION( "Uleg" )
/*
Unemployment rate.
*/
RESULT( DO_EXTS( GRANDPARENT, country, U, 1 ) )

EQUATION( "LDleg" )
/*
Labor aggregated Demand.
*/
RESULT( V_EXTS( GRANDPARENT, country, LD ) )


/*======== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR 1 FIRM LEVEL) ========*/

EQUATION( "_AtauLeg" )
/*
Productivity of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, B1, V( "_ID1" ) ) )

EQUATION( "_BtauLeg" )
/*
Productivity of machines produced by a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, A1, V( "_ID1" ) ) )

EQUATION( "_Deb1leg" )
/*
Stock of bank debt of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, Deb1, 1, V( "_ID1" ) ) )

EQUATION( "_BCleg" )
/*
Number of buying clients of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, nclient, 1, V( "_ID1" ) ) )

EQUATION( "_L1dLeg" )
/*
Total desired workers (production + R&D) in firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, Ld1d, V( "_ID1" ) ) )

EQUATION( "_NW1leg" )
/*
Net wealth (free cash) of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, NW1, 1, V( "_ID1" ) ) )

EQUATION( "_Pi1leg" )
/*
Profit of a firm in sector 1
*/
RESULT( DO_EXTS( GRANDPARENT, country, Pi1, V( "_ID1" ) ) )

EQUATION( "_Q1eLeg" )
/*
Size of a firm (output) in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, country, size1, 1, V( "_ID1" ) ) )

EQUATION( "_S1leg" )
/*
Sales of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, country, S1, 1, V( "_ID1" ) ) )

EQUATION( "_c1leg" )
/*
Unit cost of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, country, c1, V( "_ID1" ) ) )

EQUATION( "_p1leg" )
/*
Price of a firm in sector 1.
*/
RESULT( DO_EXTS( GRANDPARENT, country, p1, 1, V( "_ID1" ) ) )


/*======== BRIDGES TO EXISTING VARIABLES IN K+S (SECTOR 2 FIRM LEVEL) ========*/

EQUATION( "_A2leg" )
/*
Productivity of a firm in sector 2.
*/
v[0] = V( "_ID2" );
if ( DO_EXTS( GRANDPARENT, country, Ke, v[0] ) == 0 )
	v[1] = DO_EXTS( GRANDPARENT, country, A2, v[0] );
else
	v[1] = 0;
RESULT( v[1] == 0 ? NAN : v[1] )

EQUATION( "_B2leg" )
/*
Total bonus paid by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, B2, V( "_ID2" ) ) )

EQUATION( "_D2leg" )
/*
Effective demand (delivered) for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, D2, 1, V( "_ID2" ) ) )

EQUATION( "_D2eLeg" )
/*
Expected demand of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, De, 1, V( "_ID2" ) ) )

EQUATION( "_D2pLeg" )
/*
Potential demand (consumer requests) for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, D2pot, 1, V( "_ID2" ) ) )

EQUATION( "_Deb2leg" )
/*
Stock of bank debt of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, Deb2, 1, V( "_ID2" ) ) )

EQUATION( "_EIleg" )
/*
Expansion investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, EI, 1, V( "_ID2" ) ) )

EQUATION( "_EIdLeg" )
/*
Expansion investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, EId, V( "_ID2" ) ) )

EQUATION( "_KdLeg" )
/*
Desired capital of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, Kd, V( "_ID2" ) ) )

EQUATION( "_Kleg" )
/*
Capital employed by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, K, V( "_ID2" ) ) )

EQUATION( "_Nleg" )
/*
Inventories (unsold output) of firm in consumption-good sector
*/
RESULT( DO_EXTS( GRANDPARENT, country, N, 1, V( "_ID2" ) ) )

EQUATION( "_NW2leg" )
/*
Net wealth (free cash) of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, NW2, 1, V( "_ID2" ) ) )

EQUATION( "_Pi2leg" )
/*
Profits of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, Pi2, V( "_ID2" ) ) )

EQUATION( "_Q2leg" )
/*
Effective production volume for a firm in sector 2 (after financial, macro labor
& market labor constraints)
*/
RESULT( DO_EXTS( GRANDPARENT, country, Q2, 1, V( "_ID2" ) ) )

EQUATION( "_Q2dLeg" )
/*
Desired production volume for a firm in sector 2 (after financial & macro labor
constraints)
*/
RESULT( DO_EXTS( GRANDPARENT, country, Q2d, V( "_ID2" ) ) )

EQUATION( "_Q2fLeg" )
/*
Production volume before labor/financial constraint for a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, Qd, V( "_ID2" ) ) )

EQUATION( "_S2leg" )
/*
Sales of a firm in sector 2.
*/
RESULT( DO_EXTS( GRANDPARENT, country, S2, 1, V( "_ID2" ) ) )

EQUATION( "_SIdLeg" )
/*
Substitution investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, SId, V( "_ID2" ) ) )

EQUATION( "_SIleg" )
/*
Substitution investment by a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, SI, 1, V( "_ID2" ) ) )

EQUATION( "_entrant2leg" )
/*
Indicates entry in market this period (=1) or not (=0) in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, ind_ee2, V( "_ID2" ) ) )

EQUATION( "_c2eLeg" )
/*
Effective unit cost of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, c2e, V( "_ID2" ) ) )

EQUATION( "_f2leg" )
/*
Market share of a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, f2, 1, V( "_ID2" ) ) )

EQUATION( "_l2leg" )
/*
Unfilled demand for goods from a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, l2, V( "_ID2" ) ) )

EQUATION( "_p2leg" )
/*
Price of goods from a firm in sector 2
*/
RESULT( DO_EXTS( GRANDPARENT, country, p2, 1, V( "_ID2" ) ) )

EQUATION( "_supplierLeg" )
/*
Machine supplier for a firm in sector 2 during the period
If no supplier is defined yet, select a random one and update K+S
*/
j = V( "_ID2" );
i = DO_EXTS( GRANDPARENT, country, fornit, j );
if ( i < 1 || i > V_EXTS( GRANDPARENT, country, F1max ) )
{	
	i = DO_EXTS( GRANDPARENT, country, DRAW_FIRM, 1, false );
	WRITE_ARG_EXTS( GRANDPARENT, country, fornit, i, j );
	WRITE_ARG_EXTS( GRANDPARENT, country, Match, 1, j, i );
}
RESULT( i )
