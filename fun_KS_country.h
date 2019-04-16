/******************************************************************************

	COUNTRY OBJECT EQUATIONS
	------------------------

	Equations that are specific to the Country objects in the K+S LSD model 
	are coded below. Also the general country-level initialization is 
	defined below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "C" )
/*
Nominal (monetary terms) aggregated consumption
*/

i = V( "flagTax" );										// taxation rule
v[1] = V( "tr" );										// tax rate

// workers' income (wages this period and past period bonuses)
v[0] = VS( CAPMKTL0, "W1" ) + VS( CONSMKTL0, "W2" ) + VLS( CONSMKTL0, "B2", 1 );

if ( i == 1 )
	v[0] *= 1 - v[1];									// apply tax to workers

// capitalists' income (past period dividends)
v[0] += VLS( CAPMKTL0, "Div1", 1 ) + VLS( CONSMKTL0, "Div2", 1 ) + 
		VLS( FINMKTL0, "DivB", 1 );

if ( i == 2 )
	v[0] *= 1 - v[1];									// apply tax to all

// entry (equity) / exit (net cash) cost/credit incurred by the public (households)
v[0] += - VL( "cEntry", 1 ) + VL( "cExit", 1 );

// government expenditure
v[0] += V( "G" );

v[2] = MULT( "SavAcc", 1 + VS( FINMKTL0, "rD" ) );		// update savings

switch ( ( int ) V( "flagCons" ) )						// handle past savings
{
	case 0:												// ignore unfilled past demand
		break;
		
	case 1:												
		// spend all savings, deducted from entry/exit public costs
		v[0] += v[2];
		WRITE( "SavAcc", 0 );
		break;
		
	case 2:
	default:
		// slow spend of unfulfilled past consumption is necessary to avoid
		// economy overheating, so recover up to a limit of current consumption
		v[3] = v[0] * V( "Crec" );						// max recover limit
		
		if ( v[2] <= v[3] )								// fit in limit?
		{
			v[0] += v[2];								// yes: use all savings
			WRITE( "SavAcc", 0);
		}
		else
		{
			v[0] += v[3];								// no: spend the limit
			INCR( "SavAcc", - v[3] );					// update forced savings
		}
}

RESULT( v[0] )


EQUATION( "G" )
/*
Government expenditure (exogenous demand)
*/

i = V( "flagGovExp" );									// type of govt. exped.
v[1] = VS( LABMKTL0, "Gamma" );							// training coverage
v[2] = VS( LABMKTL0, "GammaCost" );						// training rel. unit cost
v[3] = VS( LABMKTL0, "wAvgEmp" );						// average wage
v[4] = VS( LABMKTL0, "Le" );							// labor available
v[5] = VS( CAPMKTL0, "L1" ) + VS( CONSMKTL0, "L2" );	// labor employed

if ( i == 0 )											// work-or-die + min
	// minimum income plus training costs
	v[0] = ( v[4] - v[5] ) * ( VS( LABMKTL0, "w0min" ) + v[3] * v[2] * v[1] );	
else
{		
	if ( i == 1 )										// growing g. expenditure
		// do fixed public spending or minimum to cover training
		v[0] = max( ( 1 + V( "gG" ) ) * CURRENT, 
					( v[4] - v[5] ) * v[3] * v[2] * v[1] );
	else												// unemployment benefit
	{
		// pay unemployment benefit plus training costs
		v[0] = ( v[4] - v[5] ) * v[3] * ( VS( FINMKTL0, "phi" ) + v[2] * v[1] );
		
		// if government has an accumulated surplus, it may spend it 
		v[6] = VL( "Deb", 1 );
		if ( i == 3 && v[6] < 0 )
		{
			v[7] = max( 0, - VL( "Def", 1 ) );			// limit to cur. superavit
			if ( - v[6] > v[7] )
			{
				v[0] += v[7];							// cap to current sup.
				INCR( "Deb", v[7] );					// discount from surplus
			}
			else
			{
				v[0] += - v[6];							// spend all surplus
				WRITE( "Deb", 0 );						// zero surplus
			}
		}
	}
}

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A" )
/*
Overall productivity
*/

// labor in production
v[1] = VS( CAPMKTL0, "L1" ) + VS( CONSMKTL0, "L2" ) - 	// total labor employed	
	   SUMS( CAPMKTL0, "_L1rd" );						// total R&D labor
v[2] = VS( CAPMKTL0, "m1" );							// worker output scale

v[0] = 0;												// productivity accum.

CYCLES( CAPMKTL0, cur, "Firm1" )						// capital-good firms
{
	v[3] = VS( cur, "_L1" ) - VS( cur, "_L1rd" );		// production workers
	v[0] += VS( cur, "_Btau" ) * v[2] * v[3] / v[1];	// firm productivity
}

CYCLES( CONSMKTL0, cur, "Firm2" )						// consumer-good firms
{
	v[3] = VS( cur, "_L2" );							// production workers
	v[0] += VS( cur, "_A2" ) * v[3] / v[1];
}

RESULT( v[0] )


EQUATION( "Cr" )
/*
Real aggregated consumption
*/
RESULT( V( "C" ) / VS( CONSMKTL0, "CPI" ) )


EQUATION( "Deb" )
/*
Accumulated government debt
*/
RESULT( CURRENT + V( "Def" ) )


EQUATION( "Def" )
/*
Government current deficit (negative if superavit)
*/

// force debt update, as it may have been already updated in 'C'
RECALC( "Deb" );										

// interest paid by central bank on bank reserves
v[1] = VS( FINMKTL0, "rRes" ) * VLS( FINMKTL0, "Depo", 1 );

RESULT( V( "G" ) + v[1] + VLS( FINMKTL0, "GbailB", 1 ) - VL( "Tax", 1 ) )


EQUATION( "GDP" )
/*
Gross domestic product (real terms)
*/
RESULT( VS( CAPMKTL0, "Q1e" ) + VS( CONSMKTL0, "Q2e" ) )


EQUATION( "Ir" )
/*
Real aggregated investment
*/
RESULT( VS( CAPMKTL0, "Q1e" ) )


EQUATION( "N" )
/*
Total inventories
*/
RESULT( SUMS( CONSMKTL0, "_N" ) )						// add firms inventories


EQUATION( "Sav" )
/*
Residual nominal consumption in period (forced savings)
*/

// unfilled demand=forced savings
v[0] = V( "C" ) - VS( CONSMKTL0, "D2" ) * VS( CONSMKTL0, "CPI" );

INCR( "SavAcc", v[0] );									// update accumulated

RESULT( V( "C" ) - VS( CONSMKTL0, "D2" ) * VS( CONSMKTL0, "CPI" ) )


EQUATION( "Tax" )
/*
Government tax income
*/

i = V( "flagTax" );										// taxation rule

v[1] = 0;												// taxable income acc.

if ( i >= 1 )											// tax workers' income?
	v[1] += VS( CAPMKTL0, "W1" ) + VS( CONSMKTL0, "W2" ) + VS( CONSMKTL0, "B2" );

if ( i >= 2 )											// tax capitalists' income?
	v[1] += VS( CAPMKTL0, "Div1" ) + VS( CONSMKTL0, "Div2" ) + VS( FINMKTL0, "DivB" );

// compute household's taxes plus firms' taxes
v[0] = v[1] * V( "tr" ) + VS( CAPMKTL0, "Tax1" ) + VS( CONSMKTL0, "Tax2" );								// apply tax to all

RESULT( v[0] )


EQUATION( "dA" )
/*
Overall productivity (log) growth rate
*/
RESULT( log( V( "A" ) ) - log( VL( "A", 1 ) ) )


EQUATION( "dGDP" )
/*
Gross domestic product (log) growth rate
*/
RESULT( log( V( "GDP" ) ) - log( VL( "GDP", 1 ) ) )


EQUATION( "dN" )
/*
Change in total inventories
*/
RESULT( V( "N" ) - VL( "N", 1 ) )


EQUATION( "entryExit" )
/*
Perform the entry and exit process in all sectors
*/

// reset entry/exit cost/credit
WRITE( "cEntry", 0 );
WRITE( "cExit", 0 );

RESULT( VS( CAPMKTL0, "entryExit1" ) + VS( CONSMKTL0, "entryExit2" ) )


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

WRITE_EXT( KScountry, fires1tot, v[1] + VS( CAPMKTL0, "quits1" ) + 
		   VS( CAPMKTL0, "retires1" ) );				// leaves in sector 1
WRITE_EXT( KScountry, fires2tot, v[2] + VS( CONSMKTL0, "quits2" ) + 
		   VS( CONSMKTL0, "retires2" ) );				// leaves in sector 2
WRITE_EXT( KScountry, hires1tot, v[3] );				// hires in sector 1
WRITE_EXT( KScountry, hires2tot, v[4] );				// hires in sector 2

// total workers
v[5] = VS( CAPMKTL0, "L1" ) + VS( CONSMKTL0, "L2" );
// labor demand in sector 1
v[6] = VS( CAPMKTL0, "L1dLeg" ) + VS( CAPMKTL0, "L1rdLeg" );

WRITE_EXT( KScountry, LS, VS( LABMKTL0,  "Le" ) );		// total labor supply
WRITE_EXT( KScountry, LD, v[5] );						// total labor demand
WRITE_EXT( KScountry, LDprod, v[5] - VS( CAPMKTL0, "L1rdLeg" ) );// demand except R&D
WRITE_EXT( KScountry, L1tot, VS( CAPMKTL0, "L1" ) );	// labor demand in sector 1
WRITE_EXT( KScountry, L2tot, VS( CONSMKTL0, "L2" ) );	// labor demand in sector 2
WRITE_EXT( KScountry, L1dTot, v[6] );					// desired labor demand sector 2
WRITE_EXT( KScountry, L2dTot, VS( CONSMKTL0, "L2dLeg" ) );// desired labor demand sector 2
WRITE_EXT( KScountry, L1ent, VS( CAPMKTL0, "L1ent" ) );	// labor entry rate in sector 1
WRITE_EXT( KScountry, L2ent, VS( CONSMKTL0, "L2ent" ) );// labor entry rate in sector 2
WRITE_EXT( KScountry, L1ext, VS( CAPMKTL0, "L1ext" ) );	// labor exit rate in sector 1
WRITE_EXT( KScountry, L2ext, VS( CONSMKTL0, "L2ext" ) );// labor exit rate in sector 2
WRITE_EXT( KScountry, L1vac, VS( CAPMKTL0, "L1vac" ) );	// labor vacan. rate in sector 1
WRITE_EXT( KScountry, L2vac, VS( CONSMKTL0, "L2vac" ) );// labor vacan. rate in sector 2
WRITE_EXT( KScountry, tenure, VS( LABMKTL0, "TeAvg" ) );// average tenure in job
WRITE_EXT( KScountry, Ushort, VS( LABMKTL0, "Us" ) );	// Short term (1 per.) unempl.
WRITE_EXT( KScountry, wSD, VS( LABMKTL0, "wLogSDEmp" ) );// Std. Dev. of log wages empl.
WRITE_EXT( KScountry, Wtot1, VS( CAPMKTL0, "W1" ) );	// total wages in sector 1
WRITE_EXT( KScountry, Wtot2, VS( CONSMKTL0, "W2" ) );	// total wages in sector 2
WRITE_EXT( KScountry, Pi2rateAvg, VS( CONSMKTL0, "Pi2rateAvg" ) );// avg profit rate sector 2
WRITE_EXT( KScountry, r, VS( FINMKTL0, "r" ) );			// interest rate (central bank)
WRITE_EXT( KScountry, rDeb, VS( FINMKTL0, "rDeb" ) );	// interest rate (bank debt)
WRITE_EXT( KScountry, rRes, VS( FINMKTL0, "rRes" ) );	// interest rate (bank reserves)
WRITE_EXT( KScountry, phi, VS( FINMKTL0, "phi" ) );		// unemployment benefit rate
WRITE_EXT( KScountry, GbailB, VLS( FINMKTL0, "GbailB", 1 ) );// banks bailout in t-1
WRITE_ARG_EXT( KScountry, w, VS( LABMKTL0, "wAvgEmp" ), 1 );// average wage for employed
WRITE_ARG_EXT( KScountry, Em2, VS( CONSMKTL0, "Eavg" ), 1 );// average competitiveness

// inject firm level data

v[7] = VS( CAPMKTL0, "w1avg" );							// average wage in sector 1
CYCLES( CAPMKTL0, cur, "Firm1" )						// sector 1 firms
{
	i = VS( cur, "_ID1" );								// firm ID
	WRITE_ARG_EXT( KScountry, w1, v[7], i );			// average wage
	WRITE_ARG_EXT( KScountry, W1, VS( cur, "_W1leg" ), i );// total firm wages
}

VS( CONSMKTL0, "f2avg" );								// make sure m.s. are rescaled

v[8] = VS( CONSMKTL0, "b" );							// pre-change payback
v[9] = VS( CONSMKTL0, "bChg" );							// post-change payback
CYCLES( CONSMKTL0, cur, "Firm2" )						// sector 2 firms
{
	j = VS( cur, "_ID2" );								// firm ID
	WRITE_ARG_EXT( KScountry, A2p, VS( cur, "_A2e" ), j );// avg. firm prod.
	WRITE_ARG_EXT( KScountry, E2, VS( cur, "_E" ), 1, j );// firm competitiveness
	WRITE_ARG_EXT( KScountry, Ld2, VS( cur, "_L2" ), 1, j );// firm eff. labor
	WRITE_ARG_EXT( KScountry, Q2, VS( cur, "_Q2eLeg" ), 1, j );// firm eff. prod.
	WRITE_ARG_EXT( KScountry, f2, VS( cur, "_f2" ), 1, j );// firm market share
	WRITE_ARG_EXT( KScountry, s2, VS( cur, "_s2avg" ), j );// avg. firm comp. skills
	WRITE_ARG_EXT( KScountry, w2, VS( cur, "_w2avg" ), j );// firm avg. wage
	WRITE_ARG_EXT( KScountry, W2, VS( cur, "_W2" ), j ); // total firm wages
	
	if ( VS( cur, "_postChg" ) )
		WRITE_ARG_EXT( KScountry, b, v[9], j );			// post-change payback
	else
		WRITE_ARG_EXT( KScountry, b, v[8], j );			// pre-change payback
}

VS( CONSMKTL0, "f2rescale" );							// rescale all m.s. legacy lags

RESULT( 1 )


EQUATION( "regChg" )
/*
Produces a labor market regime change at the time step defined in TregChg
If TregChg is zero, there is no regime change
Changed parameters:
	Global:
		flagSearchMode -> flagSearchModeChg
		flagIndexMinWage -> flagIndexMinWageChg
		flagHireSeq -> flagHireSeqChg
		flagHireOrder1 -> flagHireOrder1Chg
		flagFireOrder1 -> flagFireOrder1Chg
		tr -> trChg
		phiT -> phiTchg
		Lambda -> LambdaChg
		muRes -> muResChg
		tauB -> tauBchg
		rT -> rTchg
		Ts -> TsChg
		omega -> omegaPosChg
		e0 -> e0Chg
	Firm-specific:
		flagHireOrder2 -> flagHireOrder2Chg
		flagFireOrder2 -> flagFireOrder2Chg
		flagFireRule -> flagFireRuleChg
		flagWageOffer -> flagWageOfferChg
		flagIndexWage -> flagIndexWageChg
*/

if ( t == ( int ) V( "TregChg" ) )				// in time, replace parameters
{
	WRITE( "flagSearchMode", V( "flagSearchModeChg" ) );
	WRITE( "flagIndexMinWage", V( "flagIndexMinWageChg" ) );
	WRITE( "flagHireSeq", V( "flagHireSeqChg" ) );
	WRITE( "flagHireOrder1", V( "flagHireOrder1Chg" ) );
	WRITE( "flagFireOrder1", V( "flagFireOrder1Chg" ) );
	WRITE( "tr", V( "trChg" ) );
	WRITES( FINMKTL0, "phiT", VS( FINMKTL0, "phiTchg" ) );
	WRITES( FINMKTL0, "Lambda", VS( FINMKTL0, "LambdaChg" ) );
	WRITES( FINMKTL0, "muRes", VS( FINMKTL0, "muResChg" ) );
	WRITES( FINMKTL0, "tauB", VS( FINMKTL0, "tauBchg" ) );
	WRITES( FINMKTL0, "rT", VS( FINMKTL0, "rTchg" ) );
	WRITES( LABMKTL0, "Ts", VS( LABMKTL0, "TsChg" ) );
	WRITES( LABMKTL0, "omega", VS( LABMKTL0, "omegaPosChg" ) );
	WRITES( CONSMKTL0, "e0", VS( CONSMKTL0, "e0Chg" ) );
	
	WRITE_EXT( KScountry, tr, V( "trChg" ) );
	WRITE_EXT( KScountry, Lambda, VS( FINMKTL0, "LambdaChg" ) );
	WRITE_EXT( KScountry, tauB, VS( FINMKTL0, "tauBchg" ) );
	WRITE_EXT( KScountry, e0, VS( CONSMKTL0, "e0Chg" ) );

	if ( ( int ) V( "flagAllFirmsChg" ) == 1 )
	{
		WRITE( "flagHireOrder2", V( "flagHireOrder2Chg" ) );
		WRITE( "flagFireOrder2", V( "flagFireOrder2Chg" ) );
		WRITE( "flagFireRule", V( "flagFireRuleChg" ) );
		WRITE( "flagWageOffer", V( "flagWageOfferChg" ) );
		WRITE( "flagIndexWage", V( "flagIndexWageChg" ) );
	}
	
	LOG( "\n ========================\n  Regime changed (t=%d)\n ========================", t );
	PARAMETER;									// no more evaluate this eq.
	v[0] = 1;
}
else
	v[0] = 0;									// no change

RESULT( v[0] )


/*========================= INITIALIZATION EQUATIONS =========================*/

EQUATION( "initCountry" )
/*
Create the K+S country object and attach it to the LSD
object containing this variable (that is run only once).
*/

PARAMETER;										// execute only once per country

// pointers to speed-up the access to individual market containers
cur1 = SEARCH( "CapitalMkt" );
cur2 = SEARCH( "ConsumerMkt" );
cur3 = SEARCH( "FinancialMkt" );
cur4 = SEARCH( "LaborMkt" );

// ensure that values requiring exact multiples are ok
i = round( VS( cur2, "m2" ) );
j = round( VS( cur2, "K0" ) );
if ( j % i != 0 )								// K0 has to be multiple of dim
{
	LOG( "\n Warning: K0 has to be a multiple of m, adjusting K0!" );
	j -= j % i;									// adjust downward
}
WRITES( cur2, "m2", i );
WRITES( cur2, "K0", j );

// round and bound object numbers to integer positive values
WRITES( cur1, "F10", max( 1, ceil( VS( cur1, "F10" ) ) ) );
WRITES( cur1, "F1max", max( 1, ceil( VS( cur1, "F1max" ) ) ) );
WRITES( cur1, "F1min", max( 1, ceil( VS( cur1, "F1min" ) ) ) );
WRITES( cur2, "F20", max( 1, ceil( VS( cur2, "F20" ) ) ) );
WRITES( cur2, "F2max", max( 1, ceil( VS( cur2, "F2max" ) ) ) );
WRITES( cur2, "F2min", max( 1, ceil( VS( cur2, "F2min" ) ) ) );
WRITES( cur3, "B", max( 1, ceil( VS( cur3, "B" ) ) ) );
WRITES( cur4, "LS0", max( 1, ceil( VS( cur4, "LS0" ) ) ) );

// ensure initial number of firms is consistent
i = min( max( VS( cur1, "F10" ), VS( cur1, "F1min" ) ), VS( cur1, "F1max" ) );
j = min( max( VS( cur2, "F20" ), VS( cur2, "F2min" ) ), VS( cur2, "F2max" ) );

// required by the legacy K+S initialization code
if ( j % i != 0 )								// F2 has to be a multiple of F1
{
	LOG( "\n Warning: F20 has to be a multiple of F10, adjusting F20!" );
	j -= j % i;									// adjust downward
	j = max( j, i );							// no lower than F10
}

WRITES( cur1, "F10", i );
WRITES( cur2, "F20", j );
WRITELS( cur1, "F1", i, -1 );
WRITELS( cur2, "F2", j, -1 );
WRITELS( cur1, "F1leg", i, -1 );
WRITELS( cur2, "F2leg", j, -1 );

k = COUNTS( cur1, "Firm1" );

if( i == 0 )
	WRITES( cur1, "F1max", k );
else
	if ( i != k )
	{
		LOG( "\n Warning: Firm1 object number being updated!");
		h = 0;
		if( i > k )
			ADDNOBJLS( cur1, "Firm1", i - k, 0 );
		else
			CYCLE_SAFES( cur1, cur, "Firm1" )
				if ( ++h > i )
					DELETE( cur );
	}
	
k = COUNTS( cur2, "Firm2" );

if( j == 0 )
	WRITES( cur2, "F2max", k );
else
	if ( j != k )
	{
		LOG( "\n Warning: Firm2 object number being updated!");
		h = 0;
		if( j > k )
			ADDNOBJLS( cur2, "Firm2", j - k, 0 );
		else
			CYCLE_SAFES( cur2, cur, "Firm2" )
				if ( ++h > j )
					DELETE( cur );
	}

i = VS( cur3, "B" );
k = COUNTS( cur3, "Bank" );

if ( i != k )
{
	LOG( "\n Warning: Bank object number being updated!");
	h = 0;
	if( i > k )
		ADDNOBJLS( cur3, "Bank", i - k, 0 );
	else
		CYCLE_SAFES( cur3, cur, "Bank" )
			if ( ++h > i )
				DELETE( cur );
}

WRITES( cur4, "Lscale", 1 );					// assume no labor scaling needed
i = VS( cur4, "LS0" );
k = COUNTS( cur4, "Worker" );

if ( i < 1 )									// set number from existing objects
	WRITES( cur4, "LS0", k );
else
	if ( i != k )								// is scaling needed?
	{
		LOG( "\n Warning: Labor being scaled!" );
		if( i % k != 0 ) 						// scale has to be integer
		{
			LOG( " (LS0 adjusted downwards)" );
			i -= i % k;							// adjust
			WRITES( cur4, "LS0", i );			// and update
		}
		
		WRITES( cur4, "Lscale", i / k );		// set scaling
	}

// prepare data required to set initial conditions
double Deb10ratio = VS( cur1, "Deb10ratio" );	// bank debt ratio in sector 1
double F10 = VS( cur1, "F10" );					// initial firms in sector 1
double F1max = VS( cur1, "F1max" );				// max firms in sector 1
double NW10 = VS( cur1, "NW10" );				// average initial capital
double mu1 = VS( cur1, "mu1" );					// mark-up in sector 1
double Deb20ratio = VS( cur2, "Deb20ratio" );	// bank debt ratio in sector 2
double F20 = VS( cur2, "F20" );					// initial firms in sector 2
double F2max = VS( cur2, "F2max" );				// max firms in sector 2
double K0 = VS( cur2, "K0" );					// initial capital in sector 2
double NW20 = VS( cur2, "NW20" );				// average initial capital
double Phi1 = VS( cur2, "Phi1" );				// lower support for capital share
double Phi2 = VS( cur2, "Phi2" );				// upper support for capital share
double b0 = VS( cur2, "b" );					// pre-change payback
double iota = VS( cur2, "iota" );				// desired inventories factor
double u = VS( cur2, "u" );						// desired capital utilization
double m1 = VS( cur1, "m1" );					// machine output per period
double m2 = VS( cur2, "m2" );					// machine output per period
double mu20 = VS( cur2, "mu20" );				// initial mark-up in sector 2
double sigma = VS( cur2, "sigma" );				// public vintage skills
double tauT = VS( cur2, "tauT" );				// tenure learning rate
double B = VS( cur3, "B" );						// number of banks
double NWb0 = VS( cur3, "NWb0" );				// initial banks capital
double alphaB = VS( cur3, "alphaB" );			// bank size distrib. parameter
double phiT = VS( cur3, "phiT" );				// unemployed benefit wage rate
double tauB = VS( cur3, "tauB" );				// capital adequacy rate
double Tc = VS( cur4, "Tc" );					// work-contract term
double Tr = VS( cur4, "Tr" );					// work-life duration

double F10share = F10 / ( F10 + F20 );			// sectoral credit allocation
double p10 = ( 1 + mu1 ) / m1;					// initial price sector 1
double f10 = 1 / F10;							// initial market share sector 1
double f20 = 1 / F20;							// initial market share sector 2
double p20 = 1 + mu20;							// initial price sector 2
double RD0 = V( "nu" ) * p10 * F20 / F10;		// initial R&D
double D20 = ( ( V( "flagTax" ) ? 1 - V( "tr" ) : 1 ) * VS( cur4, "LS0" ) +
			   VS( cur2, "d2" ) * F20 * mu20 * K0 / 2 +
			   VS( cur1, "d1" ) * F10 * mu1 * F20 * K0 / ( 2 * m2 ) ) / F20;
												// initial demand per sector 2 firm
double N0 = iota * D20;							// initial inventories per firm
double G0 = V( "gG" ) * VS( cur4, "LS0" );		// initial public spending
double sV0 = 1, tauT0 = 0;						// initial vintage/tenure skills

switch ( ( int ) V( "flagWorkerLBU" ) )			// worker-level learning mode
{
	case 0:										// no learning
	default:
		break;
	case 1:										// vintage learning by using
		sV0 = sigma;
		break;
	case 2:										// tenure learning by doing
		tauT0 = tauT;
		break;
	case 3:										// vintage & tenure learning
		sV0 = sigma;
		tauT0 = tauT;
}

double sTavg0 = pow( 1 + tauT0, ( 1 + Tr ) / 2 - 1 );// avg. tenure skills @ t=0
int nPreChg0 = F20;

// initialize lagged variables depending on parameters
WRITEL( "G", G0, -1 );
WRITELS( cur1, "PPI", p10, -1 );				// producer price index
WRITELS( cur1, "PPIleg", p10, -1 );
WRITELS( cur1, "s1avg", sV0, -1 );
WRITELS( cur2, "CPI", p20, -1 );				// consumer price index
WRITELS( cur2, "CPIleg", p20, -1 );
WRITELS( cur3, "phi", phiT, -1 );
WRITELS( cur4, "sAvg", sV0, -1 );
WRITELS( cur4, "sTavg", sTavg0, -1 );

WRITES( cur2, "f2critChg", 0 );					// critical threshold not met
if ( V( "TregChg" ) == 0 )						// only if change at t=0
{
	nPreChg0 *= 1 - VS( cur2, "f2trdChg" );		// number of pre-change firms
	WRITES( cur2, "f2critChg", 1 );				// flag critical threshold met
}

// create the new K+S country inside current object
ADDEXT_INIT( KScountry, max_step, F2max, F1max, B );

// pointers to speed-up the access to individual containers
WRITE_EXT( KScountry, capMkt, cur1 );
WRITE_EXT( KScountry, consMkt, cur2 );
WRITE_EXT( KScountry, finMkt, cur3 );
WRITE_EXT( KScountry, labMkt, cur4 );
WRITE_EXT( KScountry, macroStat, SEARCH( "Macro" ) );
WRITE_EXT( KScountry, sectorStat, SEARCH( "Sector" ) );
WRITE_EXT( KScountry, laborStat, SEARCH( "Labor" ) );

// initialize firm search vectors
EXEC_EXT( KScountry, firms2ptr, reserve, ( int ) F2max );	// sector 2 firm objects
EXEC_EXT( KScountry, banksPtr, reserve, ( int ) B + 1 );	// bank objects

// initialize banking related vectors for each sector
EXEC_EXT( KScountry, BadDeb, assign, ( int ) B + 1, 0 );// bank bad debt
EXEC_EXT( KScountry, TCfree1, assign, ( int ) B + 1, -1 );// bank free credit
EXEC_EXT( KScountry, TCfree2, assign, ( int ) B + 1, -1 );// assume unlim. credit
EXEC_EXT( KScountry, qc1, assign, ( int ) F1max + 1, 1 );// firms credit class
EXEC_EXT( KScountry, qc2, assign, ( int ) F2max + 1, 1 );// assume best class
EXEC_EXT( KScountry, bank1, assign, ( int ) F1max + 1, 0 );// bank-firm association
EXEC_EXT( KScountry, bank2, assign, ( int ) F2max + 1, 0 );

// initialize credit limit if applicable
if ( V( "flagCreditRule" ) == 1 )
{
	fill( EXEC_EXT( KScountry, TCfree1, begin ) + 1, 
		  EXEC_EXT( KScountry, TCfree1, end ), 
		  F10share * ( NWb0 / tauB ) / B );
	fill( EXEC_EXT( KScountry, TCfree2, begin ) + 1, 
		  EXEC_EXT( KScountry, TCfree2, end ), 
		  ( 1 - F10share ) * ( NWb0 / tauB ) / B );
}

// set LSD objects special initial values and legacy lagged values

k = 1;
i = 0;											// bank clients accumulator

// draw banks expected number of clients
CYCLES( cur3, cur, "Bank" )
{
	i += j = pareto( 1, alphaB );				// draw the number of clients
	WRITES( cur, "_fd", j );
	WRITES( cur, "_IDb", k );					// set bank ID			
	WRITE_1A_COUNTRYS( p, banksPtr, k, cur );	// save band object pointer
	
	// remove empty client instances
	cur5 = SEARCHS( cur, "Client1" );
	cur6 = SEARCHS( cur, "Client2" );
	DELETE( cur5 );
	DELETE( cur6 );
	
	++k;
}

// set banks desired market shares
CYCLES( cur3, cur, "Bank" )
	WRITES( cur, "_fd", VS( cur, "_fd" ) / i );	// desired market share

k = V( "lastID1" ) + 1;
CYCLES( cur1, cur, "Firm1" )
{
	ADDHOOKS( cur, FIRM1HK );					// add object hooks

	v[7] = RND * NW10;							// net wealth
	
	WRITES( cur, "_ID1", k );
	WRITELS( cur, "_f1", f10, -1 );
	WRITELS( cur, "_BC", 1, t - 1 );			// prevent early exit
	WRITES( cur, "_RD", RD0 );					// initial R&D expenditure
	WRITELS( cur, "_NW1", v[7], -1 );
	WRITELS( cur, "_Deb1", v[7] * Deb10ratio, -1 );
	INCR( "cEntry", v[7] * ( 1 - Deb10ratio ) );

	// select associated bank
	h = VS( cur3, "pickBank" );					// draw bank
	cur5 = V_1A_COUNTRYS( p, banksPtr, h ); 	// bank object
	WRITES( cur, "_bank1", h );
	WRITE_HOOKS( cur, BANK, cur5 );
	WRITE_1A_COUNTRY( bank1, k, h );

	cur5 = ADDOBJS( cur5, "Client1" );			// add to bank client list
	ADDHOOKS( cur5, CLIENTBHK );
	WRITES( cur5, "_IDc1", k );					// update object
	WRITE_HOOKS( cur5, FIRM2, cur );			// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur5 );			// pointer to bank client list
		
	// remove empty client instance
	cur6 = SEARCHS( cur, "Client" );
	DELETE( cur6 );
	
	++k;
}

WRITES( cur1, "lastID1", k - 1 );				// save last assigned ID

k = V( "lastID2" ) + 1;
CYCLES( cur2, cur, "Firm2" )
{	
	ADDHOOKS( cur, FIRM2HK );					// add object hooks
	ADDEXTS( cur, extFirm2 );					// allocate extended data
	
	// initial number of machines and net wealth
	v[6] = Phi1 + RND * ( Phi2 - Phi1 );		// firm random multiple on avg
	j = floor( max( v[6] * K0 / m2, 1 ) );		// number of machines	
	v[7] = max( u * j * m2 * ( 1 + iota ), v[6] * NW20 );// net wealth
	v[8] = v[7] + p10 * j + p20 * N0;			// total initial expenses
 
	WRITES( cur, "_ID2", k );
	WRITELS( cur, "_f2", f20, -1 );
	WRITELS( cur, "_f2", f20, -2 );
	WRITES( cur, "_life2cycle", 2 );			// incumbent firm
	WRITELS( cur, "_mu2", mu20, -1 );
	WRITELS( cur, "_p2", p20, -1 );
	WRITELS( cur, "_K", j * m2, -1 );
	WRITELS( cur, "_N", N0, -1 );
	WRITELS( cur, "_s2avg", sV0, -1 );
	WRITELS( cur, "_NW2", v[7], -1 );
	WRITELS( cur, "_Deb2", v[8] * Deb20ratio, -1 );
	WRITE_ARG_EXT( KScountry, b, b0, k );		// pre-change payback
	INCR( "cEntry", v[8] * ( 1 - Deb20ratio ) );
	
	WRITELS( cur, "_f2leg", f20, -1 );
	WRITELS( cur, "_p2leg", p20, -1 );
	WRITELS( cur, "_Nleg", N0, -1 );
	
	// set past demand perceived to form expectations
	for ( i = 1; i <= 4; ++i )
	{
		WRITELS( cur, "_D2", D20, - i );
		WRITELS( cur, "_D2p", D20, - i );
	}

	if ( k <= nPreChg0 )
		WRITES( cur, "_postChg", 0 );			// pre change type firm
	else
		WRITES( cur, "_postChg", 1 );			// post change type firm
	
	// select associated bank
	h = VS( cur3, "pickBank" );					// draw bank
	cur5 = V_1A_COUNTRYS( p, banksPtr, h ); 	// bank object
	WRITES( cur, "_bank2", h );
	WRITE_HOOKS( cur, BANK, cur5 );
	WRITE_1A_COUNTRY( bank2, k, h );
	
	cur5 = ADDOBJS( cur5, "Client2" );			// add to bank client list
	ADDHOOKS( cur5, CLIENTBHK );
	WRITES( cur5, "_IDc2", k );					// update object
	WRITE_HOOKS( cur5, FIRM2, cur );			// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur5 );			// pointer to bank client list
		
	// draw current machine supplier
	cur6 = RNDDRAW_FAIRS( cur1, "Firm1" );		// draw a supplier
	cur7 = ADDOBJS( cur6, "Client" );			// add to supplier client list
	ADDHOOKS( cur7, CLIENTHK );
	WRITES( cur7, "_IDc", k );					// update object
	WRITES( cur7, "_tSel", 1 );
	WRITE_HOOKS( cur7, FIRM2, cur );			// pointer back to client
	
	cur8 = SEARCHS( cur, "Brochure" );			// add to firm brochure list
	ADDHOOKS( cur8, BROCHHK );
	WRITES( cur8, "_IDs", VS( cur6, "_ID1" ) );	// update object
	WRITE_HOOKS( cur8, FIRM1, cur6 );			// pointer to supplier
	WRITE_HOOKS( cur8, CLIENT, cur7 );			// pointer to supplier client list
	WRITE_HOOKS( cur7, BROCH, cur8 );			// pointer to client brochure list
	WRITE_HOOKS( cur, SUPPLIER, cur8 );			// pointer to current supplier
	
	// set first machine vintage
	cur9 = SEARCHS( cur, "Vintage" );
	WRITES( cur9, "_tVint", 1 );				// build time
	WRITES( cur9, "_nVint", j );				// number of machines
	
	++k;
}

WRITES( cur2, "lastID2", k - 1 );				// save last assigned ID

k = 1;
CYCLES( cur4, cur, "Worker" )
{
	
	v[8] = uniform_int( 1, Tr );				// draw worker age in [1, Tr]
	v[9] = pow( 1 + tauT0, v[8] - 1 );			// worker tenure skills at t = 0
	
	WRITES( cur, "_ID", k );
	WRITES( cur, "_age", v[8] );
	WRITES( cur, "_wRes", phiT );				// reservation wage
	WRITES( cur, "_Tc", Tc );
	WRITELS( cur, "_sV", sV0, -1 );
	WRITELS( cur, "_sT", v[9], -1 );
	WRITELS( cur, "_s", sV0 * v[9] / sTavg0, -1 );// compound skills
	
	ADDEXTS( cur, extWorker );					// add extended data
	
	++k;
}

// set K+S country flags
WRITE_EXT( KScountry, flagTax, V( "flagTax" ) );
WRITE_EXT( KScountry, flagGovExp, V( "flagGovExp" ) );
WRITE_EXT( KScountry, flagCons, V( "flagCons" ) );
WRITE_EXT( KScountry, flagExpect, V( "flagExpect" ) );
WRITE_EXT( KScountry, flagAddWorkers, V( "flagAddWorkers" ) );
WRITE_EXT( KScountry, flagScrap, V( "flagScrap" ) );
WRITE_EXT( KScountry, flagHeterWage, V( "flagHeterWage" ) );
WRITE_EXT( KScountry, flagMachDeliv, V( "flagMachDeliv" ) );

// set K+S country parameters
WRITE_EXT( KScountry, Tmax, max_step );
WRITE_EXT( KScountry, Gamma, V( "Gamma" ) );
WRITE_EXT( KScountry, GammaCost, V( "GammaCost" ) );
WRITE_EXT( KScountry, Lambda, V( "Lambda" ) );
WRITE_EXT( KScountry, LambdaMin, V( "LambdaMin" ) );
WRITE_EXT( KScountry, Phi1, V( "Phi1" ) );
WRITE_EXT( KScountry, Phi2, V( "Phi2" ) );
WRITE_EXT( KScountry, Phi3, V( "Phi3" ) );
WRITE_EXT( KScountry, Phi4, V( "Phi4" ) );
WRITE_EXT( KScountry, alpha1, V( "alpha1" ) );
WRITE_EXT( KScountry, alpha2, V( "alpha2" ) );
WRITE_EXT( KScountry, beta1, V( "beta1" ) );
WRITE_EXT( KScountry, beta2, V( "beta2" ) );
WRITE_EXT( KScountry, delta, V( "delta" ) );
WRITE_EXT( KScountry, eta, V( "eta" ) );
WRITE_EXT( KScountry, phi, V( "phiT" ) );
WRITE_EXT( KScountry, gamma, V( "gamma" ) );
WRITE_EXT( KScountry, iota, V( "iota" ) );
WRITE_EXT( KScountry, mu1, V( "mu1" ) );
WRITE_EXT( KScountry, mu20, V( "mu20" ) );
WRITE_EXT( KScountry, nu, V( "nu" ) );
WRITE_EXT( KScountry, omicron, V( "omicron" ) );
WRITE_EXT( KScountry, omega1, V( "omega1" ) );
WRITE_EXT( KScountry, omega2, V( "omega2" ) );
WRITE_EXT( KScountry, psi1, V( "psi1" ) );
WRITE_EXT( KScountry, psi2, V( "psi2" ) );
WRITE_EXT( KScountry, psi3, V( "psi3" ) );
WRITE_EXT( KScountry, tauB, V( "tauB" ) );
WRITE_EXT( KScountry, xi, V( "xi" ) );
WRITE_EXT( KScountry, upsilon, V( "upsilon" ) );
WRITE_EXT( KScountry, zeta1, V( "zeta1" ) );
WRITE_EXT( KScountry, zeta2, V( "zeta2" ) );
WRITE_EXT( KScountry, Crec, V( "Crec" ) );
WRITE_EXT( KScountry, Deb10ratio, V( "Deb10ratio" ) );
WRITE_EXT( KScountry, Deb20ratio, V( "Deb20ratio" ) );
WRITE_EXT( KScountry, F10, V( "F10" ) );
WRITE_EXT( KScountry, F20, V( "F20" ) );
WRITE_EXT( KScountry, F1min, V( "F1min" ) );
WRITE_EXT( KScountry, F2min, V( "F2min" ) );
WRITE_EXT( KScountry, Fstick, V( "Fstick" ) );
WRITE_EXT( KScountry, K0, V( "K0" ) );
WRITE_EXT( KScountry, LD1max, V( "LD1max" ) );
WRITE_EXT( KScountry, LS0, V( "LS0" ) );
WRITE_EXT( KScountry, NW10, V( "NW10" ) );
WRITE_EXT( KScountry, NW20, V( "NW20" ) );
WRITE_EXT( KScountry, NWb0, V( "NWb0" ) );
WRITE_EXT( KScountry, Sav0, V( "Sav0" ) );
WRITE_EXT( KScountry, d1, V( "d1" ) );
WRITE_EXT( KScountry, d2, V( "d2" ) );
WRITE_EXT( KScountry, dB, V( "dB" ) );
WRITE_EXT( KScountry, e0, V( "e0" ) );
WRITE_EXT( KScountry, e1, V( "e1" ) );
WRITE_EXT( KScountry, e2, V( "e2" ) );
WRITE_EXT( KScountry, e3, V( "e3" ) );
WRITE_EXT( KScountry, e4, V( "e4" ) );
WRITE_EXT( KScountry, e5, V( "e5" ) );
WRITE_EXT( KScountry, e6, V( "e6" ) );
WRITE_EXT( KScountry, e7, V( "e7" ) );
WRITE_EXT( KScountry, e8, V( "e8" ) );
WRITE_EXT( KScountry, gG, V( "gG" ) );
WRITE_EXT( KScountry, f2min, V( "f2min" ) );
WRITE_EXT( KScountry, kB, V( "kB" ) );
WRITE_EXT( KScountry, kTrig, V( "kappaMin" ) );
WRITE_EXT( KScountry, kTrigTop, V( "kappaMax" ) );
WRITE_EXT( KScountry, m1, V( "m1" ) );
WRITE_EXT( KScountry, m2, V( "m2" ) );
WRITE_EXT( KScountry, mLim, V( "mLim" ) );
WRITE_EXT( KScountry, n1, V( "n1" ) );
WRITE_EXT( KScountry, n2, V( "n2" ) );
WRITE_EXT( KScountry, r, V( "rT" ) );
WRITE_EXT( KScountry, rD, V( "rD" ) );
WRITE_EXT( KScountry, tr, V( "tr" ) );
WRITE_EXT( KScountry, u, V( "u" ) );
WRITE_EXT( KScountry, w0min, V( "w0min" ) );
WRITE_EXT( KScountry, psi6, V( "psi6" ) );
WRITE_EXT( KScountry, x1inf, V( "x1inf" ) );
WRITE_EXT( KScountry, x1sup, V( "x1sup" ) );
WRITE_EXT( KScountry, x2inf, V( "x2inf" ) );
WRITE_EXT( KScountry, x2sup, V( "x2sup" ) );
WRITE_EXT( KScountry, x5, V( "x5" ) );
WRITE_EXT( KScountry, short1max, V( "short1max" ) );

// initialize derived variables and seed random number generator
DO_EXT( KScountry, INITIALIZE );

// set banks initial assets according to existing loans to firms
CYCLES( cur3, cur, "Bank" )
{
	h = VS( cur, "_IDb" );						// bank ID
	v[10] = VS( cur, "_fd" );					// desired market share
	v[11] = v[12] = 0;							// loans and deposits accumulator
	
	k = 1;
	CYCLES( cur1, cur5, "Firm1" )
	{
		if ( VS( cur5, "_bank1" ) == h )		// just this bank clients
		{
			v[11] += DO_EXT( KScountry, Deb1, 1, k );// firm debt
			v[12] += DO_EXT( KScountry, NW1, 1, k );// firm net worth
		}
		++k;
	}

	k = 1;
	CYCLES( cur2, cur5, "Firm2" )
	{
		if ( VS( cur5, "_bank2" ) == h )		// just this bank clients
		{
			v[11] += DO_EXT( KScountry, Deb2, 1, k );// firm debt
			v[12] += DO_EXT( KScountry, NW2, 1, k );// firm net worth
		}
		++k;
	}

	WRITELS( cur, "_Loans",  v[11], -1 );		// bank loans
	WRITELS( cur, "_Depo",  v[12], -1 );		// bank deposits
	WRITELS( cur, "_BadDeb",  0, -1 );			// no bad debt
	WRITELS( cur, "_Bda",  0, -1 );				// no fragility
	WRITELS( cur, "_NWb", v[10] * NWb0 + tauB * v[11], -1 );// bank capital
}

// update the firm ID to pointer map table
VS( cur2, "updFirms2ptr" );

// initialize the table of vintages productivities and skills
h = V( "flagWorkerLBU" );						// learning mode
if ( h == 0 || h == 2 )							// no learning by using
	v[13] = 1;									// start with maximum skills
else
	v[13] = sigma;

for ( i = 0; i < max_step; ++i )
	for ( j = 0; j < F1max; ++j )
	{
		WRITE_2S_COUNTRY( vintProd, i, j, sVp, v[13] );
		WRITE_2S_COUNTRY( vintProd, i, j, sVavg, v[13] );
	}

RESULT( 1 )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "SavAcc", "" )
/*
Accumulated nominal consumption from previous periods (forced savings)
Updated in 'C', 'Sav'
*/

EQUATION_DUMMY( "cEntry", "" )
/*
Entry costs (from equity) in current period in both sectors
Updated in 'initCountry', 'entryExit1', 'entryExit2'
*/

EQUATION_DUMMY( "cExit", "" )
/*
Exit credits (from net cash) in current period in both sectors
Updated in 'entryExit1', 'entryExit2'
*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
