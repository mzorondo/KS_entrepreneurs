/******************************************************************************

	COUNTRY OBJECT EQUATIONS
	------------------------

	Equations that are specific to the Country objects in the K+S LSD model 
	are coded below.
 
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
