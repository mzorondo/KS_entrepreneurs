/******************************************************************************

	COUNTRY OBJECT EQUATIONS
	------------------------

	Equations that are specific to the Country objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

/*============================ SUPPORT EQUATIONS =============================*/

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
	WRITE_ARG_EXT( KScountry, W1, VS( cur, "_W1" ), i );// total firm wages
}

VS( CONSMKTL0, "f2avg" );								// make sure m.s. are rescaled

v[8] = VS( CONSMKTL0, "b" );							// pre-change payback
v[9] = VS( CONSMKTL0, "bChg" );							// post-change payback
CYCLES( CONSMKTL0, cur, "Firm2" )						// sector 2 firms
{
	j = VS( cur, "_ID2" );								// firm ID
	WRITE_ARG_EXT( KScountry, A2p, VS( cur, "_A2e" ), j );// avg. firm prod.
	WRITE_ARG_EXT( KScountry, E2, VS( cur, "_E" ), 1, j );// firm competitiveness
	WRITE_ARG_EXT( KScountry, L2d, VS( cur, "_L2" ), 1, j );// firm eff. labor
	WRITE_ARG_EXT( KScountry, Q2, VS( cur, "_Q2eLeg" ), 1, j );// firm eff. prod.
	WRITE_ARG_EXT( KScountry, f2, VS( cur, "_f2e" ), 1, j );// firm market share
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


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
