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

if ( V( "flagFeedLaborMkt" ) == 0 )						// no feed back?
	END_EQUATION( 0 );
	
// first make sure labor market is closed for the period
VS( LABMKTL0, "retires" );								// process retirements
VS( LABMKTL0, "quits" );								// process quits
v[1] = VS( CAPMKTL0, "fires1" );						// process firing sector 1
v[2] = VS( CONSMKTL0, "fires2" );						// process firing sector 2
v[3] = VS( CAPMKTL0, "hires1" );						// process hiring sector 1
v[4] = VS( CONSMKTL0, "hires2" );						// process hiring sector 2

WRITE_COUNTRY( fires1tot, v[1] + VS( CAPMKTL0, "quits1" ) + 
						  VS( CAPMKTL0, "retires1" ) );	// leaves in sector 1
WRITE_COUNTRY( fires2tot, v[2] + VS( CONSMKTL0, "quits2" ) + 
						  VS( CONSMKTL0, "retires2" ) );// leaves in sector 2
WRITE_COUNTRY( hires1tot, v[3] );						// hires in sector 1
WRITE_COUNTRY( hires2tot, v[4] );						// hires in sector 2

// total workers
v[5] = VS( CAPMKTL0, "L1" ) + VS( CONSMKTL0, "L2" );
// labor demand in sector 1
v[6] = VS( CAPMKTL0, "LD1dtot" ) + VS( CAPMKTL0, "LD1rdtot" );

WRITE_COUNTRY( LS, VS( LABMKTL0,  "Le" ) );				// total labor supply
WRITE_COUNTRY( LD, v[5] );								// total labor demand
WRITE_COUNTRY( LDprod, v[5] - VS( CAPMKTL0, "LD1rdtot" ) );	// demand except R&D
WRITE_COUNTRY( LD1tot, VS( CAPMKTL0, "L1" ) );			// labor demand in sector 1
WRITE_COUNTRY( LD2tot, VS( CONSMKTL0, "L2" ) );			// labor demand in sector 2
WRITE_COUNTRY( LD1dtot, v[6] );							// desired labor demand sector 2
WRITE_COUNTRY( LD2dtot, VS( CONSMKTL0, "Ld2" ) );		// desired labor demand sector 2
WRITE_COUNTRY( Lentry1, VS( CAPMKTL0, "Lentry1" ) );	// labor entry rate in sector 1
WRITE_COUNTRY( Lentry2, VS( CONSMKTL0, "Lentry2" ) );	// labor entry rate in sector 2
WRITE_COUNTRY( Lexit1, VS( CAPMKTL0, "Lexit1" ) );		// labor exit rate in sector 1
WRITE_COUNTRY( Lexit2, VS( CONSMKTL0, "Lexit2" ) );		// labor exit rate in sector 2
WRITE_COUNTRY( Lvacan1, VS( CAPMKTL0, "Lvacan1" ) );	// labor vacan. rate in sector 1
WRITE_COUNTRY( Lvacan2, VS( CONSMKTL0, "Lvacan2" ) );	// labor vacan. rate in sector 2
WRITE_COUNTRY( tenure, VS( LABMKTL0, "TeAvg" ) );		// average tenure in job
WRITE_COUNTRY( Ushort, VS( LABMKTL0, "Us" ) );			// Short term (1 per.) unempl.
WRITE_COUNTRY( wSD, VS( LABMKTL0, "wLogSDEmp" ) );		// Std. Dev. of log wages empl.
WRITE_COUNTRY( Wtot1, VS( CAPMKTL0, "W1" ) );			// total wages in sector 1
WRITE_COUNTRY( Wtot2, VS( CONSMKTL0, "W2" ) );			// total wages in sector 2
WRITE_COUNTRY( Pi2rateAvg, VS( CONSMKTL0, "Pi2rateAvg" ) );	// avg profit rate sector 2
WRITE_COUNTRY( r, VS( FINMKTL0, "r" ) );				// interest rate (central bank)
WRITE_COUNTRY( rDeb, VS( FINMKTL0, "rDeb" ) );			// interest rate (bank debt)
WRITE_COUNTRY( rRes, VS( FINMKTL0, "rRes" ) );			// interest rate (bank reserves)
WRITE_COUNTRY( phi, VS( FINMKTL0, "phi" ) );			// unemployment benefit rate
WRITE_COUNTRY( GbailB, VLS( FINMKTL0, "GbailB", 1 ) );	// banks bailout in t-1
WRITE_O_COUNTRY( w, VS( LABMKTL0, "wAvgEmp" ), 1 );		// average wage for employed
WRITE_O_COUNTRY( Em2, VS( CONSMKTL0, "Eavg2" ), 1 );	// average competitiveness

// inject firm level data

v[7] = VS( CAPMKTL0, "wAvg1" );							// average wage in sector 1
CYCLES( CAPMKTL0, cur, "Firm1" )						// sector 1 firms
{
	i = VS( cur, "ID1" );								// firm ID
	WRITE_O_COUNTRY( w1, v[7], i );						// average wage
	WRITE_O_COUNTRY( W1, VS( cur, "_W1" ), i );			// total firm wages
}

VS( CONSMKTL0, "fAvg2" );								// make sure m.s. are rescaled

v[8] = V( "b" );										// pre-change payback
v[9] = V( "bChg" );										// post-change payback
CYCLES( CONSMKTL0, cur, "Firm2" )						// sector 2 firms
{
	j = VS( cur, "ID2" );								// firm ID
	WRITE_O_COUNTRY( A2p, VS( cur, "_A2e" ), j );		// avg. firm prod.
	WRITE_O_COUNTRY( E2, VS( cur, "_E2" ), 1, j );		// firm competitiveness
	WRITE_O_COUNTRY( Ld2, VS( cur, "_L2" ), 1, j );		// firm eff. labor
	WRITE_O_COUNTRY( Q2, VS( cur, "_Q2e" ), 1, j ); 	// firm eff. prod.
	WRITE_O_COUNTRY( f2, VS( cur, "_f2e" ), 1, j );		// firm market share
	WRITE_O_COUNTRY( s2, VS( cur, "_sAvg2" ), j );		// avg. firm comp. skills
	WRITE_O_COUNTRY( w2, VS( cur, "_wAvg2" ), j ); 		// firm avg. wage
	WRITE_O_COUNTRY( W2, VS( cur, "_W2" ), j ); 		// total firm wages
	
	if ( VS( cur, "_postChg2" ) )
	{
		WRITE_O_COUNTRY( b, v[9], j );					// post-change payback
	}
	else
	{
		WRITE_O_COUNTRY( b, v[8], j );					// pre-change payback
	}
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
		omega -> omegaPostChg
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
	WRITES( LABMKTL0, "omega", VS( LABMKTL0, "omegaPostChg" ) );
	WRITES( CONSMKTL0, "e0", VS( CONSMKTL0, "e0Chg" ) );
	
	WRITE_COUNTRY( tr, V( "trChg" ) );
	WRITE_COUNTRY( Lambda, VS( FINMKTL0, "LambdaChg" ) );
	WRITE_COUNTRY( tauB, VS( FINMKTL0, "tauBchg" ) );
	WRITE_COUNTRY( e0, VS( CONSMKTL0, "e0Chg" ) );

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


EQUATION( "initLaborMkt" )
/*
Extend the firm (sector 2) and worker objects in this object to allow for 
the more sophisticated labor market (it is run only once).
*/

if ( VS( PARENT, "flagFeedLaborMkt" ) == 0 )
	LOG( "\n Warning: labor market feedback into K+S turned off!" );

// round some labor market parameters to integer values
WRITE( "omega", round( V( "omega" ) ) );
WRITE( "omegaPreChg", round( V( "omegaPreChg" ) ) );
WRITE( "omegaPostChg", round( V( "omegaPostChg" ) ) );
WRITE( "omegaUn", round( V( "omegaUn" ) ) );
WRITE( "Tr", round( V( "Tr" ) ) );
WRITE( "Ts", round( V( "Ts" ) ) );

// fix invalid parameters for labor market K+S
if ( VS( PARENT, "flagENTRY" ) < 2 )
{
	WRITES( PARENT, "flagENTRY", VS( PARENT, "flagENTRY" ) + 2 );
	LOG( "\n Invalid flagENTRY value, changing to %d", 
		 ( int ) VS( PARENT, "flagENTRY" ) );
}

// count objects for workers
i = 0;
CYCLE( cur, "Worker" )
	++i;

WRITE( "laborScale", 1.0 );						// assume no scaling needed

v[0] = V( "LS0" );
if ( v[0] == 0 )								// setting from existing objects
	WRITE( "LS0", i );
else
	if ( v[0] != i )							// is scaling needed?
	{
		LOG( "\n Warning: Labor being scaled!" );
		if( ( int ) v[0] % i != 0 ) 			// scale has to be integer
		{
			LOG( " (LS0 adjusted downwards)" );
			WRITE( "LS0", v[0] - ( int ) v[0] % i );
		}
		WRITE( "laborScale", V( "LS0" ) / i );	// set scaling
	}

// give unique sequential number to worker objects, synchronize initial values
// and allocate memory for additional worker attributes (queues)
v[0] = 1;
v[1] = V( "w0" );								// initial wage
v[2] = v[1] * VS( FINMKTL1, "phiT" );			// unemployed wage (benefit)
v[3] = V( "Tc" );								// contract term

switch ( ( int ) VS( PARENT, "flagWorkerLBU" ) )// worker-level learning mode
{
	case 0:										// no learning
	default:
		v[4] = v[5] = 1;						// full skills
		v[6] = 0;								// no learning rate
		break;
	case 1:										// vintage learning by using
		v[4] = VS( CONSMKTL1, "sigmaA2" );		// public vintage skills
		v[5] = 1;								// full tenure skills
		v[6] = 0;								// no learning rate
		break;
	case 2:										// tenure learning by doing
		v[4] = 1;								// full vintage skills
		v[5] = V( "sigmaT0" );					// initial tenure skills
		v[6] = V( "tauT" );						// tenure learning rate
		break;
	case 3:										// vintage & tenure learning
		v[4] = VS( CONSMKTL1, "sigmaA2" );		// public vintage skills
		v[5] = V( "sigmaT0" );					// initial tenure skills
		v[6] = V( "tauT" );						// tenure learning rate
		break;
}

v[7] = v[5] * pow( 1 + v[6], ( V( "Tr" ) - 1 ) / 2 );// avg. tenure skills @ t=0

CYCLE( cur, "Worker" )
{
	
	v[8] = uniform_int( 1, V( "Tr" ) );			// worker age in [1, Tr]
	v[9] = v[5] * pow( 1 + v[6], v[8] - 1 );	// worker tenure skills at t = 0
	
	WRITES( cur, "ID", v[0]++ );
	WRITES( cur, "_age", v[8] );
	WRITELS( cur, "_w", v[1], -1 );				// set wage t = 0
	WRITELS( cur, "_w", v[1], -2 );				// set wage t = -1
	WRITELS( cur, "_w", v[1], -3 );				// set wage t = -2
	WRITELS( cur, "_w", v[1], -4 );				// set wage t = -3
	WRITES( cur, "_wR", v[2] );					// set reservation wage
	WRITES( cur, "_Tc", v[3] );					// set work contract term
	WRITELS( cur, "_sV", v[4], -1 );			// set vintage skills at t = 0
	WRITELS( cur, "_sT", v[9], -1 );			// set tenure skills at t = 0
	WRITELS( cur, "_s", v[4] * v[9] / v[7], -1 );// set compound skills
	ADDEXTS( cur, extWorker );					// add extended data
}

// synchronize lagged aggregated variables initial values
WRITEL( "wAvgEmp", v[1], -1 );					// set initial wages
WRITEL( "sTavg", v[7], -1 );					// initial tenure skills
WRITEL( "sTmin", 1, -1 );
WRITEL( "sAvg", v[4], -1 );						// initial compound skills
WRITELS( FINMKTL1, "phi", VS( FINMKTL1, "phiT" ), -1 );
WRITELS( CAPMKTL1, "sTmin1", 1, -1 );
WRITELS( CAPMKTL1, "sAvg1", v[4], -1 );
WRITELS( CONSMKTL1, "wAvg2", v[1], -1 );
WRITELS( CONSMKTL1, "woAvg2", v[1], -1 );
WRITELS( CONSMKTL1, "Eavg2", 0, -1 );			// initial average compet.

// allocate memory for additional firm attributes (queues)
// and synchronize initial values, conform the firm type (pre or post change)
i = 0;											// firm counter
j = VS( CONSMKTL1, "F20" );						// starting firms number
WRITES( CONSMKTL1, "f2critChg", 0 );			// critical threshold not met
if ( ( int ) VS( PARENT, "TregChg" ) == 0 )		// only if change at t=0
{
	j *= 1 - VS( CONSMKTL1, "f2trdChg" );		// number of old type firms
	WRITES( CONSMKTL1, "f2critChg", 1 );		// flag critical threshold met
}

CYCLES( CONSMKTL1, cur, "Firm2" )
{
	WRITELS( cur, "_A2e", 0, -1 );				// set eff. firm productivity
	WRITELS( cur, "_L2", 0, -1 );				// firm eff. labor
	WRITELS( cur, "_Lvacan2", 0, -1 );			// firm eff. vacancy
	WRITELS( cur, "_Q2e", 0, -1 );				// firm eff. production
	WRITELS( cur, "_Pi2", 0, -1 );				// firm past profits
	WRITELS( cur, "_sAvg2", v[4], -1 );			// avg. compound skills
	WRITELS( cur, "_sTmin2", 1, -1 );			// minimum tenure skills
	WRITES( cur, "_wAvg2", v[1] );				// average wage
	WRITELS( cur, "_wo2", v[1], -1 );			// last offered wage
	WRITELS( cur, "_p2", ( 1 + V( "mu20" ) ) * v[1] / V( "A0" ), -1 );// price
	ADDEXTS( cur, extFirm2 );					// allocate extended data
	
	if ( ++i <= j )
		WRITES( cur, "_postChg2", 0 );			// pre change type firm
	else
		WRITES( cur, "_postChg2", 1 );			// post change type firm
}

// initialize the table of vintages productivities and skills
h = V( "flagWorkerLBU" );						// learning mode
if ( h == 0 || h == 2 )							// no learning by using
	v[4] = 1;									// start with maximum skills
else
	v[4] = VS( CONSMKTL1, "sigmaA2" );

k = VS( CAPMKTL1, "F1max" );
for ( i = 0; i < max_step; ++i )
	for ( j = 0; j < k; ++j )
	{
		WRITE_2S_COUNTRYS( PARENT, vintProd, i, j, sVp, v[4] );
		WRITE_2S_COUNTRYS( PARENT, vintProd, i, j, sVavg, v[4] );
	}

// clear sector 1 worker pool and candidates queue
V_OS_COUNTRYS( PARENT, firms1workers, clear );
V_OS_COUNTRYS( PARENT, firms1candidates, clear );
	
// update the firm ID to pointer map table
V( "updFirms2ptr" );

PARAMETER;										// execute only once

RESULT( 1 )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
