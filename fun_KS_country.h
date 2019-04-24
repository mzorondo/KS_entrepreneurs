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
v[0] = VS( CAPSECL0, "W1" ) + VS( CONSECL0, "W2" ) + VLS( CONSECL0, "B2", 1 );

if ( i == 1 )
	v[0] *= 1 - v[1];									// apply tax to workers

// capitalists' income (past period dividends)
v[0] += VLS( CAPSECL0, "Div1", 1 ) + VLS( CONSECL0, "Div2", 1 ) + 
		VLS( FINSECL0, "DivB", 1 );

if ( i == 2 )
	v[0] *= 1 - v[1];									// apply tax to all

// entry (equity) / exit (net cash) cost/credit incurred by the public (households)
v[0] += - VL( "cEntry", 1 ) + VL( "cExit", 1 );

// government expenditure
v[0] += V( "G" );

v[2] = MULT( "SavAcc", 1 + VS( FINSECL0, "rD" ) );		// update savings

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
v[1] = VS( LABSUPL0, "Gamma" );							// training coverage
v[2] = VS( LABSUPL0, "GammaCost" );						// training rel. unit cost
v[3] = VS( LABSUPL0, "wAvgEmp" );						// average wage
v[4] = VS( LABSUPL0, "Ls" );							// labor available
v[5] = VS( LABSUPL0, "L" );								// labor employed

if ( i == 0 )											// work-or-die + min
	// minimum income plus training costs
	v[0] = ( v[4] - v[5] ) * ( VS( LABSUPL0, "w0min" ) + v[3] * v[2] * v[1] );	
else
{		
	if ( i == 1 )										// growing g. expenditure
		// do fixed public spending or minimum to cover training
		v[0] = max( ( 1 + V( "gG" ) ) * CURRENT, 
					( v[4] - v[5] ) * v[3] * v[2] * v[1] );
	else												// unemployment benefit
	{
		// pay unemployment benefit plus training costs
		v[0] = ( v[4] - v[5] ) * v[3] * ( VS( FINSECL0, "phi" ) + v[2] * v[1] );
		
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
v[1] = VS( LABSUPL0, "L" ) - SUMS( CAPSECL0, "_L1rd" );	// production labor	
v[2] = VS( CAPSECL0, "m1" );							// worker output scale

v[0] = 0;												// productivity accum.

CYCLES( CAPSECL0, cur, "Firm1" )						// capital-good firms
{
	v[3] = VS( cur, "_L1" ) - VS( cur, "_L1rd" );		// production workers
	v[0] += VS( cur, "_Btau" ) * v[2] * v[3] / v[1];	// firm productivity
}

CYCLES( CONSECL0, cur, "Firm2" )						// consumer-good firms
{
	v[3] = VS( cur, "_L2" );							// production workers
	v[0] += VS( cur, "_A2" ) * v[3] / v[1];
}

RESULT( v[0] )


EQUATION( "Cr" )
/*
Real aggregated consumption
*/
RESULT( V( "C" ) / VS( CONSECL0, "CPI" ) )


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
v[1] = VLS( FINSECL0, "rRes", 1 ) * VLS( FINSECL0, "Depo", 1 );

RESULT( V( "G" ) + v[1] + VLS( FINSECL0, "Gbail", 1 ) - VL( "Tax", 1 ) )


EQUATION( "GDP" )
/*
Gross domestic product (real terms)
*/
RESULT( VS( CAPSECL0, "Q1e" ) + VS( CONSECL0, "Q2e" ) )


EQUATION( "GDPnom" )
/*
Gross domestic product (nominal/currency terms)
*/
RESULT( V( "C" ) - V( "Sav" ) + V( "I" ) + V( "dNnom" ) )


EQUATION( "I" )
/*
Aggregated investment (nominal/currency terms)
*/
RESULT( SUMS( CAPSECL0, "_S1" ) )


EQUATION( "Ir" )
/*
Real aggregated investment
*/
RESULT( VS( CAPSECL0, "Q1e" ) )


EQUATION( "N" )
/*
Total inventories (real terms)
*/
RESULT( SUMS( CONSECL0, "_N" ) )						// add firms inventories


EQUATION( "Sav" )
/*
Residual nominal consumption in period (forced savings in currency terms)
*/

// unfilled demand=forced savings
v[0] = V( "C" ) - VS( CONSECL0, "D2" ) * VS( CONSECL0, "CPI" );

INCR( "SavAcc", v[0] );									// update accumulated

RESULT( V( "C" ) - VS( CONSECL0, "D2" ) * VS( CONSECL0, "CPI" ) )


EQUATION( "Tax" )
/*
Government tax income
*/

i = V( "flagTax" );										// taxation rule

v[1] = 0;												// taxable income acc.

if ( i >= 1 )											// tax workers' income?
	v[1] += VS( CAPSECL0, "W1" ) + VS( CONSECL0, "W2" ) + VS( CONSECL0, "B2" );

if ( i >= 2 )											// tax capitalists' income?
	v[1] += VS( CAPSECL0, "Div1" ) + VS( CONSECL0, "Div2" ) + VS( FINSECL0, "DivB" );

// compute household's taxes plus firms' taxes
v[0] = v[1] * V( "tr" ) + VS( CAPSECL0, "Tax1" ) + VS( CONSECL0, "Tax2" );								// apply tax to all

RESULT( v[0] )


EQUATION( "dA" )
/*
Overall productivity (log) growth rate
*/
RESULT( log( V( "A" ) + 1 ) - log( VL( "A", 1 ) + 1 ) )


EQUATION( "dGDP" )
/*
Gross domestic product (log) growth rate
*/
RESULT( log( V( "GDP" ) + 1 ) - log( VL( "GDP", 1 ) + 1 ) )


EQUATION( "dN" )
/*
Change in total inventories (real terms)
*/
RESULT( V( "N" ) - VL( "N", 1 ) )


EQUATION( "dNnom" )
/*
Change in total nominal inventories (currency terms)
*/
RESULT( SUMS( CONSECL0, "_dNnom" ) )


EQUATION( "entryExit" )
/*
Perform the entry and exit process in all sectors
*/

// reset entry/exit cost/credit
WRITE( "cEntry", 0 );
WRITE( "cExit", 0 );

v[0] = VS( CAPSECL0, "entry1exit" ) + VS( CONSECL0, "entry2exit" );

VS( FINSECL0, "cScores" );						// set the credit pecking order

RESULT( v[0] )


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
	WRITES( FINSECL0, "phiT", VS( FINSECL0, "phiTchg" ) );
	WRITES( FINSECL0, "Lambda", VS( FINSECL0, "LambdaChg" ) );
	WRITES( FINSECL0, "muRes", VS( FINSECL0, "muResChg" ) );
	WRITES( FINSECL0, "tauB", VS( FINSECL0, "tauBchg" ) );
	WRITES( FINSECL0, "rT", VS( FINSECL0, "rTchg" ) );
	WRITES( LABSUPL0, "Ts", VS( LABSUPL0, "TsChg" ) );
	WRITES( LABSUPL0, "omega", VS( LABSUPL0, "omegaPosChg" ) );
	WRITES( CONSECL0, "e0", VS( CONSECL0, "e0Chg" ) );
	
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
cur1 = SEARCH( "Capital" );
cur2 = SEARCH( "Consumption" );
cur3 = SEARCH( "Financial" );
cur4 = SEARCH( "Labor" );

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
double phiT = VS( cur3, "phiT" );				// unemployed benefit rate target
double rT = VS( cur3, "rT" );					// prime rate target
double tauB = VS( cur3, "tauB" );				// capital adequacy rate
double Tc = VS( cur4, "Tc" );					// work-contract term
double Tr = VS( cur4, "Tr" );					// work-life duration
double w0min = VS( cur4, "w0min" );				// absolute/initial minimum wage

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
WRITELS( cur1, "PPI", p10, -1 );
WRITELS( cur1, "s1avg", sV0, -1 );
WRITELS( cur2, "CPI", p20, -1 );
WRITELS( cur3, "phi", phiT, -1 );
WRITELS( cur3, "rDeb", rT, -1 );				// interest rate structure 
WRITELS( cur3, "rRes", rT, -1 );				// to be defined later
WRITELS( cur4, "sAvg", sV0, -1 );
WRITELS( cur4, "sTavg", sTavg0, -1 );
WRITELS( cur4, "wMinPol", w0min, -1 );

WRITES( cur2, "f2critChg", 0 );					// critical threshold not met
if ( V( "TregChg" ) == 0 )						// only if change at t=0
{
	nPreChg0 *= 1 - VS( cur2, "f2trdChg" );		// number of pre-change firms
	WRITES( cur2, "f2critChg", 1 );				// flag critical threshold met
}

// create the new country as an extension to current 'Country' object
ADDEXT_INIT( country );

// country-level pointers to speed-up the access to individual containers
WRITE_EXT( country, capSec, cur1 );
WRITE_EXT( country, conSec, cur2 );
WRITE_EXT( country, finSec, cur3 );
WRITE_EXT( country, labSup, cur4 );
WRITE_EXT( country, macSta, SEARCH( "Mac" ) );
WRITE_EXT( country, secSta, SEARCH( "Sec" ) );
WRITE_EXT( country, labSta, SEARCH( "Lab" ) );

// reserve space for country-level non-initialized vectors
EXEC_EXT( country, firms2ptr, reserve, ( int ) F2max );	// sector 2 firm objects
EXEC_EXT( country, firms2wgtd, reserve, ( int ) F2max );
EXEC_EXT( country, banksPtr, reserve, ( int ) B );		// bank objects
EXEC_EXT( country, banksWgtd, reserve, ( int ) B );

// set LSD objects special initial values and legacy lagged values

k = 1;
i = 0;											// bank clients accumulator

// draw banks expected number of clients
CYCLES( cur3, cur, "Bank" )
{
	i += j = pareto( 1, alphaB );				// draw the number of clients
	
	WRITES( cur, "_IDb", k );					// set bank ID			
	WRITES( cur, "_fd", j );
	
	// remove empty client instances
	cur5 = SEARCHS( cur, "Cli1" );
	cur6 = SEARCHS( cur, "Cli2" );
	DELETE( cur5 );
	DELETE( cur6 );
	
	++k;
}

// set banks desired market shares
CYCLES( cur3, cur, "Bank" )
	WRITES( cur, "_fd", VS( cur, "_fd" ) / i );	// desired market share

VS( cur3, "banksMaps" );						// update the mapping vectors

k = V( "lastID1" ) + 1;
CYCLES( cur1, cur, "Firm1" )
{
	ADDHOOKS( cur, FIRM1HK );					// add object hooks

	v[7] = RND * NW10;							// net wealth
	
	WRITES( cur, "_ID1", k );
	WRITELS( cur, "_f1", f10, -1 );
	WRITELS( cur, "_BC", 1, -1 );				// prevent early exit
	WRITELS( cur, "_RD", RD0, -1 );
	WRITELS( cur, "_NW1", v[7], -1 );
	WRITELS( cur, "_Deb1", v[7] * Deb10ratio, -1 );
	WRITELS( cur, "_qc1", 1, -1 );
	INCR( "cEntry", v[7] * ( 1 - Deb10ratio ) );

	// select associated bank
	h = VS( cur3, "pickBank" );					// draw bank
	cur5 = V_EXT( country, banksPtr[ h - 1 ] ); // bank object
	WRITES( cur, "_bank1", h );
	WRITE_HOOKS( cur, BANK, cur5 );

	cur5 = ADDOBJS( cur5, "Cli1" );			// add to bank client list
	ADDHOOKS( cur5, CLIBHK );
	WRITES( cur5, "_IDc1", k );					// update object
	WRITE_HOOKS( cur5, FIRM1, cur );			// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur5 );			// pointer to bank client list
		
	// remove empty client instance
	cur6 = SEARCHS( cur, "Cli" );
	DELETE( cur6 );

	++k;
}

WRITES( cur1, "lastID1", k - 1 );				// save last assigned ID
INIT_TSEARCHTS( cur1, "Firm1", k - 1 );			// prepare turbo search (indexing)

// remove empty instances on 'Firm1'
cur7 = SEARCHS( cur1, "Wrk1" );
DELETE( cur7 );
cur8 = SEARCHS( cur1, "Appl1" );
DELETE( cur8 );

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
	WRITES( cur, "_life2cycle", 2 );			// incumbent firm
	WRITELS( cur, "_f2", f20, -1 );
	WRITELS( cur, "_f2", f20, -2 );
	WRITELS( cur, "_mu2", mu20, -1 );
	WRITELS( cur, "_p2", p20, -1 );
	WRITELS( cur, "_K", j * m2, -1 );
	WRITELS( cur, "_N", N0, -1 );
	WRITELS( cur, "_s2avg", sV0, -1 );
	WRITELS( cur, "_NW2", v[7], -1 );
	WRITELS( cur, "_Deb2", v[8] * Deb20ratio, -1 );
	WRITELS( cur, "_qc2", 1, -1 );
	INCR( "cEntry", v[8] * ( 1 - Deb20ratio ) );
	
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
	cur5 = V_EXT( country, banksPtr[ h - 1 ] );	// bank object
	WRITES( cur, "_bank2", h );
	WRITE_HOOKS( cur, BANK, cur5 );
	
	cur5 = ADDOBJS( cur5, "Cli2" );				// add to bank client list
	ADDHOOKS( cur5, CLIBHK );
	WRITES( cur5, "_IDc2", k );					// update object
	WRITE_HOOKS( cur5, FIRM2, cur );			// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur5 );			// pointer to bank client list
		
	// draw current machine supplier
	cur6 = RNDDRAW_FAIRS( cur1, "Firm1" );		// draw a supplier
	cur7 = ADDOBJS( cur6, "Cli" );			// add to supplier client list
	ADDHOOKS( cur7, CLIHK );
	WRITES( cur7, "_IDc", k );					// update object
	WRITES( cur7, "_tSel", 1 );
	WRITE_HOOKS( cur7, FIRM2, cur );			// pointer back to client
	
	cur8 = SEARCHS( cur, "Broch" );				// add to firm brochure list
	ADDHOOKS( cur8, BROCHHK );
	WRITES( cur8, "_IDs", VS( cur6, "_ID1" ) );	// update object
	WRITE_HOOKS( cur8, FIRM1, cur6 );			// pointer to supplier
	WRITE_HOOKS( cur8, CLIENT, cur7 );			// pointer to supplier client list
	WRITE_HOOKS( cur7, BROCH, cur8 );			// pointer to client brochure list
	WRITE_HOOKS( cur, SUPPL, cur8 );			// pointer to current supplier
	
	// set first machine vintage
	cur9 = SEARCHS( cur, "Vint" );
	WRITES( cur9, "_IDvint", VNT( 1, VS( cur6, "_ID1" ) ) );// vintage ID
	WRITES( cur9, "_tVint", 1 );				// build time
	WRITES( cur9, "_nVint", j );				// number of machines
	WRITE_HOOKS( cur, TOPVINT, cur9 );			// save pointer to top vintage
	
	// remove empty instances
	cur5 = SEARCHS( cur9, "Wrk2" );				// 'Wrk2' on 'Vint'
	DELETE( cur5 );
	cur5 = SEARCHS( cur, "Appl2" );				// 'Appl2' on 'Firm2'
	DELETE( cur5 );

	++k;
}

WRITES( cur2, "lastID2", k - 1 );				// save last assigned ID
VS( cur2, "firms2maps" );						// update the mapping vectors

k = 1;
CYCLES( cur4, cur, "Worker" )
{
	ADDHOOKS( cur, WORKERHK );					// add object hooks
	ADDEXTS( cur, extWorker );					// add extended data
	
	v[8] = uniform_int( 1, Tr );				// draw worker age in [1, Tr]
	v[9] = pow( 1 + tauT0, v[8] - 1 );			// worker tenure skills at t = 0
	
	WRITES( cur, "_ID", k );
	WRITES( cur, "_Tc", Tc );
	WRITES( cur, "_age", v[8] );
	WRITES( cur, "_wRes", phiT );				// reservation wage
	WRITES( cur, "_employed", 0 );
	WRITELS( cur, "_sV", sV0, -1 );
	WRITELS( cur, "_sT", v[9], -1 );
	WRITELS( cur, "_s", sV0 * v[9] / sTavg0, -1 );// compound skills
	
	++k;
}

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
			v[11] += VLS( cur5, "Deb1", 1 );	// firm debt
			v[12] += VLS( cur5, "NW1", 1 );		// firm net wealth
		}
		++k;
	}

	k = 1;
	CYCLES( cur2, cur5, "Firm2" )
	{
		if ( VS( cur5, "_bank2" ) == h )		// just this bank clients
		{
			v[11] += VLS( cur5, "Deb2", 1 );	// firm debt
			v[12] += VLS( cur5, "NW2", 1 );		// firm net wealth
		}
		++k;
	}

	WRITELS( cur, "_Loans",  v[11], -1 );		// bank loans
	WRITELS( cur, "_Depo",  v[12], -1 );		// bank deposits
	WRITELS( cur, "_BadDeb",  0, -1 );			// no bad debt
	WRITELS( cur, "_Bda",  0, -1 );				// no fragility
	WRITELS( cur, "_NWb", v[10] * NWb0 + tauB * v[11], -1 );// bank capital
}

// initialize the map of vintage productivity and skill
j = VNT( 1, i );								// intage ID
h = V( "flagWorkerLBU" );						// learning mode
if ( h == 0 || h == 2 )							// no learning by using
	v[13] = 1;									// start with maximum skills
else
	v[13] = sigma;

for ( i = 1; i <= F10; ++i )
{
	WRITE_EXT( country, vintProd[ j ].sVp, v[13] );
	WRITE_EXT( country, vintProd[ j ].sVavg, v[13] );
}

RESULT( 1 )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "SavAcc", "" )
/*
Accumulated nominal consumption from previous periods (forced savings)
Updated in 'C', 'Sav'
*/

EQUATION_DUMMY( "cEntry", "" )
/*
Entry costs (from equity) in current period in both sectors
Updated in 'initCountry', 'entry1exit', 'entry2exit'
*/

EQUATION_DUMMY( "cExit", "" )
/*
Exit credits (from net cash) in current period in both sectors
Updated in 'entry1exit', 'entry2exit'
*/
