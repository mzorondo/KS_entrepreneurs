/******************************************************************************

	CONSUMER-GOODS MARKET OBJECT EQUATIONS
	--------------------------------------

	Equations that are specific to the consumer-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "D2" )
/*
Demand fulfilled by firms in consumption-good sector
*/

v[1] = V( "CPI" );								// consumer price index
v[2] = VS( PARENT, "C" ) / v[1];				// real desired consumption

// create and fill temporary share and supply vectors & initialize firm demand
k = COUNT( "Firm2" );
vector < double > f2( k ), sup2( k ), dem2( k );

j = 0;
CYCLE( cur, "Firm2" )
{
	f2[ j ] = VS( cur, "_f2" );					// firm market share
	sup2[ j ] = VS( cur, "_Q2e" ) + VLS( cur, "_N", 1 );// firm supply
	
	WRITES( cur, "_D2p", 0 );					// potential demand accumulator
	WRITES( cur, "_D2", 0 );					// demand fulfilled accumulator
	WRITES( cur, "_l2", 0 );					// unfilled demand accumulator
	
	++j;
}

// cycle through firms until all demand is allocated or no more product to sell
v[0] = 0;										// fulfilled demand accumulator
while ( v[2] > 0.01 )
{
	v[3] = j = 0;								// shares yet unallocated
	CYCLE( cur, "Firm2" )
	{
		if ( f2[ j ] == 0 )						// firm has no demand to supply
			continue;							// next firm
			
		dem2[ j ] = v[2] * f2[ j ];				// firm demand allocation
		
		if ( sup2[ j ] > 0 )					// product to supply?
		{
			if ( dem2[ j ] <= sup2[ j ] )		// can supply all demanded?
			{
				INCRS( cur, "_D2p", dem2[ j ] );// potential fulfilled
				INCRS( cur, "_D2", dem2[ j ] );	// supply all demanded
				v[0] += dem2[ j ];				// accumulate to total demand
				v[2] -= dem2[ j ];				// discount from desired demand
				v[3] += f2[ j ];				// save share yet to allocate
				sup2[ j ] -= dem2[ j ];			// make supplied unavailable
			}
			else
			{
				INCRS( cur, "_D2p", dem2[ j ] );// potential partially fulfilled
				INCRS( cur, "_D2", sup2[ j ] );	// supply all available
				INCRS( cur, "_l2", dem2[ j ] - sup2[ j ] );// unfilled demand
				v[0] += sup2[ j ];				// accumulate to total demand
				v[2] -= sup2[ j ];				// discount from desired demand
				f2[ j ] = sup2[ j ] = 0;		// nothing else to supply
			}
		}
		else
		{
			INCRS( cur, "_D2p", dem2[ j ] );	// potential unfulfilled
			INCRS( cur, "_l2", dem2[ j ] );		// all is unfilled demand
			f2[ j ] = 0;						// nothing else to supply
		}
		
		++j;
	}
	
	if ( v[3] > 0 )								// unallocated shares remaining?
		for ( j = 0; j < k; ++j )
			f2[ j ] /= v[3];					// rescale share remaining firms
	else
		break;									// nothing else to supply
}

RESULT( v[0] )


EQUATION( "MC2" )
/*
Market conditions index for entry in consumer-good sector
*/
RESULT( log( VL( "NW2", 1 ) + 1 ) - log( VL( "Deb2", 1 ) + 1 ) )


EQUATION( "entryExit2" )
/*
Perform entry and exit of firms in the consumer-good sector
*/

VS( PARENT, "GDP" );							// ensure markets are closed

double A2 = V( "A2" );							// productivity of sector 2
double Deb20ratio = V( "Deb20ratio" );			// bank finance to equity ratio
double Fstick = V( "Fstick" );					// stickiness in number of firms
double F2 = V( "F2" );							// current number of firms
double F20 = V( "F20" );						// initial number of firms
double F2max = V( "F2max" );					// max firms in sector 2
double F2min = V( "F2min" );					// min firms in sector 2
double Kavg = WHTAVE( "_K", "_f2" );			// w. avg. capital in sector 2
double NW2avg = WHTAVE( "_NW2", "_f2" );		// w. average wealth in sector 2
double Phi1 = V( "Phi1" );						// lower support for K share
double Phi2 = V( "Phi2" );						// upper support for K share
double f2min = V( "f2min" );					// min market share in sector 2
double iota = V( "iota" );						// desired inventories factor
double mu20 = V( "mu20" );						// initial mark-up in sector 2
double m2 = V( "m2" );							// machine output per period
double n2 = V( "n2" );							// market participation period
double omicron = VS( PARENT, "omicron" );		// entry sensitivity to mkt cond.
double x2inf = VS( PARENT, "x2inf" );			// entry lower distrib. support
double x2sup = VS( PARENT, "x2sup" );			// entry upper distrib. support
double u = V( "u" );							// desired capital utilization
double w2avg = V( "w2avg" );					// average wage in sector 2

if ( false )
{
	
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators

v[5] = k = 0;									// best firm registers
i = 0;											// firm counter
h = F2;											// initial number of firms

vector < bool > quit( h, false );				// vector of firms' quit status

// mark bankrupt and market-share-irrelevant incumbent firms to quit the market
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_life2cycle" ) == 2 )
	{
		for ( v[6] = j = 0; j < n2; ++j )
			v[6] += VLS( cur, "_f2", j );			// n2 periods market share
		
		if ( VS( cur, "_NW2" ) < 0 || v[6] < f2min )
		{
			quit[ i ] = true;						// mark for likely exit
			--h;									// one less firm
			
			if ( v[6] > v[5] )						// best firm so far?
			{
				k = i;								// save firm index
				v[5] = v[6];						// and market share
			}
		}
	}
	
	++i;
}	

i = j = 0;										// firm counters

// quit candidate firms exit, except the best one if all going to quit
CYCLE_SAFE( cur, "Firm2" )
{
	if ( quit[ i ] )
	{
		if ( h > 0 || i != k )					// firm must exit?
		{
			WRITES( cur, "_life2cycle", 3 );	// mark as exiting firm
			
			// fire all workers
			v[1] += fire_workers( cur, MODE_EXIT, 0, &v[2] );
			v[2] += VS( cur, "_quits2" );		// account quits
		
			// account liquidation credit due to public, if any
			v[5] = VS( cur, "_NW2" ) - VS( cur, "_Deb2" );
			if ( v[5] > 0 )
				v[4] += v[5];					// accumulate exit credits
			else
			{
				cur1 = HOOKS( cur, BANK );		// exiting firm bank
				VS( cur1, "_BadDeb" );			// ensure reset in t
				INCRS( cur1, "_BadDeb", - v[5] );// accumulate bank losses
			}
			
			// leave bank and supplier lists of sector 2 firms
			DELETE( HOOKS( cur, BCLIENT ) );
			CYCLES( cur, cur1, "Brochure" )
				DELETE( HOOKS( cur1, CLIENT ) );// delete from supplier client list
			
			// update firm map before removing LSD object
			EXEC_EXTS( PARENT, KScountry, firms2map, erase, VS( cur, "_ID2" ) );
				
			DELETE( cur );
			
			++j;								// count exits
		}
		else
			if ( h == 0 && i == k )				// best firm must get new equity
			{
				// new equity required
				v[6] = V( "NW20" ) * V( "PPI" ) + VS( cur, "_Deb2" ) - 
					   VS( cur, "_NW2" );
				v[3] += v[6];					// accumulate "entry" equity cost
				
				WRITES( cur, "_Deb2", 0 );		// reset debt
				INCRS( cur, "_NW2", v[6] );		// add new equity
			}
	}

	++i;
}

}

// compute the potential number of entrants
v[5] = VL( "MC2", 1 );
v[6] = ( v[5] == 0 ) ? 0 : V( "MC2" ) / v[5] - 1;// change in market conditions

k = ceil( F2 * ( ( 1 - omicron ) * uniform( x2inf, x2sup ) + 
				 omicron * min( max( v[6], x2inf ), x2sup ) ) );
				 
// apply return-to-the-average stickiness random shock to the number of entrants
k -= RND * Fstick * ( ( F2 - j ) / F20 - 1 ) * F20;

// ensure limits are enforced to the number of entrants
if ( F2 - j + k < F2min )
	k = F2min - F2 + j;

if ( F2 + k > F2max )
	k = F2max - F2 + j;

if ( false )
{

v[0] = k - j;									// net number of entrants

// add entrant firms (end of period, don't try to sell)
for ( ; k > 0; --k )
{
	cur = ADDOBJ( "Firm2" );					// add object, don't recalc in t
	j = INCR( "lastID2", 1 );					// firm ID
	ADDHOOKS( cur, FIRM2HK );					// add object hooks
	ADDEXTS( cur, extFirm2 );					// allocate extended data
	WRITES( cur, "_ID2", j );					// save firm ID
	WRITES( cur, "_t2ent", t );					// save time of entry
	WRITES( cur, "_life2cycle", 0 );			// mark as pre-operational firm
	WRITES( cur, "_mu2", mu20 );
	WRITES( cur, "_A2", A2 );
	WRITES( cur, "_A2e", A2 );
	
	// select associated bank
	i = VS( FINMKTL1, "pickBank" );			// draw bank
	cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, i );// bank object
	WRITES( cur, "_bank2", i );
	WRITE_HOOKS( cur, BANK, cur1 );
	WRITE_1A_COUNTRYS( PARENT, bank2, j, i );
	
	cur2 = ADDOBJS( cur1, "Client2" );		// add to bank client list
	ADDHOOKS( cur2, CLIENTBHK );
	WRITES( cur2, "_IDc2", j );				// update object
	WRITE_HOOKS( cur2, FIRM2, cur );		// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
	
	// draw current machine supplier
	cur3 = RNDDRAW_FAIRS( CAPMKTL1, "Firm1" );// draw a supplier
	cur4 = ADDOBJS( cur3, "Client" );		// add to supplier client list
	ADDHOOKS( cur4, CLIENTHK );
	WRITES( cur4, "_IDc", j );				// update object
	WRITES( cur4, "_tSel", t );
	WRITE_HOOKS( cur4, FIRM2, cur );		// pointer back to client
	
	cur5 = SEARCHS( cur, "Brochure" );		// add to firm brochure list
	ADDHOOKS( cur5, BROCHHK );
	WRITES( cur5, "_IDs", VS( cur3, "_ID1" ) );// update object
	WRITE_HOOKS( cur5, FIRM1, cur3 );		// pointer to supplier
	WRITE_HOOKS( cur5, CLIENT, cur4 );		// pointer to supplier client list
	WRITE_HOOKS( cur4, BROCH, cur5 );		// pointer to client brochure list
	WRITE_HOOKS( cur, SUPPLIER, cur5 );		// pointer to current supplier
	
	// initial capital
	v[5] = uniform( Phi1, Phi2 ) * Kavg;	// around average capital
	v[5] = ceil( v[5] / m2 ) * m2;			// desired capital rounded to #mach.
	
	WRITES( cur, "_Kd", v[5] );
	
	// set past demand perceived to form expectations
	v[6] = u * v[5];						// expected demand for initial K
	for ( i = 0; i <= 4; ++i )
	{
		WRITELLS( cur, "_D2", v[6], t, i );
		WRITELLS( cur, "_D2p", v[6], t, i );
	}
	
	// define entrant initial free cash (1 period wages or default minimum)
	v[7] = ( 1 + iota ) * v[6];				// desired production
	v[8] = w2avg / VS( cur3, "_Atau" );		// unit cost
	v[9] = uniform( Phi1, Phi2 );			// draw from U(Phi1,Phi2)
	v[10] = max( v[7] * v[8], v[9] * NW2avg );// free cash
	
	// initial net worth allows financing initial capital and pay wages
	v[11] = VS( cur3, "_p1" ) * v[5] / m2 + v[10];
	v[3] += v[11] * ( 1 - Deb20ratio );		// accumulated equity
	
	WRITES( cur, "_NW2", v[11] );			// firm initial net worth
	WRITES( cur, "_Deb2", v[11] * Deb20ratio );// firm initial debt
}

// update the firm ID to pointer map table
V( "updFirms2ptr" );

WRITE( "fires2exit", v[1] );					// register fires
WRITE( "quits2exit", v[2] );					// register quits
INCRS( PARENT, "cEntry", v[3] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[4] );					// account exit credits
INCR( "F2", v[0] );								// update the number of firms

//RESULT( v[0] )

}



h = F2max;										// max firms in sector 2

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm2" )							// scan operating firms
{
	int id = VS( cur, "_ID2" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}

// scan all potential firms
for ( k = v[1] = v[2] = v[3] = v[4] = 0, j = 1; j <= h; ++j )
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ j ] && ( ! DO_EXTS( PARENT, KScountry, ind_op2, j ) || 
						 DO_EXTS( PARENT, KScountry, ind_ee2, j ) ) )
	{
		// account liquidation credit due to public, if any
		v[5] = VS( firmLsd[ j ], "_Deb2" ) - VS( firmLsd[ j ], "_NW2" );
		if ( v[5] < 0 )
			v[4] -= v[5];
		
		// first fire all workers
		v[1] += fire_workers( firmLsd[ j ], MODE_EXIT, 0, &v[2] );
		v[2] += VS( firmLsd[ j ], "_quits2" );	// account quits
		
		// leave customer lists of sector 1 firms and bank
		DELETE( HOOKS( firmLsd[ j ], BCLIENT ) );
		CYCLES( firmLsd[ j ], cur, "Brochure" )
			DELETE( HOOKS( cur, CLIENT ) );		// delete from supplier client list
			
		WRITES( firmLsd[ j ], "_life2cycle", 3 );// mark as exiting firm
		
		// update firm map before removing LSD object
		EXEC_EXTS( PARENT, KScountry, firms2map, erase, VS( firmLsd[ j ], "_ID2" ) );
		DELETE( firmLsd[ j ] );

		opLsd[ j ] = false;
		
		--k;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ j ] && DO_EXTS( PARENT, KScountry, ind_ee2, j ) )
	{
		cur = ADDOBJL( "Firm2", t - 1 );		// add object (recompute in t)
		ADDHOOKS( cur, FIRM2HK );				// add object hooks
		ADDEXTS( cur, extFirm2 );				// allocate extended data
		
		WRITES( cur, "_ID2", j );				// save legacy id
		WRITES( cur, "_t2ent", t );				// save time of entry
		WRITES( cur, "_life2cycle", 0 );		// mark as pre-operational firm
		WRITELS( cur, "_mu2", mu20, t - 1 );
		WRITELS( cur, "_A2", VL( "A2", 1 ), t - 1 );
		
		// set past demand perceived to form expectations
		v[5] = VS( PARENT, "u" ) * DO_EXTS( PARENT, KScountry, Ke, j );
		for ( i = 0; i <= 4; ++i )
		{
			WRITELLS( cur, "_D2", v[5], t, i );
			WRITELLS( cur, "_D2p", v[5], t, i );
		}
		
		// select associated bank
		i = VS( FINMKTL1, "pickBank" );			// draw bank
		cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, i );// bank object
		WRITES( cur, "_bank2", i );
		WRITE_HOOKS( cur, BANK, cur1 );
		WRITE_1A_COUNTRYS( PARENT, bank2, j, i );
		
		cur2 = ADDOBJS( cur1, "Client2" );		// add to bank client list
		ADDHOOKS( cur2, CLIENTBHK );
		WRITES( cur2, "_IDc2", j );				// update object
		WRITE_HOOKS( cur2, FIRM2, cur );		// pointer back to client
		WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
		
		// draw current machine supplier
		cur3 = RNDDRAW_FAIRS( CAPMKTL1, "Firm1" );// draw a supplier
		cur4 = ADDOBJS( cur3, "Client" );		// add to supplier client list
		ADDHOOKS( cur4, CLIENTHK );
		WRITES( cur4, "_IDc", j );				// update object
		WRITES( cur4, "_tSel", t );
		WRITE_HOOKS( cur4, FIRM2, cur );		// pointer back to client
		
		cur5 = SEARCHS( cur, "Brochure" );		// add to firm brochure list
		ADDHOOKS( cur5, BROCHHK );
		WRITES( cur5, "_IDs", VS( cur3, "_ID1" ) );// update object
		WRITE_HOOKS( cur5, FIRM1, cur3 );		// pointer to supplier
		WRITE_HOOKS( cur5, CLIENT, cur4 );		// pointer to supplier client list
		WRITE_HOOKS( cur4, BROCH, cur5 );		// pointer to client brochure list
		WRITE_HOOKS( cur, SUPPLIER, cur5 );		// pointer to current supplier
		
		// define entrant initial free cash (1 period wages or default minimum)
		v[5] = max( ( 1 + iota ) * VS( cur, "_D2e" ), 0 );// desired production
		v[6] = w2avg / VS( cur3, "_Atau" );		// unit cost
		v[7] = Phi1 + RND * ( Phi2 - Phi1 );	// draw from U(Phi1,Phi2)
		v[8] = max( v[5] * v[6], v[7] * NW2avg );
		
		// initial net worth allows financing initial capital and pay wages
		v[9] = ceil( Kavg * ( Phi1 + RND * ( Phi2 - Phi1 ) ) / m2 ) * m2;
												// desired capital
		v[10] = VS( cur3, "_p1" ) * v[9] / m2 + v[8];
		v[3] += v[10] * ( 1 - Deb20ratio );		// accumulated equity
		
		WRITES( cur, "_Kd", v[9] );				// initial capital desired
		WRITELS( cur, "_NW2", v[10], t - 1 );	// firm initial net worth
		WRITELS( cur, "_Deb2", v[10] * Deb20ratio, t - 1 );// firm initial debt
	
		++k;
	}
}

// update the firm ID to pointer map table
V( "updFirms2ptr" );

WRITE( "fires2exit", v[1] );					// register fires
WRITE( "quits2exit", v[2] );					// register quits
INCRS( PARENT, "cEntry", v[3] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[4] );					// account exit credits
INCR( "F2", k );								// update the number of firms

RESULT( k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A2" )
/*
Productivity of consumption-good sector
*/
RESULT( V( "Q2e" ) / V( "L2" ) )


EQUATION( "CPI" )
/*
Consumer price index
*/
RESULT( WHTAVE( "_p2", "_f2" ) )


EQUATION( "Deb2" )
/*
Total debt of consumption-good sector
*/
RESULT( SUM( "_Deb2" ) )


EQUATION( "Div2" )
/*
Total dividends paid by firms in consumption-good sector
*/

V( "Tax2" );									// ensure dividends are computed

RESULT( SUM( "_Div2" ) )


EQUATION( "F2" )
/*
Number of firms in consumption-good sector.
*/
RESULT( COUNT( "Firm2" ) )


EQUATION( "NW2" )
/*
Total net wealth (free cash) of firms in consumption-good sector
*/
RESULT( SUM( "_NW2" ) )


EQUATION( "Q2e" )
/*
Total effective output of firms in consumption-good sector
*/
RESULT( SUM( "_Q2e" ) )


EQUATION( "SIr" )
/*
Total real substitution investment in consumption-good sector
*/
// add up firms substitution investment and adjust to the machine-to-product ratio
RESULT( SUM( "_SI" ) / V( "m2" ) )	


EQUATION( "Tax2" )
/*
Total taxes paid by firms in consumption-good sector
*/
RESULT( SUM( "_Tax2" ) )


EQUATION( "W2" )
/*
Total wages paid by all firms in sector 2
*/
RESULT( SUM( "_W2" ) )							// add up firms paid wages


EQUATION( "dCPI" )
/*
Consumer price index inflation (change) rate
*/
RESULT( V( "CPI" ) / VL( "CPI", 1 ) - 1 )


/*============================= DUMMY EQUATIONS ==============================*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
