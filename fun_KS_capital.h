/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "MC1" )
/*
Market conditions index for entry in capital-good sector
*/
RESULT( log( VL( "NW1", 1 ) + 1 ) - log( VL( "Deb1", 1 ) + 1 ) )


EQUATION( "entryExit1" )
/*
Perform entry and exit of firms in the capital-good sector
*/

VS( PARENT, "GDP" );							// ensure markets are closed

double AtauMax = MAX( "_Atau" );				// best machine productivity
double BtauMax = MAX( "_Btau" );				// best productivity in sector 1
double Deb10ratio = V( "Deb10ratio" );			// bank finance to equity ratio
double Fstick = V( "Fstick" );					// stickiness in number of firms
double F1 = V( "F1" );							// current number of firms
double F10 = V( "F10" );						// initial number of firms
double F1max = V( "F1max" );					// max firms in sector 1
double F1min = V( "F1min" );					// min firms in sector 1
double NW1avg = WHTAVE( "_NW1", "_f1" );		// w. average wealth in sector 1
double Phi3 = V( "Phi3" );						// lower support for NW share
double Phi4 = V( "Phi4" );						// upper support for NW share
double alpha2 = V( "alpha2" );					// lower support for imitation
double beta2 = V( "beta2" );					// upper support for imitation
double mu1 = V( "mu1" );						// mark-up in sector 1
double m1 = V( "m1" );							// worker production scale
double n1 = V( "n1" );							// market participation period
double omicron = VS( PARENT, "omicron" );		// entry sensitivity to mkt cond.
double x2inf = VS( PARENT, "x2inf" );			// entry lower distrib. support
double x2sup = VS( PARENT, "x2sup" );			// entry upper distrib. support
double x5 = V( "x5" );							// entrant upper advantage
double w1avg = V( "w1avg" );					// average wage in sector 1

if ( false )
{
	
v[1] = v[2] = 0;								// exit credits/equity accum.

j = k = 0;										// best firm registers
i = 0;											// firm counter
h = F1;											// initial number of firms

vector < bool > quit( h, false );				// vector of firms' quit status

// mark bankrupt and market-share-irrelevant firms to quit the market
CYCLE( cur, "Firm1" )
{
	for ( v[3] = j = 0; j < n1; ++j )
		v[3] += VLS( cur, "_BC", j );			// n1 periods customer number
	
	if ( VS( cur, "_NW1" ) < 0 || v[3] == 0 )
	{
		quit[ i ] = true;						// mark for likely exit
		--h;									// one less firm
		
		if ( v[3] > j )							// best firm so far?
		{
			k = i;								// save firm index
			j = v[3];							// and customer number
		}
	}
	
	++i;
}	

i = j = 0;										// firm counters

// quit candidate firms exit, except the best one if all going to quit
CYCLE_SAFE( cur, "Firm1" )
{
	if ( quit[ i ] )
	{
		if ( h > 0 || i != k )					// firm must exit?
		{
			// account liquidation credit due to public, if any
			v[3] = VS( cur, "_NW1" ) - VS( cur, "_Deb1" );
			if ( v[3] > 0 )
				v[2] += v[3];					// accumulate exit credits
			else
			{
				cur1 = HOOKS( cur, BANK );		// exiting firm bank
				VS( cur1, "_BadDeb" );			// ensure reset in t
				INCRS( cur1, "_BadDeb", - v[3] );// accumulate bank losses
			}
			
			// leave supplier lists of sector 2 firms and bank
			DELETE( HOOKS( cur, BCLIENT ) );
			CYCLES( cur, cur1, "Client" )
				DELETE( HOOKS( cur1, BROCH ) );	// delete from client brochure list
				
			DELETE( cur );
			
			++j;								// count exits
		}
		else
			if ( h == 0 && i == k )				// best firm must get new equity
			{
				// new equity required
				v[4] = V( "NW10" ) * V( "PPI" ) + VS( cur, "_Deb1" ) - 
					   VS( cur, "_NW1" );
				v[1] += v[4];					// accumulate "entry" equity cost
				
				WRITES( cur, "_Deb1", 0 );		// reset debt
				INCRS( cur, "_NW1", v[4] );		// add new equity
			}
	}

	++i;
}

}

// compute the potential number of entrants
v[5] = VL( "MC1", 1 );
v[6] = ( v[5] == 0 ) ? 0 : V( "MC1" ) / v[5] - 1;// change in market conditions

k = ceil( F1 * ( ( 1 - omicron ) * uniform( x2inf, x2sup ) + 
				 omicron * min( max( v[6], x2inf ), x2sup ) ) );
				 
// apply return-to-the-average stickiness random shock to the number of entrants
k -= RND * Fstick * ( ( F1 - j ) / F10 - 1 ) * F10;

// ensure limits are enforced to the number of entrants
if ( F1 - j + k < F1min )
	k = F1min - F1 + j;

if ( F1 + k > F1max )
	k = F1max - F1 + j;

if ( false )
{

v[0] = k - j;									// net number of entrants

// add entrant firms (end of period, don't try to sell)
for ( ; k > 0; --k )
{
	cur = ADDOBJ( "Firm1" );					// add object, don't recalc in t
	i = INCR( "lastID1", 1 );					// firm ID
	ADDHOOKS( cur, FIRM1HK );					// add object hooks
	WRITES( cur, "_ID1", i );					// save firm ID
	WRITES( cur, "_t1ent", t );					// save time of entry
	WRITES( cur, "_BC", 1 );					// prevent early exit
	
	// select associated bank
	j = VS( FINMKTL1, "pickBank" );				// draw bank
	cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, j );// bank object
	WRITES( cur, "_bank1", j );
	WRITE_HOOKS( cur, BANK, cur1 );
	WRITE_1A_COUNTRYS( PARENT, bank1, i, j );
	
	cur2 = ADDOBJS( cur1, "Client1" );			// add to bank client list
	ADDHOOKS( cur2, CLIENTBHK );
	WRITES( cur2, "_IDc1", i );					// update object
	WRITE_HOOKS( cur2, FIRM1, cur );			// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur2 );			// pointer to bank client list
	
	// initial net wealth and debt
	v[3] = uniform( Phi3, Phi4 ) * NW1avg;		// fraction of average wealth
	v[1] += v[3] * ( 1 - Deb10ratio );			// account public entry equity
	
	WRITES( cur, "_NW1", v[3] );				// initial cash
	WRITES( cur, "_Deb1", v[3] * Deb10ratio );	// capital to borrow
	
	// initial technological & market conditions (imitation from best firm)
	v[4] = beta( alpha2, beta2 );				// draw from Beta(alpha,beta)
	v[5] = AtauMax * v[4] * ( 1 + x5 );			// fraction of top firm
	v[6] = beta( alpha2, beta2 );				// draw from Beta(alpha,beta)
	v[7] = BtauMax * v[6] * ( 1 + x5 );			// fraction of top firm
	v[8] = w1avg / ( v[7] * m1 );				// unit cost
	v[9] = ( 1 + mu1 ) * v[8];					// unit price
	
	WRITES( cur, "_Atau", v[5] );
	WRITES( cur, "_Btau", v[7] );
	WRITES( cur, "_c1", v[8] );
	WRITES( cur, "_p1", v[9] );
	
	// remove empty client instance
	cur3 = SEARCHS( cur, "Client" );
	DELETE( cur3 );
}

INCRS( PARENT, "cEntry", v[1] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[2] );					// account exit credits
INCR( "F1", v[0] );								// update the number of firms

//RESULT( v[0] )

}

h = F1max;										// max firms in sector 1

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm1" )							// scan operating firms
{
	int id = VS( cur, "_ID1" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}
	
for ( v[1] = v[2] = k = 0, i = 1; i <= h; ++i )	// scan all potential firms
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ i ] && ( ! DO_EXTS( PARENT, KScountry, ind_op1, i ) || 
						 DO_EXTS( PARENT, KScountry, ind_ee1, i ) ) )
	{
		// account liquidation credit due to public, if any
		v[3] = VS( firmLsd[ i ], "_Deb1" ) - VS( firmLsd[ i ], "_NW1" );
		if ( v[3] < 0 )
			v[2] -= v[3];
		
		// leave supplier lists of sector 2 firms and bank
		DELETE( HOOKS( firmLsd[ i ], BCLIENT ) );
		CYCLES( firmLsd[ i ], cur, "Client" )
			DELETE( HOOKS( cur, BROCH ) );		// delete from client brochure list
			
		DELETE( firmLsd[ i ] );
		opLsd[ i ] = false;
		
		--k;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ i ] && DO_EXTS( PARENT, KScountry, ind_ee1, i ) )
	{
		cur = ADDOBJL( "Firm1", t - 1 );		// add object (recompute in t)
		ADDHOOKS( cur, FIRM1HK );				// add object hooks
		WRITES( cur, "_ID1", i );				// save legacy id
		WRITES( cur, "_t1ent", t );				// save time of entry
		WRITELS( cur, "_BC", 1, t - 1 );			// prevent early exit
		
		// initial net wealth and debt
		v[3] = Phi3 + RND * ( Phi4 - Phi3 );	// draw from U(Phi3,Phi4)
		v[4] = v[3] * NW1avg;					// fraction of average wealth
		v[1] += v[4] * ( 1 - Deb10ratio );		// account public entry equity
		
		WRITELS( cur, "_NW1", v[4], t - 1 );	// initial cash
		WRITELS( cur, "_Deb1", v[4] * Deb10ratio, t - 1 );// capital to borrow
		
		// initial technological conditions (imitation from best firm)
		v[3] = beta( alpha2, beta2 );			// draw from Beta(alpha,beta)
		v[4] = AtauMax * v[3] * ( 1 + x5 );		// fraction of top firm
		v[5] = beta( alpha2, beta2 );			// draw from Beta(alpha,beta)
		v[6] = BtauMax * v[5] * ( 1 + x5 );		// fraction of top firm
		
		WRITELS( cur, "_Atau", v[4], t - 1 );
		WRITELS( cur, "_Btau", v[6], t - 1 );
		
		// select associated bank
		j = VS( FINMKTL1, "pickBank" );			// draw bank
		cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, j );// bank object
		WRITES( cur, "_bank1", j );
		WRITE_HOOKS( cur, BANK, cur1 );
		WRITE_1A_COUNTRYS( PARENT, bank1, i, j );
		
		cur2 = ADDOBJS( cur1, "Client1" );		// add to bank client list
		ADDHOOKS( cur2, CLIENTBHK );
		WRITES( cur2, "_IDc1", i );				// update object
		WRITE_HOOKS( cur2, FIRM1, cur );		// pointer back to client
		WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
		
		// remove empty client instance
		cur3 = SEARCHS( cur, "Client" );
		DELETE( cur3 );
		
		++k;
	}
}

INCRS( PARENT, "cEntry", v[1] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[2] );					// account exit credits

if ( k != 0 )
{
	INCR( "F1", k );							// update the number of firms
	INIT_TSEARCHT( "Firm1", i );				// redo turbo search indexing
}

RESULT( k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A1" )
/*
Productivity of capital-good sector
*/
RESULT( V( "Q1e" ) / ( V( "L1" ) * V( "m1" ) ) )


EQUATION( "Deb1" )
/*
Total debt of capital-good sector
*/
RESULT( SUM( "_Deb1" ) )


EQUATION( "Div1" )
/*
Total dividends paid by firms in capital-good sector
*/

V( "Tax1" );									// ensure dividends are computed

RESULT( SUM( "_Div1" ) )


EQUATION( "F1" )
/*
Number of firms in capital-good sector.
Seeds turbo search for capital-good firms.
*/

i = COUNT( "Firm1" );							// count existing firms
INIT_TSEARCHT( "Firm1", i );					// prepare turbo search (indexing)

RESULT( i )


EQUATION( "NW1" )
/*
Total net wealth (free cash) of firms in capital-good sector
*/
RESULT( SUM( "_NW1" ) )


EQUATION( "PPI" )
/*
Producer price index
*/
RESULT( WHTAVE( "_p1", "_f1" ) )


EQUATION( "Tax1" )
/*
Total taxes paid by firms in capital-good sector
*/
RESULT( SUM( "_Tax1" ) )


/*============================= DUMMY EQUATIONS ==============================*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
