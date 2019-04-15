/******************************************************************************

	FIRM2 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm2 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_Deb2max" )
/*
Prudential maximum bank debt of firm in consumer-good sector
*/

// maximum debt allowed to firm, considering net worth and operating margin
v[5] = VS( FINMKTL2, "Lambda" ) * max( VL( "_NW2", 1 ), 
									   VL( "_S2leg", 1 ) - VL( "_W2", 1 ) );
		   
// apply an absolute floor to maximum debt prudential limit
v[0] = max( v[5], VS( FINMKTL2, "LambdaMin" ) * VLS( CAPMKTL2, "PPIleg", 1 ) / 
			( ( 1 + VS( CAPMKTL2, "mu1" ) ) / VS( CAPMKTL2, "m1" ) ) );

RESULT( v[0] )
		

EQUATION( "_D2e" )
/*
Adaptive demand expectation of firm in consumer-good sector
*/

v[10] = VS( PARENT, "e0" );						// animal spirits parameter

// compute the 4-period demand moving average, balanced between then
// effective fulfilled demand and the consumer potential demand (orders)
for ( i = 1; i <= 4; ++i )
	v[ i ] = ( 1 - v[10] ) * VL( "_D2", i ) + v[10] * VL( "_D2p", i );

switch( ( int ) VS( GRANDPARENT, "flagExpect" ) )
{
	//  myopic expectations with 1-period memory
	case 0:
	default:
		v[0] = v[1];
		break;

	// myopic expectations with up to 4-period memory
	case 1:		
		v[11] = VS( PARENT, "e1" );				// weight of t-1 demand
		v[12] = VS( PARENT, "e2" );				// weight of t-2 demand
		v[13] = VS( PARENT, "e3" );				// weight of t-3 demand
		v[14] = VS( PARENT, "e4" );				// weight of t-4 demand
		
		for ( v[5] = v[6] = 0, i = 1; i <= 4; ++i )
			if ( v[i] > 0 )						// consider only periods with demand
			{
				v[5] += v[ 10 + i ] * v[ i ];
				v[6] += v[ 10 + i ];
			}
			
		v[0] = v[6] > 0 ? v[5] / v[6] : 0;		// rescale
		break;

	// accelerating GD expectations
	case 2:
		v[2] = max( v[2], 1 );					// floor to positive only
		
		v[0] = ( 1 + VS( PARENT, "e5" ) * ( v[1] - v[2] ) / v[2] ) * v[1];
		break;

	// 1st order adaptive expectations
	case 3:
		v[0] = CURRENT + VS( PARENT, "e6" ) * ( v[1] - v[2] );
		break;

	// extrapolative-accelerating expectations
	case 4:
		v[2] = max( v[2], 1 );					// floor to positive only
		
		v[0] = ( 1 + VS( PARENT, "e7" ) * ( v[1] - v[2] ) / v[2] + 
				 VS( PARENT, "e8" ) * VLS( GRANDPARENT, "dGDPleg", 1 ) ) * v[1];
		break;
}

RESULT( v[0] )


EQUATION( "_EI" )
/*
Effective expansion investment of firm in consumption-good sector
*/

V( "_Q2" );										// make sure production decided
V( "_supplier" );								// ensure supplier is selected
cur = HOOKS( HOOK( SUPPLIER ), FIRM1 );			// pointer to new supplier

v[1] = V( "_EId" );								// desired expansion investment

if ( v[1] == 0 )
	END_EQUATION( 0 );							// nothing to do

v[2] = V( "_cred2" );							// available credit
v[3] = V( "_NW2" );								// net worth (cash available)
v[4] = VS( PARENT, "m2" );						// machine output per period
v[5] = VS( cur, "_p1" );						// new machine price

v[6] = v[5] * v[1] / v[4];						// expansion investment cost

if ( v[6] <= v[3] - 1 )							// can invest with own funds?
{
	v[0] = v[1];								// expand as planned
	v[3] -= v[6];								// remove machines cost from cash
}
else
{
	if ( v[6] <= v[3] - 1 + v[2] )				// possible to finance all?
	{
		v[0] = v[1];							// expand as planned
		v[7] = v[8] = v[6] - v[3] + 1;			// finance the difference
		v[3] = 1;								// keep minimum cash
	}
	else										// credit constrained firm
	{
		// invest as much as the available finance allows, rounded to # machines
		v[0] = max( floor( ( v[3] - 1 + v[2] ) / v[5] ) * v[4], 0 );
		
		if ( v[0] == 0 )
			END_EQUATION( 0 );					// nothing to do

		v[7] = v[2];							// take all credit available
		v[8] = v[6] - v[3] + 1;					// desired credit
		v[3] = 1;								// keep minimum cash
	}
	
	update_debt2( p, v[8], v[7] );				// update firm debt
}

WRITE( "_NW2", v[3] );							// update the firm net worth

send_order( p, floor( v[0] / v[4] ) );			// send order to machine supplier

RESULT( v[0] )


EQUATION( "_EId" )
/*
Desired expansion investment of firm in consumption-good sector
*/

/////////////// TO REMOVE ////////////////
if ( V( "_t2ent" ) == t )
	END_EQUATION( 0 )							// slow down entry to sync with legacy
//////////////////////////////////////////

v[1] = V( "_Kd" );								// desired capital
v[2] = V( "_Kavb" );							// available capital stock
v[3] = VS( PARENT, "m2" );						// machine output per period

if ( v[2] < v[3] )								// no capital yet?
	END_EQUATION( v[1] );						// no growth threshold

// min rounded capital
v[4] = ceil( ( 1 + VS( PARENT, "kappaMin" ) ) * v[2] / v[3] ) * v[3];

if ( v[1] > v[4] )								// minimum capital reached?
{
	// max rounded capital
	v[6] = ceil( ( 1 + VS( PARENT, "kappaMax" ) ) * v[2] / v[3] ) * v[3];
	
	v[7] = min( v[1], v[6] );					// cap desired capital, if needed
	v[0] = max( ceil( ( v[7] - v[2] ) / v[3] ) * v[3], 0 );// rounded investment 
}
else
	v[0] = 0;									// no expansion investment

RESULT( v[0] )


EQUATION( "_Kavb" )
/*
Capital available after age scrapping for firm in consumption-good sector
*/

v[1] = V( "_Kd" );								// desired capital
v[2] = VL( "_K", 1 );							// existing capital stock
v[3] = VS( PARENT, "m2" );						// machine output per period

switch( ( int ) VS( GRANDPARENT, "flagScrap" ) )// old machines scrapping
{
	case 0:										// no scrapping without substitution
	default:
		END_EQUATION( v[2] );					// no scrapping
		
	case 1:										// scrap if not required
		if ( v[1] >= v[2] )						// all machines used?
			END_EQUATION( v[2] );				// no scrapping
		
		k = floor( ( v[2] - v[1] ) / v[3] );	// max machines to scrap
		k = j = min( k, floor( v[2] / v[3] ) - 1 );	// leave at least one machine
		break;
		
	case 2:
		k = j = floor( v[2] / v[3] ) - 1;		// scrap up to all but last machine
}

h = VS( PARENT, "eta" );						// technical life time of machines

CYCLE_SAFE( cur, "Vintage" )					// search from older vintages
{
	if ( VS( cur, "_tVint" ) > t - h )			// still in technical life?
		break;									// others are newer, stop
		
	i = VS( cur, "_nVint" );					// number of machines in vintage
	if ( i > j )								// more than needed?
	{
		i -= j;									// just reduce vintage
		WRITES( cur, "_nVint", i );
		
		j = 0;									// scrapping done
		break;
	}
	
	DELETE( cur );								// remove vintage from capital
	j -= i;										// update to do scrapping
}

RESULT( v[2] - ( k - j ) * v[3] )				// adjust capital after scrapping


EQUATION( "_Kd" )
/*
Desired capital stock of firm in consumption-good sector
*/

if ( V( "_life2cycle" ) == 0 )					// if fresh entrant
	END_EQUATION( CURRENT )						// keep initially desired capital
else
	// desired capital with slack
	v[0] = max( ( 1 + VS( PARENT, "iota" ) ) * V( "_D2e" ) - VL( "_Nleg", 1 ), 0 ) / 
		   VS( PARENT, "u" );
	
v[1] = VS( PARENT, "m2" );						// machine output per period

RESULT( ceil( v[0] / v[1] ) * v[1] )			// round up to m2 units


EQUATION( "_Q2" )
/*
Planned production for a firm in consumption-good sector
*/

v[1] = V( "_Q2d" );								// desired production

if ( v[1] == 0 )
	END_EQUATION( 0 );							// nothing to do

v[2] = V( "_cred2" );							// available credit
v[3] = VL( "_NW2", 1 );							// net worth (cash available)
v[4] = V( "_c2e" );								// expected unit cost
v[5] = VS( PARENT, "m2" );						// machine output per period

v[6] = v[1] * v[4];								// cost of desired production

if ( v[6] <= v[3] - 1 )							// firm can self-finance?
{
	v[0] = v[1];								// plan the desired output
	v[3] -= v[6];								// remove cost (wages) from cash
}
else
{
	if ( v[6] <= v[3] - 1 + v[2] )				// possible to finance all?
	{
		v[0] = v[1];							// plan the desired output
		v[7] = v[8] = v[6] - v[3] + 1;			// finance the difference
		v[3] = 1;								// keep minimum cash
	}
	else										// credit constrained firm
	{
		// produce as much as the available finance allows
		v[0] = max( ( v[3] - 1 + v[2] ) / v[4], 0 ); // positive production only
		v[0] = floor( v[0] / v[5] ) * v[5];		// round to the # of machines
		
		if ( v[0] == 0 )
			END_EQUATION( 0 );					// nothing to do

		v[7] = v[2];							// take all credit available
		v[8] = v[6] - v[3] + 1;					// desired credit
		v[3] = 1;								// keep minimum cash
	}
	
	update_debt2( p, v[8], v[7] );				// update firm debt
}

// provision for wage expenses
WRITE( "_NW2", v[3] );							// update the firm net worth

RESULT( v[0] )


EQUATION( "_Q2d" )
/*
Desired output of firm in consumption-good sector
*/

if ( V( "_life2cycle" ) == 0 )					// if fresh entrant
	v[0] = 0;									// not yet producing
else
	// desired production with slack, based on expectations, considering inventories
	// and limited to the available capital stock
	v[0] = min( max( ( 1 + VS( PARENT, "iota" ) ) * V( "_D2e" ) - VL( "_Nleg", 1 ), 0 ),
				V( "_Kavb" ) * VS( PARENT, "m2" ) );

RESULT( floor( v[0] ) )


EQUATION( "_SI" )
/*
Effective substitution investment of firm in consumption-good sector
*/

V( "_EI" );										// make sure expansion done

v[1] = V( "_SId" );								// desired substitution invest.

if ( v[1] == 0 )
	END_EQUATION( 0 );							// nothing to do

v[2] = V( "_cred2" );							// available credit
v[3] = V( "_NW2" );								// net worth (cash available)
v[4] = VS( PARENT, "m2" );						// machine output per period
v[5] = VS( HOOKS( HOOK( SUPPLIER ), FIRM1 ), "_p1" );// new machine price

v[6] = v[5] * v[1] / v[4];						// substitution investment cost

if ( v[6] <= v[3] - 1 )							// can invest with own funds?
{
	v[0] = v[1];								// substitute as planned
	v[3] -= v[6];								// remove machines cost from cash
}
else
{
	if ( v[6] <= v[3] - 1 + v[2] )				// possible to finance all?
	{
		v[0] = v[1];							// expand as planned
		v[7] = v[8] = v[6] - v[3] + 1;			// finance the difference
		v[3] = 1;								// keep minimum cash
	}
	else										// credit constrained firm
	{
		// invest as much as the available finance allows, rounded to # machines
		v[0] = max( floor( ( v[3] - 1 + v[2] ) / v[5] ) * v[4], 0 );
		
		if ( v[0] == 0 )
			END_EQUATION( 0 );					// nothing to do

		v[7] = v[2];							// take all credit available
		v[8] = v[6] - v[3] + 1;					// desired credit
		v[3] = 1;								// keep minimum cash
	}
	
	update_debt2( p, v[8], v[7] );				// update firm debt
}

WRITE( "_NW2", v[3] );							// update the firm net worth

send_order( p, floor( v[0] / v[4] ) );			// send order to machine supplier

RESULT( v[0] )


EQUATION( "_SId" )
/*
Desired substitution investment of firm in consumption-good sector
*/

v[1] = VL( "_w2avg", 1 );						// average firm wage
v[2] = VS( PARENT, "b" );						// max payback period
v[3] = VS( PARENT, "m2" );						// machine output per period

V( "_supplier" );								// ensure supplier is selected
cur = HOOKS( HOOK( SUPPLIER ), FIRM1 );			// pointer to new supplier

v[4] = VS( cur, "_p1" );						// new machine price
v[5] = VS( cur, "_Atau" );						// new machine productivity

v[0] = 0;										// investment accumulator
CYCLE( cur1, "Vintage" )						// search costlier vintages
{
	// calculate the payback period of replacing current vintage
	v[6] = v[1] / VS( cur1, "_Avint" ) - v[1] / v[5];// unit cost advantage of new
	if ( v[6] <= 0 )							// if not better, next vintage
		continue;
	
	v[7] = v[4] / v[3] / v[6];					// unit price over unit cost gain
	
	if ( v[7] <= v[2] )							// scrap vintage?
	{
		WRITES( cur1, "_RS", 1 );				// mark vintage to scrap
		v[0] += v[3] * VS( cur1, "_nVint" );	// real investment required
	}
}

RESULT( v[0] )


EQUATION( "_c2e" )
/*
Effective average unit cost for firm in consumption-good sector
*/

v[1] = V( "_Q2d" );								// desired production
v[2] = V( "_Kavb" );							// available capital stock
v[3] = VS( PARENT, "m2" );						// machine output per period
v[4] = VL( "_w2avg", 1 );						// average firm wage

if ( v[1] == 0 )								// nothing to produce?
	v[1] = v[2];								// just compute for all vintages

h = max( floor( v[2] / v[3] ) - ceil( v[1] / v[3] ), 0 );	// unused machines

j = v[0] = v[5] = 0;							// machine/cost/prod accumulators
CYCLE( cur, "Vintage" )							// choose vintages to use
{
	i = VS( cur, "_nVint" );					// number of machines in vintage
	
	if ( h >= i )								// none to be used in this vint.?
	{
		h -= i;									// less machines not to use
		continue;								// next vintage
	}
	
	j += i - h;									// add used machines
	v[6] = VS( cur, "_Avint" );					// vintage notional productivity
	v[0] += ( i - h ) * v[4] / v[6];			// add used machines cost
	v[5] += ( i - h ) * v[6];					// add productivities

	h = 0;										// no more machine not to use
}

if ( j == 0 )									// no machine?
{
	V( "_supplier" );							// ensure supplier is selected
	cur1 = HOOKS( HOOK( SUPPLIER ), FIRM1 );	// pointer to supplier
	
	j = 1;										// 1 notional machine
	v[6] = VS( cur1, "_Atau" );					// new machines productivity
	v[0] = v[4] / v[6];							// machine unit cost
	
	WRITE( "_A2p", v[6] );
}
else
	WRITE( "_A2p", v[5] / j );					// potential productivity

RESULT( v[0] / j / VL( "_s2avg", 1 ) )			// skill-adjusted avg. unit cost


EQUATION( "_cred2" )
/*
Bank credit available (new debt) to firm in consumer-good sector
Function called multiple times in single time step
*/

v[1] = V( "_Deb2" );							// current firm debt
v[2] = V( "_Deb2max" );							// maximum prudential credit

if ( v[2] > v[1] )								// more credit possible?
{
	v[0] = v[2] - v[1];							// potential free credit
	
	i = V( "_bank2" );							// firm's bank
	v[4] = V_1A_COUNTRYS( GRANDPARENT, TCfree2, i );// bank's available credit
	
	if ( v[4] > -0.1 )							// credit limit active
		v[0] = min( v[0], v[4] );				// take just what is possible
}
else
	v[0] = 0;									// no credit available

RESULT( v[0] )


EQUATION( "_mu2" )
/*
Mark-up of firm in consumption-good sector
*/

v[1] = VL( "_f2", 1 );							// past periods market shares
v[2] = VL( "_f2", 2 );
v[3] = VS( PARENT, "f2min" );					// market exit share threshold
v[4] = VL( "_Q2e", 1 );							// past periods production
v[5] = VL( "_Q2e", 2 );

// update mark-up only if not exiting and only under normal competition and 
// operating conditions
if ( v[1] > v[3] && v[2] > v[3] && v[4] > 0 && v[5] > 0 && 
	 ( ( v[1] > v[2] && v[4] > v[5] ) || ( v[1] < v[2] && v[4] < v[5] ) ) )
	v[0] = CURRENT * ( 1 + VS( PARENT, "upsilon" ) * ( ( v[1] - v[2] ) / v[2] ) );
else
	v[0] = CURRENT;

RESULT( v[0] )


EQUATION( "_supplier" )
/*
Selected machine supplier firm in the capital-good sector.
Also set firm 'hook' pointers to supplier firm object.
*/

cur = NULL;
v[1] = DBL_MAX;									// supplier price/cost ratio
CYCLE( cur1, "Brochure" )						// use brochures to find supplier
{
	cur2 = HOOKS( cur1, FIRM1 );				// pointer to supplier object	
	if ( cur2 != NULL )							// skip first empty object
	{
		// compare price to productivity ratios
		v[2] = VS( cur2, "_p1" ) / VS( cur2, "_Atau" );
		if ( v[2] < v[1] )						// best so far?
		{
			v[1] = v[2];						// save current best supplier
			v[0] = VS( cur2, "_ID1" );			// supplier ID
			cur = HOOKS( cur1, CLIENT );		// own entry on supplier list
			cur3 = cur1;						// best supplier brochure
		}
	}
}

// if supplier is found, simply update it, if not, draw a random one
if ( cur != NULL )
	WRITES( cur, "_tSel", t );					// update selection time
else											// no brochure received
{
	cur = RNDDRAW_FAIRS( CAPMKTL2, "Firm1" );	// draw new supplier
	v[0] = VS( cur, "_ID1" );
	
	cur2 = ADDOBJS( cur, "Client" );			// add object to new supplier
	ADDHOOKS( cur2, CLIENTHK );					// add object hooks
	WRITES( cur2, "_IDc", V( "_ID2" ) );		// update client ID
	WRITES( cur2, "_tSel", t );					// update selection time
	WRITE_HOOKS( cur2, FIRM2, p );				// and object pointer to client
	
	cur3 = ADDOBJ( "Brochure" );				// add brochure
	ADDHOOKS( cur3, BROCHHK );
	WRITES( cur3, "_IDs", v[0] );				// update supplier ID
	WRITE_HOOKS( cur3, FIRM1, cur );			// and pointer to supplier
	WRITE_HOOKS( cur3, CLIENT, cur2 );			// pointer to supplier client list
	WRITE_HOOKS( cur2, BROCH, cur3 );			// pointer to client brochure list
}

WRITE_HOOK( SUPPLIER, cur3 );					// pointer to current brochure

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_A2" )
/*
Productivity of firm in consumption-good sector
*/

i = V( "_L2" );

RESULT( i > 0 ? V( "_Q2" ) / i : 0 )


EQUATION( "_CI" )
/*
Canceled investment of firm in consumption-good sector
*/

cur = HOOK( SUPPLIER );							// pointer to current supplier
VS( HOOKS( cur, FIRM1 ), "_Q1e" );				// make sure supplier produced
h = VS( HOOKS( cur, CLIENT ), "_nCan" );		// canceled machine number
k = VS( HOOKS( cur, CLIENT ), "_tOrd" );		// time of canceled order

if ( k == t && h > 0 )
{	
	v[1] = VS( PARENT, "m2" );					// machine output per period
	v[2] = V( "_SI" ) / v[1];					// machines to substitute
	v[3] = V( "_EI" ) / v[1];					// machines to expand
	v[4] = VS( HOOKS( cur, FIRM1 ), "_p1" );	// machine price
	
	if ( h > v[2] )								// no space for substitution?
	{
		WRITE( "_SI", 0 );						// reset substitution investment
		WRITE( "_EI", ( v[3] - h + v[2] ) * v[1] );// remaining expansion inv.
	}
	else
		WRITE( "_SI", ( v[2] - h ) * v[1] );	// shrink substitution investm.

	INCR( "_NW2", v[4] * h );					// recover paid machines value
	
	v[0] = h * v[1];							// canceled investment
}
else
	v[0] = 0;

RESULT( v[0] )


EQUATION( "_L2d" )
/*
Labor demand of firm in consumption-good sector
*/

v[1] = VL( "_A2", 1 );							// previous period productivity

if ( v[1] == 0 )								// no production in t-1?
	v[1] = V( "_A2p" );							// potential productivity of
												// current machinery
RESULT( ceil( V( "_Q2" ) / v[1] ) )


EQUATION( "_K" )
/*
Capital employed by firm in consumption-good sector
*/

v[1] = VS( PARENT, "m2" );						// machine output per period
v[2] = V( "_SI" );								// substitution investment
v[3] = V( "_EI" );								// expansion investment
v[4] = V( "_CI" );								// canceled investment

// new machines delivered only if supplier has not canceled the order
if ( v[2] + v[3] > v[4] )
{
	h = floor( ( v[2] + v[3] - v[4] ) / v[1] );	// total number of new machines

	if ( h > 0 )								// new machines to install?
	{
		cur = ADDOBJ( "Vintage" );				// create new vintage
		WRITES( cur, "_Avint", 					// vintage productivity
				VS( HOOKS( HOOK( SUPPLIER ), FIRM1 ), "_Atau" ) );
		WRITES( cur, "_nVint", h );				// number of machines in vintage
		WRITES( cur, "_tVint", t );				// vintage build time
	}
}

if ( v[4] >= v[2] )								// if K to be subst. is canceled
	k = 0;
else
	k = floor( ( v[2] - v[4] ) / v[1] );		// number of machines to subst.

CYCLE_SAFE( cur, "Vintage" )					// search from older vintages
{
	if ( ! VS( cur, "_RS" ) )					// not market for scrapping?
		continue;
		
	WRITES( cur, "_RS", 0 );					// scrapping request treated
	
	if ( k == 0 )								// nothing else to scrap?
		continue;
	
	i = VS( cur, "_nVint" );					// number of machines in vintage
	if ( i > k )								// more than needed?
	{
		i -= k;									// just reduce vintage
		k = 0;									// scrapping done
		WRITES( cur, "_nVint", i );		
	}
	else
	{
		DELETE( cur );							// remove vintage from capital
		k -= i;									// update to do scrapping
	}
}

RESULT( SUM( "_nVint" ) * v[1] )				// installed real capital


EQUATION( "_N" )
/*
Inventories (unsold output) of firm in consumption-good sector
*/

VS( PARENT, "D2" );								// ensure demand is allocated

RESULT( CURRENT + V( "_Q2e" ) - V( "_D2" ) )


EQUATION( "_Pi2" )
/*
Profit of firm in consumption-good sector
*/

v[1] = V( "_S2" ) - V( "_W2" );					// gross operating margin
v[2] = VS( FINMKTL2, "rD" ) * VL( "_NW2", 1 );	// financial income

// firm effective interest rate on debt
v[3] = VS( FINMKTL2, "rDeb" ) * ( 1 + ( V( "_qc2" ) - 1 ) * VS( FINMKTL2, "kB" ) ); 

v[4] = v[3] * VL( "_Deb2", 1 );					// interest to pay

RESULT( v[1] + v[2] - v[4] )					// firm profits before taxes


EQUATION( "_Q2e" )
/*
Effective output of firm in consumption-good sector
*/
RESULT( min( min( V( "_Q2" ), V( "_Q2p" ) ), floor( V( "_K" ) * V( "_s2avg" ) ) ) )


EQUATION( "_S2" )
/*
Sales of firm in consumption-good sector
*/

VS( PARENT, "D2" );								// ensure demand is allocated

RESULT( V( "_p2" ) * V( "_D2" ) )


EQUATION( "_Tax2" )
/*
Tax paid by firm in consumption-good sector
Also updates final net wealth on period
*/

v[1] = V( "_Pi2" );								// firm profit in period
v[2] = VS( GRANDPARENT, "tr" );					// tax rate

if ( v[1] > 0 )									// profits?
{
	v[5] = V( "_Kavb" );						// available capital in period
	
	v[0] = v[1] * v[2];							// tax to government
	
	// pay bonus to workers only if firm has above-average profit rate
	if ( v[5] > 0 && v[1] / v[5] > VLS( PARENT, "Pi2rateAvg", 1 ) ) 
		v[3] = VS( LABMKTL2, "psi6" ) * ( v[1] - v[0] );
	else
		v[3] = 0;
	
	v[4] = VS( PARENT, "d2" ) * ( v[1] - v[0] - v[3] );// shareholders dividend 
}
else
	v[0] = v[3] = v[4] = 0;						// no tax/bonus/divid. on losses

WRITE( "_B2", v[3] );							// save period bonus
WRITE( "_Div2", v[4] );							// save period dividends

// compute free cash flow
v[6] = v[1] - v[0] - v[3] - v[4];

// remove from net wealth the provision for wages
v[7] = INCR( "_NW2", V( "_Q2" ) * V( "_c2e" ) );

if ( v[6] < 0 )									// must finance losses?
{
	if ( v[7] >= - v[6] + 1 )					// can cover losses with reserves?
		INCR( "_NW2", v[6] );					// draw from net wealth
	else
	{
		v[8] = V( "_cred2" );					// available credit
		v[9] = - v[6] - v[7] + 1;				// desired finance
		
		if ( v[8] >= v[9] )						// can finance losses?
		{
			update_debt2( p, v[9], v[9] );		// finance all
			WRITE( "_NW2", 1 );					// minimum net wealth
		}
		else
		{
			update_debt2( p, v[9], v[8] );		// take what is possible
			INCR( "_NW2", v[6] - v[8] );		// let negative NW (bankruptcy)
		}					
	}
}
else											// pay debt with available cash
{
	v[10] = V( "_Deb2" );						// current debt
	
	if ( v[10] > 0 )							// has debt?
	{
		if ( v[6] > v[10] )						// can repay all debt and more
		{
			update_debt2( p, 0, - v[10] );		// zero debt
			INCR( "_NW2", v[6] - v[10] );		// save the rest
		}
		else
			update_debt2( p, 0, - v[6] );		// repay part of debt
	}
	else
		INCR( "_NW2", v[6] );					// save all
}

RESULT( v[0] )


EQUATION( "_p2" )
/*
Price of good of firm in consumption-good sector
*/
RESULT( ( 1 + V( "_mu2" ) ) * V( "_c2e" ) )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "_A2p", "" )
/*
New workers potential productivity for firm in consumption-good sector
Updated in '_c2e'
*/

EQUATION_DUMMY( "_B2", "" )
/*
Bonus paid by firm in consumption-good sector
Updated in '_Tax2'
*/

EQUATION_DUMMY( "_D2", "D2" )
/*
Demand fulfilled by firm in consumption-good sector
Updated in 'D2'
*/

EQUATION_DUMMY( "_D2p", "D2" )
/*
Potential demand received by firm in consumption-good sector
Updated in 'D2'
*/

EQUATION_DUMMY( "_Deb2", "" )
/*
Stock of bank debt of firm in consumption-good sector
Updated in '_Q2', '_EI', '_SI', '_Pi2' and '_Tax2'
*/

EQUATION_DUMMY( "_Div2", "" )
/*
Dividends paid by firm in consumption-good sector
Updated in '_Tax2'
*/

EQUATION_DUMMY( "_NW2", "" )
/*
Net wealth (free cash) of firm in consumption-good sector
Updated in '_Q2', '_EI', '_SI' and '_Tax2'
*/

EQUATION_DUMMY( "_cred2c", "" )
/*
Credit constraint for firm in consumption-good sector
Updated in '_Q2', '_EI' and '_SI'
*/

EQUATION_DUMMY( "_l2", "D2" )
/*
Unfilled demand of firm in consumption-good sector
Updated in 'D2'
*/
