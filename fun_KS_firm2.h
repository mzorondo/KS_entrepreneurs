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
v[5] = VS( FINSECL2, "Lambda" ) * max( VL( "_NW2", 1 ), 
									   VL( "_S2", 1 ) - VL( "_W2", 1 ) );
		   
// apply an absolute floor to maximum debt prudential limit
v[0] = max( v[5], VS( FINSECL2, "LambdaMin" ) * VLS( CAPSECL2, "PPI", 1 ) / 
			( ( 1 + VS( CAPSECL2, "mu1" ) ) / VS( CAPSECL2, "m1" ) ) );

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
				 VS( PARENT, "e8" ) * VLS( GRANDPARENT, "dGDP", 1 ) ) * v[1];
		break;
}

RESULT( v[0] )


EQUATION( "_E" )
/*
Effective competitiveness of a firm in sector 2, considering the price, 
unfilled demand and the quality of the product for the consumer
*/

if ( V( "_life2cycle" ) == 0 )
	END_EQUATION( VLS( PARENT, "Eavg", 1 ) );	// non-producing entrant

v[10] = VS( PARENT, "omega1" );					// competitiveness weights
v[11] = VS( PARENT, "omega2" );
v[12] = VS( PARENT, "omega3" );

if ( VS( GRANDPARENT, "flagCompetEq") == 2 )	// use rescaled weights?
{
	v[1] = VS( PARENT, "p2min" );
	v[2] = VS( PARENT, "p2max" );
	v[3] = VLS( PARENT, "l2min", 1 );
	v[4] = VLS( PARENT, "l2max", 1 );
	v[5] = VS( PARENT, "q2min" );
	v[6] = VS( PARENT, "q2max" );

	// rescaled to [0,1] price
	v[7] = v[2] > v[1] ? ( V( "_p2" ) - v[1] ) / ( v[2] - v[1] ) : 0;
	// rescaled to [0,1] unfilled demand in past period
	v[8] = v[4] > v[3] ? ( VL( "_l2", 1 ) - v[3] ) / ( v[4] - v[3] ) : 0;
	// rescaled to [0,1] quality
	v[9] = v[6] > v[5] ? ( V( "_q2" ) - v[5] ) / ( v[6] - v[5] ) : 0;

	// competitivity rescaled to [0,1]
	v[0] = ( v[10] + v[11] - v[10] * v[7] - v[11] * v[8] + v[12] * v[9] ) / 
		   ( v[10] + v[11] + v[12] );
}
else											// no: just so simple normaliz.
{
	v[0] = - v[10] * V( "_p2" ) / VS( PARENT, "p2avg" )
		   - v[11] * VL( "_l2", 1 ) / VLS( PARENT, "l2avg", 1 )
		   + v[12] * V( "_q2" ) / VS( PARENT, "q2avg" );
}

RESULT( v[0] )


EQUATION( "_EI" )
/*
Effective expansion investment of firm in consumption-good sector
*/

V( "_Q2" );										// make sure production decided
V( "_supplier" );								// ensure supplier is selected
cur = HOOKS( HOOK( SUPPL ), FIRM1 );			// pointer to new supplier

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

CYCLE_SAFE( cur, "Vint" )						// search from older vintages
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
	v[0] = max( ( 1 + VS( PARENT, "iota" ) ) * V( "_D2e" ) - VL( "_N", 1 ), 0 ) / 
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
v[4] = V( "_c2" );								// expected unit cost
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
	v[0] = min( max( ( 1 + VS( PARENT, "iota" ) ) * V( "_D2e" ) - VL( "_N", 1 ), 0 ),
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
v[5] = VS( HOOKS( HOOK( SUPPL ), FIRM1 ), "_p1" );// new machine price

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
cur = HOOKS( HOOK( SUPPL ), FIRM1 );			// pointer to new supplier

v[4] = VS( cur, "_p1" );						// new machine price
v[5] = VS( cur, "_Atau" );						// new machine productivity

v[0] = 0;										// investment accumulator
CYCLE( cur1, "Vint" )							// search costlier vintages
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
		v[3] = VS( LABSUPL2, "psi6" ) * ( v[1] - v[0] );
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
v[7] = INCR( "_NW2", V( "_Q2" ) * V( "_c2" ) );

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


EQUATION( "_c2" )
/*
Average unit cost for firm in consumption-good sector
*/

v[1] = V( "_Q2d" );								// desired production
v[2] = V( "_Kavb" );							// available capital stock
v[3] = VS( PARENT, "m2" );						// machine output per period
v[4] = VL( "_w2avg", 1 );						// average firm wage

if ( v[1] == 0 )								// nothing to produce?
	v[1] = v[2];								// just compute for all vintages

h = max( floor( v[2] / v[3] ) - ceil( v[1] / v[3] ), 0 );// unused machines

j = v[0] = v[5] = 0;							// machine/cost/prod accumulators
CYCLE( cur, "Vint" )							// choose vintages to use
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
	cur1 = HOOKS( HOOK( SUPPL ), FIRM1 );		// pointer to supplier
	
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
	
	cur = HOOK( BANK );							// firm's bank
	v[3] = VS( cur, "_TC2free" );				// bank's available credit
	
	if ( v[3] > -0.1 )							// credit limit active
		v[0] = min( v[0], v[3] );				// take just what is possible
}
else
	v[0] = 0;									// no credit available

RESULT( v[0] )


EQUATION( "_dL2d" )
/*
Expected incremental labor demand of firm in consumption-good sector for the 
period
Consider current technology productivity and public skills for expansion
and current productivity for contractions
May be different from the effective change in employed labor due to the 
detailed firing and hiring processes that consider individual skills of workers
*/

i = V( "_life2cycle" );								// entrant firm state
v[1] = V( "_dQ2d" );								// incremental production

if ( i == 0 || v[1] > 0 )							// entrant or growing/hiring?
	v[0] = v[1] / V( "_A2p" );						// yes:use expected productivity
else
	v[0] = v[1] / VL( "_A2e", 1 );					// no: use past productivity

// fire all but not more
v[0] = floor( max( v[0], i == 0 ? 0 : - VL( "_L2", 1 ) ) );

RESULT( v[0] )


EQUATION( "_f2" )
/*
Market share of firm in consumption-good sector
It is computed using a replicator equation over the relative competitiveness 
of the firm.
*/

if ( V( "_life2cycle" ) == 0 )
	END_EQUATION( 0 );							// non-producing entrant

// replicator equation					
v[0] = VL( "_f2", 1 ) * ( 1 + VS( PARENT, "chi" ) * 
						  ( V( "_E" ) / VS( PARENT, "Eavg" ) - 1 ) );

// limit to 1 (upper) and slightly below (multi-period) exit threshold
// to ensure firm sells production before leaving the market
RESULT( max( min( v[0], 1 ), 0.99 * VS( PARENT, "f2min" ) / VS( PARENT, "n2" ) ) )


EQUATION( "_fires2" )
/*
Apply the appropriate firing rule to firms in consumption-good sector
Firing is done using the information of the potential productivity of
each worker
*/

v[0] = 0;										// workers to fire

if ( V( "_life2cycle" ) > 0 )					// operating firm?
{
	v[1] = max( V( "_Q2pe" ) - V( "_Q2d" ), 0 );// expected extra capacity

	// check if would fire too many workers because of scaling (# of "modules")
	v[2] = VS( LABSUPL2, "Lscale" ) * VL( "_A2e", 1 );
												// prod.-adjusted module size
	v[1] /= v[2];		 						// # of modules to fire
	v[1] = floor( v[1] ) * v[2];				// rounded down capacity shrink
	
	// pick the appropriate firing rule
	int fRule = V( "_postChg" ) ? VS( GRANDPARENT, "flagFireRuleChg" ) : 
								   VS( GRANDPARENT, "flagFireRule" );
	switch ( fRule )
	{
		case 0:									// never fire (exc. retirement)
		case 1:									// never fire with sharing
		default:
			v[0] = 0;
			break;
		case 2:									// only fire if firm downsizing
			// production being reduced and extra capacity is expected?
			if ( V( "_dQ2d" ) < 0 && v[1] > 0 )	// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
			else
				v[0] = 0;
			break;
		case 3:									// only fire if firm at losses
			// production being reduced and extra capacity is expected?
			if ( VL( "_Pi2", 1 ) < 0 && v[1] > 0 )	// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
			else
				v[0] = 0;
			break;
		case 4:									// fire if payback is achieved
			// fire negative payback workers
			v[0] = fire_workers( p, MODE_PBACK, v[1], &v[2] );
			break;
		case 5:									// fire when contract ends
			// fire all workers with finished contracts
			v[0] = fire_workers( p, MODE_ALL, v[1], &v[2] );
			break;
		case 6:									// reg. 5 until t=T, then reg. Y
			// fire non needed, non stable workers
			v[0] = fire_workers( p, MODE_IPROT, v[1], &v[2] );
			break;
	}
}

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


EQUATION( "_postChg" )
/*
Evaluate the type of the firm in consumption-good sector in terms of the 
reform implemented in t=TregChg
. If type is 0, firm is of pre-change type (all firms before t=TregChg)
. If type is 1, firm is of post-change type
After t=TregChg, all entrant firms are of post-change type until the joint
market share of post-change firms reach sCritChg, after that the probability
of a entrant be of the post-change type in time t is equal to the joint share
of post-change firms in time t-1
If TregChg is 0, there is no change
*/

if ( CURRENT == 1 )								// already of changed type?
	END_EQUATION( 1 );							// keep
	
i = VS( GRANDPARENT, "TregChg" );				// time for regime change
if ( i == 0 || t < i )							// before regime change?
{
	END_EQUATION( 0 );							// it's pre-change type
}
else
{
	if ( VS( GRANDPARENT, "flagAllFirmsChg" ) )	// all firms change at once?
	{
		END_EQUATION( 1 );						// it's post-change type
	}
	else
	{
		if ( V( "_life2cycle" ) > 0 )			// not an entrant?
			END_EQUATION( CURRENT );			// keep
	}
}

if ( ! VLS( PARENT, "f2critChg", 1 ) )			// critical threshold not met?
	// use fixed proportion of types
	v[0] = RND < VS( PARENT, "ent2HldShr" ) ? 1 : 0;
else
{
	// draw probability floor
	v[1] = max( VLS( PARENT, "f2posChg", 1 ), VS( PARENT, "f2minPosChg" ) );
	v[0] = RND < v[1] ? 1 : 0;					// draw type according distrib.
}

RESULT( v[0] )


EQUATION( "_q2" )
/*
Product quality of a firm in consumption-good sector
Equal to the average of the log tenure skills of workers
*/

v[0] = i = 0;									// accumulators
CYCLE_EXT( its, extFirm2, workers )				// run through all employees
{
	v[0] += VS( its->ptr, "_sT" );
	i++;
}

RESULT( i > 0 ? v[0] / i : 1 )


EQUATION( "_supplier" )
/*
Selected machine supplier by firm in consumption-good sector
Also set firm 'hook' pointers to supplier firm object
*/

cur = NULL;
v[1] = DBL_MAX;									// supplier price/cost ratio
CYCLE( cur1, "Broch" )							// use brochures to find supplier
{
	cur2 = HOOKS( cur1, FIRM1 );				// pointer to supplier object	
	if ( cur2 != NULL )							// skip first empty object
	{
		// compare price to productivity ratios
		v[2] = VS( cur2, "_p1" ) / VS( cur2, "_Atau" );
		if ( v[2] < v[1] )						// best so far?
		{
			v[1] = v[2];						// save current best supplier
			i = VS( cur2, "_ID1" );				// supplier ID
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
	cur = RNDDRAW_FAIRS( CAPSECL2, "Firm1" );	// draw new supplier
	i = VS( cur, "_ID1" );
	
	cur2 = ADDOBJS( cur, "Cli" );			// add object to new supplier
	ADDHOOKS( cur2, CLIHK );					// add object hooks
	WRITES( cur2, "_IDc", V( "_ID2" ) );		// update client ID
	WRITES( cur2, "_tSel", t );					// update selection time
	WRITE_HOOKS( cur2, FIRM2, p );				// and object pointer to client
	
	cur3 = ADDOBJ( "Broch" );					// add brochure
	ADDHOOKS( cur3, BROCHHK );
	WRITES( cur3, "_IDs", v[0] );				// update supplier ID
	WRITE_HOOKS( cur3, FIRM1, cur );			// and pointer to supplier
	WRITE_HOOKS( cur3, CLIENT, cur2 );			// pointer to supplier client list
	WRITE_HOOKS( cur2, BROCH, cur3 );			// pointer to client brochure list
}

WRITE_HOOK( SUPPL, cur3 );						// pointer to current brochure

RESULT( i )


EQUATION( "_w2o" )
/*
Wage offer to workers in queue of firm in consumption-good sector
*/

if ( V( "_dL2d" ) <= 0 )						// nobody to hire?
{
	EXEC_EXT( extFirm2, candidates, clear );	// clear existing applic. queue
	END_EQUATION( VLS( PARENT, "w2oAvg", 1 ) );	// minimum pro-forma offer
}
	
h = V( "_life2cycle" );							// firm status

if ( VS( GRANDPARENT, "flagHeterWage" ) == 0 )	// centralized wage setting?
	v[0] = VS( LABSUPL2, "wCent" );				// single wage centrally defined
else
{
	// handle different wage offer strategies
	int wOffer = V( "_postChg" ) ? VS( GRANDPARENT, "flagWageOfferChg" ) : 
									VS( GRANDPARENT, "flagWageOffer" );
	if ( wOffer == 0 )							// wage premium mode?
	{
		if ( h == 0 )							// if entrant
			v[0] = VLS( PARENT, "w2oAvg", 1 );	// use market average as base
		else
			v[0] = CURRENT;
		
		switch ( ( int ) VS( GRANDPARENT, "flagWagePremium" ) )
		{										// define wage premium type
			case 0:								// no premium
			default:
				break;
			
			case 1:								// indexed premium (WP1)
				v[1] = VS( LABSUPL2, "psi1" );	// inflation adjust. parameter
				v[2] = VS( LABSUPL2, "psi2" );	// general prod. adjust. param.
				v[3] = VS( LABSUPL2, "psi3" );	// unemploym. adjust. parameter
				v[4] = VS( LABSUPL2, "psi4" );	// firm prod. adjust. parameter
				v[11] = VS( LABSUPL2, "psi5" );	// firm vacancy booster param.
				v[5] = VLS( PARENT, "dCPI", 1 );// inflation variation
				v[6] = VLS( GRANDPARENT, "dA", 1 );// general productivity var.
				v[7] = VLS( LABSUPL2, "dUe", 1 );// unemployment variation
				// notional productivity variation (firm), consider entrants
				v[8] = ( h == 0 ) ? 0 : VL( "_dA2", 1 );
				// negative product. floor?
				if ( VS( GRANDPARENT, "flagNegProdWage" ) == 1 )
					v[8] = max( 0, v[8] );		// apply limit if enabled
				v[12] = VL( "_L2vac", 1 );		// previous vacancy rate
				
				// make sure total productivity effect is bounded to 1
				if ( ( v[2] + v[4] ) > 1 )
					v[2] = max( 1 - v[4], 0 );	// adjust general prod. effect

				v[0] *= 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] + 
						v[4] * v[8] + v[11] * v[12];
				break;

			case 2:								// endogenous mechanism (WP2)
				v[9] = VLS( PARENT, "w2oAvg", 1 );
				if ( v[0] != 0 )				// valid  offer last period?
					v[0] *= 1 + max( v[9] / v[0] - 1, 0 );
				else							// no: use market average
					v[0] = VLS( PARENT, "w2oAvg", 1 );
				break;
		}
	}
	else		
	{											// lowest wage mode
		VS( LABSUPL2, "applAvg" );				// ensure applications are done
		k = VS( LABSUPL2, "Lscale" );			// labor scaling
		j = ceil( V( "_dL2d" ) * ( 1 + VS( LABSUPL2, "theta" ) ) / k );
												// number of workers (scaled)
		// sort firm's candidate list according to the defined strategy
		int hOrder = V( "_postChg" ) ? VS( GRANDPARENT, "flagHireOrder2Chg" ) : 
										VS( GRANDPARENT, "flagHireOrder2" );
		order_workers( hOrder, & P_EXT( extFirm2 ) -> candidates );

		// search candidates set (increasing wage requests) for enough workers
		i = 0;									// workers counter
		v[0] = 0;								// highest wage found
		CYCLE_EXT( its, extFirm2, candidates )	// run over enough candidates
		{
			if ( its->attr1 > v[0] )			// new high wage request?
				v[0] = its->attr1;				// i-th worker wage
				
			if ( ++i >= j )
				break;							// stop when enough workers
		}
		
		if ( v[0] == 0 )						// no worker in queue
			v[0] = CURRENT;						// keep current offer
	}
}

// check for abnormal change
v[13] = VS( LABSUPL2, "wCap" );					// wage cap multiplier
if ( h > 0 && v[13] > 0 )
{
	v[14] = v[0] / CURRENT;						// calculate multiple
	v[15] = v[14] < 1 ? 1 / v[14] : v[14];
	if ( v[15] > v[13] )						// explosive change?
	{
		v[16] = v[0];
		v[0] = v[14] < 1 ? CURRENT / v[13] : CURRENT * v[13];
		LOG( "\n Large wage change (t=%d/firm2=%d): wo2=%.2lf->%.2lf (%.1lfx) cap=%.2lf",
			 t, ( int ) V( "_ID2" ), CURRENT, v[16], v[15], v[0] );
	}
}

// check if non-entrant firm is able to pay wage
if ( h > 0 )
{
	v[10] = VL( "_p2", 1 ) * VL( "_A2e", 1 );	
												// max wage for minimum markup
	if ( v[10] > 0 && v[0] > v[10] )			// over max?
		v[0] = v[10];
	else
		if ( v[10] <= 0 )						// max can't be calculated?
			v[0] = min( v[0], CURRENT );		// limit to current
}

// under unemployment benefit or minimum wage? Adjust if necessary
v[0] = max( v[0], max( VS( LABSUPL2, "wU" ), VS( LABSUPL2, "wMinPol" ) ) );

// save offer in global offers set
setElem offer = { .ID = ( int ) V( "_ID2" ), .ptr = p, 
				  .attr1 = v[0], .attr2 = VL( "_L2", 1 ) };
EXEC_EXTS( GRANDPARENT, country, firms2wo, push_back, offer );

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_A2" )
/*
Productivity of firm in consumption-good sector
*/

i = V( "_L2" );

RESULT( i > 0 ? V( "_Q2" ) / i : 0 )


EQUATION( "_A2e" )
/*
Labor effective potential productivity for firm in consumption-good sector
*/

if ( t == 1 )									// handle initial condition
	END_EQUATION( CURRENT );

v[1] = V( "_L2" );								// effective number of workers
v[2] = V( "_Q2p" );								// effective capacity

if ( v[1] == 0 || v[2] == 0 )					// invalid data?
	v[0] = V( "_A2p" );							// new workers productivity
else
	v[0] = v[2] / v[1];							// calculate new

RESULT( v[0] )


EQUATION( "_CI" )
/*
Canceled investment of firm in consumption-good sector
*/

cur = HOOK( SUPPL );							// pointer to current supplier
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


EQUATION( "_JO2" )
/*
Open job positions for a firm in consumption-good sector
It doesn't consider quits (to be replaced) in current period
*/

v[1] = V( "_dL2d" );							// labor demand change
v[2] = VS( LABSUPL2, "theta" );					// extra workers factor

// firm current net demand for workers plus slack (s) scaled and rounded up
RESULT( max( 0, ceil( v[1] * ( 1 + v[2] ) ) ) )


EQUATION( "_K" )
/*
Capital employed by firm in consumption-good sector
*/

v[1] = VS( PARENT, "m2" );						// machine output per period
v[2] = V( "_SI" );								// substitution investment
v[3] = V( "_EI" );								// expansion investment
v[4] = V( "_CI" );								// canceled investment
v[5] = VS( GRANDPARENT, "flagWorkerSkProd" );	// how skills affect product.?

// new machines delivered only if supplier has not canceled the order
if ( v[2] + v[3] > v[4] )
{
	h = floor( ( v[2] + v[3] - v[4] ) / v[1] );	// total number of new machines

	if ( h > 0 )								// new machines to install?
	{
		cur = ADDOBJ( "Vint" );					// create new vintage
		WRITE_HOOK( TOPVINT, cur );				// save pointer to top vintage
		
		cur1 = HOOKS( HOOK( SUPPL ), FIRM1 );	// pointer to supplier
		WRITES( cur, "_IDvint", VNT( t, VS( cur1, "_ID1" ) ) );// vintage ID
		WRITES( cur, "_Avint", VS( cur1, "_Atau" ) );// vintage productivity
		WRITES( cur, "_nVint", h );				// number of machines in vintage
		WRITES( cur, "_tVint", t );				// vintage build time
		
		cur2 = SEARCHS( cur, "Wrk2" );			// remove empty instance
		DELETE( cur2 );
	}
}

if ( v[4] >= v[2] )								// if K to be subst. is canceled
	k = 0;
else
	k = floor( ( v[2] - v[4] ) / v[1] );		// number of machines to subst.

j = t + 1;										// oldest vintage so far
h = 0;											// oldest vintage ID

CYCLE_SAFE( cur, "Vint" )						// search from older vintages
{
	if ( VS( cur, "_RS" ) )						// market for scrapping?
	{
		WRITES( cur, "_RS", 0 );				// scrapping request treated
		
		if ( k > 0 )							// more to scrap?
		{
			i = VS( cur, "_nVint" );			// number of machines in vintage
			if ( i > k )						// more than needed?
			{
				i -= k;							// just reduce vintage
				k = 0;							// scrapping done
				WRITES( cur, "_nVint", i );		
			}
			else
			{
				// move all workers from this vintage to the newest
				CYCLE_EXT( its, extFirm2, workers )// run over all firm's workers
					if ( HOOKS( its->ptr, VINT ) == cur )// vintage being removed?
						update_worker_vintage( its->ptr );// replace by new vintage
				
				DELETE( cur );					// remove vintage from capital
				k -= i;							// update to do scrapping
				
				continue;						// don't consider for old vintage
			}
		}
	}
	
	i = VS( cur, "_tVint" );					// time of vintage install
	if ( i < j )								// oldest so far?
	{
		j = i;
		h = VS( cur, "_IDvint" );				// save oldest
	}
}

WRITE( "_oldVint", h );

RESULT( SUM( "_nVint" ) * v[1] )				// installed real capital


EQUATION( "_L2" )
/*
Effective (absolute) number of workers for firm in consumption-good sector
Result is scaled according to the defined scale
*/

VS( PARENT, "hires2" );							// make sure hiring done

RESULT( EXEC_EXT( extFirm2, workers, size ) * VS( LABSUPL2, "Lscale" ) )


EQUATION( "_L2d" )
/*
Labor demand of firm in consumption-good sector
*/

v[1] = VL( "_A2", 1 );							// previous period productivity

if ( v[1] == 0 )								// no production in t-1?
	v[1] = V( "_A2p" );							// potential productivity of
												// current machinery
RESULT( ceil( V( "_Q2" ) / v[1] ) )


EQUATION( "_L2u" )
/*
Labor utilization (demanded/employed) for firm in consumption-good sector
*/

v[1] = V( "_L2d" );								// employer total labor demand
v[2] = V( "_L2" );								// effective number of workers

if ( v[2] > v[1] && v[2] != 0 )					// adjust for excess workers?
	v[0] = v[1] / v[2];
else
	v[0] = 1;

RESULT( v[0] )


EQUATION( "_L2vac" )
/*
Net vacancy rate of labor (unfilled positions over labor employed) for firm in
consumption-good sector
*/

v[1] = V( "_L2" );								// current number of workers
v[2] = V( "_JO2" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


EQUATION( "_N" )
/*
Inventories (unsold output) of firm in consumption-good sector
*/

VS( PARENT, "D2" );								// ensure demand is allocated

RESULT( CURRENT + V( "_Q2e" ) - V( "_D2" ) )


EQUATION( "_Pi2rate" )
/*
Profit rate (profits over capital) of firm in consumption-good sector
*/

v[1] = V( "_Kavb" );							// available capital

RESULT( v[1] > 0 ? V( "_Pi2" ) / v[1] : 0 )		// ignore no capital firms


EQUATION( "_Pi2" )
/*
Profit of firm in consumption-good sector
*/

v[1] = V( "_S2" ) - V( "_W2" );					// gross operating margin
v[2] = VS( FINSECL2, "rD" ) * VL( "_NW2", 1 );	// financial income

// firm effective interest rate on debt
v[3] = VLS( FINSECL2, "rDeb", 1 ) * ( 1 + ( VL( "_qc2", 1 ) - 1 ) * 
	   VS( FINSECL2, "kB" ) ); 

v[4] = v[3] * VL( "_Deb2", 1 );					// interest to pay

RESULT( v[1] + v[2] - v[4] )					// firm profits before taxes


EQUATION( "_Q2e" )
/*
Effective output of firm in consumption-good sector
*/
RESULT( min( min( V( "_Q2" ), V( "_Q2p" ) ), floor( V( "_Kavb" ) * V( "_s2avg" ) ) ) )


EQUATION( "_Q2p" )
/*
Effective potential production with current workers for a firm in 
consumption-good sector
*/

VS( PARENT, "hires2" );							// ensure hires are done

v[0] = 0;										// accumulator

CYCLE_EXT( its, extFirm2, workers )				// run over all firm's workers
	v[0] += VS( its->ptr, "_Qp" );				// add worker current potential

RESULT( v[0] )


EQUATION( "_Q2pe" )
/*
Expected potential production with remaining workers for a firm in 
consumption-good sector
*/

v[0] = 0;										// accumulator

CYCLE_EXT( its, extFirm2, workers )				// run over all firm's workers
	v[0] += VLS( its->ptr, "_Qp", 1 );			// add worker existing potential

RESULT( v[0] )


EQUATION( "_Q2u" )
/*
Capacity (capital+labor) utilization for a firm in consumption-good sector
*/

v[1] = V( "_Q2p" );								// effective production

RESULT( v[1] == 0 ? 0 : V( "_Q2e" ) / v[1] )	// utilization = real / potential


EQUATION( "_S2" )
/*
Sales of firm in consumption-good sector
*/

VS( PARENT, "D2" );								// ensure demand is allocated

RESULT( V( "_p2" ) * V( "_D2" ) )


EQUATION( "_W2" )
/*
Total wages paid by firm in sector 2
*/

if ( EXEC_EXT( extFirm2, workers, size ) <= 0 )	// no worker in firm?
	END_EQUATION( 0 );

v[0] = 0;										// wage accumulator
CYCLE_EXT( its, extFirm2, workers )				// run through all employees
	v[0] += VS( its->ptr, "_w" );				// adding wages

RESULT( v[0] * VS( LABSUPL2, "Lscale" ) )		// consider labor scaling


EQUATION( "_dA2" )
/*
Notional productivity (bounded) rate of change of firm in consumption-good sector
Used for wages adjustment only
*/

if ( V( "_life2cycle" ) == 0 )					// entrants have change = 0
	END_EQUATION( 0 );

v[1] = VL( "_A2", 1 );							// t-1 period productivity
v[2] = VS( GRANDPARENT, "mLim" );				// multiple to define limits

v[0] = V( "_A2" ) / v[1] - 1;					// effective change

v[0] = min( v[0], v[1] * v[2] );				// apply bounds
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "_dNnom" )
/*
Change in firm's nominal (currency terms) inventories for a firm in 
consumption-good sector
*/
RESULT( V( "_p2" ) * V( "_N" ) - VL( "_p2", 1 ) * VL( "_N", 1 ) )


EQUATION( "_dQ2d" )
/*
Desired production change (absolute) for a firm in consumption-good sector 
considering its previous potential as base
*/

v[1] = V( "_Q2d" );								// desired production

if ( V( "_Q2" ) < 1 )							// is firm not producing ?
	v[0] = 0;
else
	if ( V( "_life2cycle" ) == 0 )				// is firm entering?
		v[0] = v[1];							// start from zero
	else
		v[0] = v[1] - V( "_Q2pe" );				// estimate required change

RESULT( v[0] )


EQUATION( "_life2cycle" )
/*
Stage in life cycle of firm in consumer-good sector:
0 = pre-operational entrant firm
1 = operating entrant firm (first period producing)
2 = incumbent firm
3 = exiting firm
*/

if ( CURRENT < 2 )								// don't touch 2 and 3 status
	switch( ( int ) CURRENT )
	{
		case 0:									// pre-operational entrant
		default:
			if ( VL( "_K", 1 ) > 0 )			// firm has capital available?	
				v[0] = 1;						// turn into operational entrant
			else
				v[0] = 0;						// keep as pre-op. entrant
			break;
			
		case 1:									// operating entrant
			v[0] = 2;							// turn into incumbent
			PARAMETER;							// and no longer compute
	}
else
	v[0] = CURRENT;

RESULT( v[0] )


EQUATION( "_p2" )
/*
Price of good of firm in consumption-good sector
*/
RESULT( ( 1 + V( "_mu2" ) ) * V( "_c2" ) )


EQUATION( "_sT2min" )
/*
Minimum workers tenure skills of a firm in consumption-good sector
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 1 )							// no learning by tenure mode?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = DBL_MAX;									// current minimum
CYCLE_EXT( its, extFirm2, workers )				// run over all firm's workers
{
	v[1] = VS( its->ptr, "_sT" );				// worker current skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// keep minimum					
}

RESULT( v[0] == DBL_MAX ? CURRENT : v[0] )		// handle the no worker case


EQUATION( "_s2avg" )
/*
Weighted average workers compound skills of a firm in consumption-good sector
*/

if ( VS( GRANDPARENT, "flagWorkerLBU" ) == 0 )	// no learning ?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = i = 0;									// accumulators
CYCLE_EXT( its, extFirm2, workers )				// run over all firm's workers
{
	v[0] += VS( its->ptr, "_s" );				// add worker compound skills
	i++;
}

RESULT( ( i > 0 ) ? v[0] / i : 1 )				// handle the no worker case


EQUATION( "_w2avg" )
/*
Average wage paid by firm in consumption-good sector
*/

j = EXEC_EXT( extFirm2, workers, size );		// workers in firm

if ( j == 0 ) 									// if no worker in firm
	v[0] = VLS( PARENT, "w2avg", 1 );			// use sector average
else
{
	v[0] = 0;									// wage accumulator
	CYCLE_EXT( its, extFirm2, workers )			// run through all employees
		v[0] += VS( its->ptr, "_w" );			// adding wages
	v[0] /= j;
}

RESULT( v[0] )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "_A2p", "" )
/*
New workers potential productivity for firm in consumption-good sector
Updated in '_c2'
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

EQUATION_DUMMY( "_hires2", "hires2" )
/*
Effective number of workers hired in period for firm in sector 2
Updated in 'hires2'
*/

EQUATION_DUMMY( "_l2", "D2" )
/*
Unfilled demand of firm in consumption-good sector
Updated in 'D2'
*/

EQUATION_DUMMY( "_oldVint", "_K" )
/*
Oldest vintage (ID) in use in period by firm in consumption-good sector
Updated in '_K'
*/

EQUATION_DUMMY( "_qc2", "cScores" )
/*
Credit class of firm in sector 2 (1,2,3,4)
Updated in 'cScores'
*/

EQUATION_DUMMY( "_quits2", "" )
/*
Number of workers quitting jobs (not fired) in period for firm in sector 2
Updated in 'quits', 'hires1' and 'hires2'
*/

EQUATION_DUMMY( "_retires2", "retires" )
/*
Number of workers retiring from jobs (not fired) in period for firm in sector 2
Updated in 'retires'
*/
