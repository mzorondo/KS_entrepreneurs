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
dblVecT f2( k ), sup2( k ), dem2( k );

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
		{
			++j;
			continue;							// next firm
		}
			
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
RESULT( log( max( VL( "NW2", 1 ), 0 ) + 1 ) - log( VL( "Deb2", 1 ) + 1 ) )


EQUATION( "entry2exit" )
/*
Perform entry and exit of firms in the consumer-good sector
*/

VS( PARENT, "GDP" );							// ensure markets are closed

double A2 = V( "A2" );							// productivity in sector 2
double A2pAvg = WHTAVE( "_A2p", "_f2" );		// w. avg. potential productivity
double Deb20ratio = V( "Deb20ratio" );			// bank finance to equity ratio
double Fstick = VS( PARENT, "Fstick" );			// stickiness in number of firms
double F2 = V( "F2" );							// current number of firms
double F20 = V( "F20" );						// initial number of firms
double F2max = V( "F2max" );					// max firms in sector 2
double F2min = V( "F2min" );					// min firms in sector 2
double Kavg = WHTAVE( "_K", "_f2" );			// w. avg. capital in sector 2
double NW2avg = WHTAVE( "_NW2", "_f2" );		// w. average wealth in sector 2
double Phi1 = V( "Phi1" );						// lower support for K share
double Phi2 = V( "Phi2" );						// upper support for K share
double c2avg = WHTAVE( "_c2", "_f2" );			// w. avg. planned unit cost
double c2eAvg = WHTAVE( "_c2e", "_f2" );		// w. avg. effective unit cost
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
			v[6] += VLS( cur, "_f2", j );		// n2 periods market share
		
		if ( VS( cur, "_NW2" ) < 0 || v[6] < f2min )
		{
			quit[ i ] = true;					// mark for likely exit
			--h;								// one less firm
			
			if ( v[6] > v[5] )					// best firm so far?
			{
				k = i;							// save firm index
				v[5] = v[6];					// and market share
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
			
			CYCLES( cur, cur1, "Broch" )
				DELETE( SHOOKS( cur1 ) );		// delete from supplier client list
			
			// update firm map before removing LSD object
			EXEC_EXTS( PARENT, country, firm2map, erase, VS( cur, "_ID2" ) );
				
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

// compute the potential number of entrants
v[5] = VL( "MC2", 1 );
v[6] = ( v[5] == 0 ) ? 0 : V( "MC2" ) / v[5] - 1;// change in market conditions

k = max( 0, ceil( F2 * ( ( 1 - omicron ) * uniform( x2inf, x2sup ) + 
						 omicron * min( max( v[6], x2inf ), x2sup ) ) ) );
				 
// apply return-to-the-average stickiness random shock to the number of entrants
k -= min( RND * Fstick * ( ( F2 - j ) / F20 - 1 ) * F20, k );

// ensure limits are enforced to the number of entrants
if ( F2 - j + k < F2min )
	k = F2min - F2 + j;

if ( F2 + k > F2max )
	k = F2max - F2 + j;

v[0] = k - j;									// net number of entrants

WRITE( "n2ext", j );
WRITE( "n2ent", v[0] );

// add entrant firms (end of period, don't try to sell)
for ( ; k > 0; --k )
{
	cur = ADDOBJ( "Firm2" );					// add object, don't recalc in t
	j = INCR( "lastID2", 1 );					// firm ID
	ADDHOOKS( cur, FIRM2HK );					// add object hooks
	ADDEXTS( cur, firm2 );					// allocate extended data
	WRITES( cur, "_ID2", j );					// save firm ID
	WRITES( cur, "_t2ent", t );					// save time of entry
	WRITES( cur, "_life2cycle", 0 );			// mark as pre-operational firm
	WRITES( cur, "_mu2", mu20 );
	WRITES( cur, "_A2", A2 );
	WRITES( cur, "_A2p", A2pAvg );
	WRITES( cur, "_c2", c2avg );
	WRITES( cur, "_c2e", c2eAvg );
	
	// select associated bank
	i = VS( FINSECL1, "pickBank" );				// draw bank
	cur1 = V_EXTS( PARENT, country, bankPtr[ i - 1 ] );// bank object
	WRITES( cur, "_bank2", i );
	WRITE_HOOKS( cur, BANK, cur1 );
	
	cur2 = ADDOBJS( cur1, "Cli2" );				// add to bank client list
	WRITES( cur2, "_IDc2", j );					// update object
	WRITE_SHOOKS( cur2, cur );					// pointer back to client
	WRITE_HOOKS( cur, BCLIENT, cur2 );			// pointer to bank client list
	
	// draw current machine supplier
	cur3 = RNDDRAW_FAIRS( CAPSECL1, "Firm1" );	// draw a supplier
	cur4 = ADDOBJS( cur3, "Cli" );				// add to supplier client list
	WRITES( cur4, "_IDc", j );					// update object
	WRITES( cur4, "_tSel", t );
	
	cur5 = SEARCHS( cur, "Broch" );				// add to firm brochure list
	WRITES( cur5, "_IDs", VS( cur3, "_ID1" ) );	// update object
	WRITE_SHOOKS( cur5, cur4 );					// pointer to supplier client list
	WRITE_SHOOKS( cur4, cur5 );					// pointer to client brochure list
	WRITE_HOOKS( cur, SUPPL, cur5 );			// pointer to current supplier
	
	// initial capital
	v[5] = uniform( Phi1, Phi2 ) * Kavg;		// around average capital
	v[5] = ceil( v[5] / m2 ) * m2;				// desired cap. rounded to #mach.
	
	WRITES( cur, "_Kd", v[5] );
	
	// set past demand perceived to form expectations
	v[6] = u * v[5];							// expected demand for initial K
	for ( i = 0; i <= 4; ++i )
	{
		WRITELLS( cur, "_D2", v[6], t, i );
		WRITELLS( cur, "_D2p", v[6], t, i );
	}
	
	// define entrant initial free cash (1 period wages or default minimum)
	v[7] = ( 1 + iota ) * v[6];					// desired production
	v[8] = w2avg / VS( cur3, "_Atau" );			// unit cost
	v[9] = uniform( Phi1, Phi2 );				// draw from U(Phi1,Phi2)
	v[10] = max( v[7] * v[8], v[9] * NW2avg );	// free cash
	
	// initial net worth allows financing initial capital and pay wages
	v[11] = VS( cur3, "_p1" ) * v[5] / m2 + v[10];
	v[3] += v[11] * ( 1 - Deb20ratio );			// accumulated equity
	
	WRITES( cur, "_NW2", v[11] );				// firm initial net worth
	WRITES( cur, "_Deb2", v[11] * Deb20ratio );	// firm initial debt
	RECALCS( cur, "_Deb2max" );					// pridential credit limit
	VS( cur, "_cred2" );						// update available credit
		
	// remove empty instances
	cur6 = SEARCHS( cur, "Vint" );			
	DELETE( cur6 );
	cur7 = SEARCHS( cur, "Wrk2" );			
	DELETE( cur7 );
}

INCR( "F2", v[0] );								// update the number of firms
INCRS( PARENT, "cEntry", v[3] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[4] );					// account exit credits
WRITE( "fires2exit", v[1] );					// register fires
WRITE( "quits2exit", v[2] );					// register quits

V( "f2rescale" );								// redistribute exiting m.s.
V( "firm2maps" );								// update firm mapping vectors

RESULT( v[0] )


EQUATION( "hires2" )
/*
Effective number of workers hired by firms in consumption-good sector

Run the labor market for the time step, moving workers into firms' queues and
allocating them to the firms using the following strategy:

Initially, the workers are hired by firms in sector 1. Then:

If firms don't use workers info: the firm with the highest offered wage picks 
all workers it can from its queue, hired workers are removed from other queues, 
then second highest paying firm picks workers from its queue and so on until the 
lowest paying firm tries to pick the remaining workers (if any) from its queue

If firms use workers info: each firm hire as many workers they can (until 
its demand for labor), the order firms hire is draw each time period

As result, the variable contains the total number of hires
*/

VS( CAPSECL1, "hires1" );						// make sure sector 1 is done

v[1] = VS( PARENT, "flagHeterWage" );
						   
k = VS( LABSUPL1, "Lscale" );					// labor scaling
woLisT *offers = & V_EXTS( PARENT, country, firm2wo );// wage offers list

// define the firms order for hiring (random if homogeneous wages)
h =  VS( PARENT, "flagHeterWage" ) == 0 ? 0 : VS( PARENT, "flagHireSeq" );
order_offers( h, offers );

// firms hire employees according to the selected hiring order
for ( i = 0, itw = offers->begin( ); itw != offers->end( ); ++itw )
{
	v[2] = VS( itw->firm, "_postChg" ) ? VS( PARENT, "flagWageOfferChg" ) : 
										 VS( PARENT, "flagWageOffer" );

	if ( v[1] == 0 || v[2] == 0 )				// avoid re-sorting the applics.
	{
		// sort firm's candidate list according to the defined strategy
		int hOrder = VS( itw->firm, "_postChg" ) ? VS( PARENT, "flagHireOrder2Chg" ) : 
												   VS( PARENT, "flagHireOrder2" );
		order_applications( hOrder, & V_EXTS( itw->firm, firm2, appl ) );
	}
	
	// hire the ordered applications until queue is exhausted
	j = ceil( VS( itw->firm, "_JO2" ) / k );	// firm's jobs open (scaled)
	h = 0;										// firm hiring counter
	
	while ( j > 0 && EXEC_EXTS( itw->firm, firm2, appl, size ) > 0 )
	{
		// get the candidate worker object element and a pointer to it
		const application candidate = EXEC_EXTS( itw->firm, firm2, appl, front );

		// candidate not yet hired in this period and offered wage ok?
		v[3] = VS( candidate.wrk, "_employed" );
		if ( ! ( v[3] && VS( candidate.wrk, "_Te" ) == 0 ) && 
			 VS( candidate.wrk, "_wR" ) <= itw->offer )
		{
			// already employed? First quit current job
			if ( v[3] )
				quit_worker( candidate.wrk );

			// flag hiring and set wage, employer and vintage to be used by worker
			hire_worker( candidate.wrk, 2, itw->firm, itw->offer );
			
			++i;								// scaled count hire (total)
			++h;								// scaled count hire (firm)
			--j;								// adjust scaled labor demand
		}
		
		// remove worker from candidate queue
		EXEC_EXTS( itw->firm, firm2, appl, pop_front );
	}
	
	WRITES( itw->firm, "_hires2", h * k );		// update hires count for firm
	EXEC_EXTS( itw->firm, firm2, appl, clear );	// clear application queue
}

V( "w2oMax" );									// ensure it's computed
offers->clear( );								// clear offers set

RESULT( i * k )


EQUATION( "sV2avg" )
/*
Average skills for all technologies/vintages in consumption-good sector
Also updates the map of vintage productivity and skill
*/

h = T0( VL( "oldVint", 1 ) );					// time of oldest vintage
k = VS( LABSUPL1, "Lscale" );					// workers to objects ratio

vintMapT *vint = & EXTS( PARENT, country ).vintProd;// vintage map
vintMapT::iterator itm;

// remove unused vintages from the map
for( itm = vint->begin( ); T0( itm->first ) < h && itm != vint->end( ); ++itm );

vint->erase( vint->begin( ), itm );

// update the rest of the map lagged (past period) vintage skills
for( ; itm != vint->end( ); ++itm )
{
	itm->second.sVavgLag = itm->second.sVavg;
	itm->second.sVavg = 0;
	itm->second.workers = 0;
}

// collect worker data
v[0] = v[1] = 0;
CYCLES( LABSUPL1, cur, "Worker" )				// scan all workers
{
	cur1 = HOOKS( cur, VWRK );					// pointer to vintage bridge
	if ( cur1 != NULL )							// discard disalloc. unempl. s.1
	{
		i = VS( cur1->up, "_IDvint" );			// vintage ID
		v[2] = VLS( cur, "_sV", 1 ) * k;		// last skills (weighted)
		EXTS( PARENT, country ).vintProd[ i ].sVavg += v[2];
		EXTS( PARENT, country ).vintProd[ i ].workers += k;
		v[0] += v[2];
		v[1] += k;
	}
}

// update public skills map
for( itm = vint->begin( ); itm != vint->end( ); ++itm )
{
	itm->second.sVp += VS( LABSUPL1, "sigma" ) * 
					   ( itm->second.sVavgLag - itm->second.sVp );
	if ( itm->second.workers != 0 )
		itm->second.sVavg /= itm->second.workers;
	else
		itm->second.sVavg = itm->second.sVp;
}

RESULT( v[1] == 0 ? 0 : v[0] / v[1] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A2" )
/*
Productivity of consumption-good sector
*/

i = V( "L2" );

RESULT( i > 0 ? V( "Q2e" ) / i : CURRENT )


EQUATION( "B2" )
/*
Total bonuses paid by firms in consumption-good sector
*/
RESULT( SUM( "_B2" ) )


EQUATION( "CPI" )
/*
Consumer price index
*/

V( "f2rescale" );								// ensure m.s. computed/rescaled

RESULT( WHTAVE( "_p2", "_f2" ) )


EQUATION( "D2e" )
/*
Demand expectation of firms in consumer-good sector
*/
RESULT( SUM( "_D2e" ) )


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


EQUATION( "Eavg" )
/*
Weighted average competitiveness of firms in consumption-good sector
*/

v[0] = 0;

CYCLE( cur, "Firm2" )
	if ( VS( cur, "_life2cycle" ) > 0 )			// consider only non-entrants
		v[0] += VS( cur, "_E" ) * VLS( cur, "_f2", 1 );
												// compute weighted average
RESULT( v[0] )


EQUATION( "F2" )
/*
Number of firms in consumption-good sector
*/
RESULT( COUNT( "Firm2" ) )


EQUATION( "JO2" )
/*
Open job positions in consumption-good sector
*/
RESULT( SUM( "_JO2" ) )


EQUATION( "K" )
/*
Total capital accumulated by firms in consumption-good sector
After new machine orders are delivered
*/
RESULT( SUM( "_K" ) )


EQUATION( "L2" )
/*
Work force (labor) size employed by consumption-good sector
*/
RESULT( SUM( "_L2" ) )


EQUATION( "L2d" )
/*
Total labor demand from firms in consumption-good sector
Includes R&D labor
*/
RESULT( SUM( "_L2d" ) )


EQUATION( "NW2" )
/*
Total net wealth (free cash) of firms in consumption-good sector
*/
RESULT( SUM( "_NW2" ) )


EQUATION( "Pi2rateAvg" )
/*
Average (weighted by market share) profit rate of firm in consumption-good 
sector
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( VS( cur, "_life2cycle" ) > 0 )			// consider only non-entrants
		v[0] += VS( cur, "_Pi2rate" ) * VS( cur, "_f2" );
												// compute weighted average
RESULT( v[0] )


EQUATION( "Q2" )
/*
Total planned output before labor/financial constraints in consumption-good sector
*/
RESULT( SUM( "_Q2" ) )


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
RESULT( SUM( "_W2" ) )


EQUATION( "dCPI" )
/*
Consumer price index inflation (change) rate
*/
RESULT( V( "CPI" ) / VL( "CPI", 1 ) - 1 )


EQUATION( "f2critChg" )
/*
Check if critical threshold for post-change firms in consumption-good sector 
was met
Two criteria: 1. minimum entry holding period
			  2. entrants jointly acquire a certain market share
*/

if ( t >= VS( PARENT, "TregChg" ) + V( "ent2HldPer" ) && 
	 V( "f2posChg" ) >= V( "f2trdChg" ) )
{
	v[0] = 1;									// threshold was met
	PARAMETER;									// turn into parameter
}
else
	v[0] = 0;

RESULT( v[0] )


EQUATION( "f2posChg" )
/*
Joint market share hold by all firms of post-change type in consumption-good 
sector
*/

V( "entry2exit" );								// ensure m.s. are final

v[0] = 0;										// market share accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// is a post-change firm?
		v[0] += VS( cur, "_f2" );

RESULT( v[0] )


EQUATION( "fires2" )
/*
Workers fired in consumption-good sector
*/
RESULT( SUM( "_fires2" ) + V( "fires2exit" ) )


EQUATION( "l2avg" )
/*
Average unfilled demand of firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = v[1] = i = 0;
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_life2cycle" ) == 0 )
		continue;								// ignore entrants
	
	v[1] += v[2] = VS( cur, "_l2" );			// firm unfilled demand
	v[0] += ( h == 0 ) ? v[2] : v[2] * VS( cur, "_Q2e" );

	++i;
}

v[2] = ( h == 0 ) ? i : V( "Q2e" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : v[1] / i;		// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "l2max" )
/*
Maximum unfilled demand of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] > v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "l2min" )
/*
Minimum unfilled demand of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] < v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "oldVint" )
/*
Oldest vintage (ID) in use in period by any firm in consumption-good sector
*/
RESULT( MIN( "_oldVint" ) )


EQUATION( "p2avg" )
/*
Average price charged by firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_life2cycle" ) == 0 )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2e" );	// select weight to use
	v[0] += VS( cur, "_p2" ) * v[1];			// compute weighted sum
	i++;
}

v[2] = ( h == 0 ) ? i : V( "Q2" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : 0;				// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "p2max" )
/*
Maximum price of a firm in sector 2
*/

v[0] = 1e-9;									// don't start from zero
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_p2" );
	if ( v[1] > v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "p2min" )
/*
Minimum price of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_p2" );
	if ( v[1] < v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1e-9 : v[0] )


EQUATION( "q2avg" )
/*
Average product quality offered by firms in sector 2. It can be weighted by 
effective production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_life2cycle" ) == 0 )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2e" );	// select weight to use
	v[0] += VS( cur, "_q2" ) * v[1];			// compute weighted sum
	i++;
}

v[2] = ( h == 0 ) ? i : V( "Q2" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : 0;				// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "q2max" )
/*
Maximum product quality of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] > v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "q2min" )
/*
Minimum product quality of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] < v[0] && VS( cur, "_life2cycle" ) != 0 )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "quits2" )
/*
Workers quitting (not fired) in consumption-good sector
Also updates total quits to account for workers quitting because of better offer
*/

V( "L2" );										// ensure labor market is done

i = SUM( "_quits2" ) + V( "quits2exit" );		// count updated quits in sec. 2

WRITES( LABSUPL1, "quits", VS( CAPSECL1, "quits1" ) + i );
												// update already computed quits
RESULT( i )


EQUATION( "w2avg" )
/*
Weighted average wage paid by firms in consumption-good sector
Also updates:
	L2larg: number of workers of largest firm in consumption-good sector
	w2avgLarg: average wage paid by largest firm in consumption-good sector
*/

v[0] = v[1] = v[2] = 0;							// wage average/max accumulator
v[3] = V( "L2" );								// workers in sector 2

if ( v[3] <= 0 )								// no worker
	END_EQUATION( VS( LABSUPL1, "wMinPol" ) );	// use minimum as proxy

CYCLE( cur, "Firm2" )							// scan all firms
{
	v[4] = VS( cur, "_w2avg" );
	v[5] =  VS( cur, "_L2" );
	v[0] += v[4] * v[5];
	
	if ( v[5] > v[1] )							// largest firm yet?
	{
		v[1] = v[5];
		v[2] = v[4];							// average wage of largest
	}
}

v[0] /= v[3];
WRITE( "L2larg", v[1] );						// save largest worker number
WRITE( "w2avgLarg", v[2] );						// save largest average wage

RESULT( v[0] )									// compute average


EQUATION( "w2oAvg" )
/*
Average wage offered by firms in consumption-good sector
*/
RESULT( AVE( "_w2o" ) )							// compute average offered wage


EQUATION( "w2oMax" )
/*
Highest wage offered by a firm in consumption-good sector
Also updates 'w2oMin'
*/

woLisT *offers = & V_EXTS( PARENT, country, firm2wo );// wage offers list

v[0] = 0;										// maximum offer so far
v[1] = DBL_MAX;									// minimum offer so far

for ( itw = offers->begin( ); itw != offers->end( ); ++itw )
	if ( itw->offer > v[0] )					// highest so far?
		v[0] = itw->offer;
	else
		if ( itw->offer < v[1] )				// lowest so far?
			v[1] = itw->offer;
			
WRITE( "w2oMin", v[1] );

RESULT( v[0] )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "f2rescale" )
/*
Rescale market shares in consumption-good sector to ensure adding to 1
To be called after market shares are changed in '_f2' and 'entry2exit'
*/

v[0] = v[1] = j = 0;							// accumulators
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_life2cycle" ) > 0 )			// consider only operating firms
		v[1] += VS( cur, "_f2" );				// check if m.s. adds up to 1	
	else
		VS( cur, "_f2" );						// simply make sure updating now

CYCLE( cur, "Firm2" )							// do first rescale round
	if ( VS( cur, "_life2cycle" ) > 0 )			// consider only operating firms
	{
		v[2] = VS( cur, "_f2" ) / v[1];			// rescaled market share
		WRITES( cur, "_f2", v[2] );				// save updated m.s.
		v[0] += v[2];							// check adding up to 1 again
		j++;
	}
	else
		WRITES( cur, "_f2", 0 );				// make sure m.s. is zero

RESULT( v[0] )


EQUATION( "firm2maps" )
/*
Updates the static maps of firms in consumption-good sector
Also updates the table of log transformed market share cumulative weights, used by 
workers when choosing where to queue for jobs (bigger firms get more applicants)
Market shares are rescaled based on the minimum market share and log transformed
Only to be called if firm objects in sector 2 are created or destroyed
*/

v[1] = V( "f2min" );							// market exit threshold
v[2] = max( 1 / VL( "F2", 1 ), 1.01 * v[1] );	// entrant bounded fair share

// clear vectors
EXEC_EXTS( PARENT, country, firm2ptr, clear );
EXEC_EXTS( PARENT, country, firm2map, clear );
EXEC_EXTS( PARENT, country, firm2wgtd, clear );

i = 0;											// firm index in vector
v[3] = 0;										// cumulative market share

CYCLE( cur, "Firm2" )							// do for all firms in sector 2
{
	EXEC_EXTS( PARENT, country, firm2ptr, push_back, cur );// pointer to firm
	EXEC_EXTS( PARENT, country, firm2map, insert, 
			   firmPairT( ( int ) VS( cur, "_ID2" ), cur ) );// save in firm's map
			   
	// log transform market share
	if ( VS( cur, "_life2cycle" ) == 0 && VS( cur, "_K" ) > 0 )
		// fair share lower-bounded slightly above exit threshold
		v[3] += v[4] = max( log( ( v[2] / v[1] ) + 1 ), 0 );
	else
		v[3] += v[4] = max( log( ( VLS( cur, "_f2", 1 ) / v[1] ) + 1 ), 0 );
	
	EXEC_EXTS( PARENT, country, firm2wgtd, push_back, v[4] );
	
	++i;
}

// rescale the transformed shares to 1 and accumulate them
for ( v[5] = 0, j = 0; j < i; ++j )
{
	v[5] += V_EXTS( PARENT, country, firm2wgtd [ j ] ) / v[3];
	WRITE_EXTS( PARENT, country, firm2wgtd[ j ], min( v[5], 1 ) );
}

RESULT( i )


/*============================= DUMMY EQUATIONS ==============================*/


EQUATION_DUMMY( "L2larg", "" )
/*
Number of workers of largest firm in consumption-good sector
Updated in 'w2avg'
*/

EQUATION_DUMMY( "fires2exit", "" )
/*
Workers fired in consumption-good sector due to exiting firms
Updated in 'entry2exit'
*/

EQUATION_DUMMY( "n2ent", "entry2exit" )
/*
Number of entering firms in consumption-good sector
Updated in 'entry2exit'
*/

EQUATION_DUMMY( "n2ext", "entry2exit" )
/*
Number of exiting firms in consumption-good sector
Updated in 'entry2exit'
*/

EQUATION_DUMMY( "quits2exit", "" )
/*
Workers quitting consumption-good sector from exiting firms
Updated in 'entry2exit'
*/

EQUATION_DUMMY( "retires2", "" )
/*
Workers retiring (not fired) in consumption-good sector
Updated in 'retires'
*/

EQUATION_DUMMY( "w2avgLarg", "" )
/*
Average wage paid by largest firm in consumption-good sector
Updated in 'w2avg'
*/

EQUATION_DUMMY( "w2oMin", "w2oMax" )
/*
Lowest wage offered by a firm in consumption-good sector
Updated in 'w2oMax'
*/
