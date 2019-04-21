/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "JO1" )
/*
Open job positions in capital-good sector
*/

v[1] = VS( LABMKTL1, "Ls" );					// available labor force
v[2] = V( "L1rd" );								// R&D labor in sector 1
v[3] = V( "L1d" ) - v[2];						// production labor in sector 1
v[4] = VS( CONSMKTL1, "L2d" );					// production labor in sector 2
v[5] = VL( "L1", 1 );							// existing workers in sector 1

// split possible labor shortage proportionally up to a limit (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] *= max( ( v[1] - v[2] ) / ( v[3] + v[4] ), 1 - V( "short1max" ) );

RESULT( max( 0, ceil( v[2] + v[3] - v[5] ) ) )	// hires scaled and rounded up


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

v[0] = k - j;									// net number of entrants

WRITE( "n1ext", j );
WRITE( "n1ent", v[0] );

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
	cur1 = V_EXTS( PARENT, country, banksPtr [ j - 1 ] );// bank object
	WRITES( cur, "_bank1", j );
	WRITE_HOOKS( cur, BANK, cur1 );
	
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

i = INCR( "F1", v[0] );							// update the number of firms
INCRS( PARENT, "cEntry", v[1] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[2] );					// account exit credits
INIT_TSEARCHT( "Firm1", i );					// prepare turbo search (indexing)

RESULT( v[0] )


EQUATION( "fires1" )
/*
Apply the appropriate firing rule and count fires in capital-good sector
*/

VS( LABMKTL1, "retires" );						// process retirements
VS( LABMKTL1, "quits" );						// process quits

k = VS( LABMKTL1, "Lscale" );					// labor scaling
v[1] = VS( LABMKTL1, "Ls" );					// available labor force
v[2] = V( "L1rd" );								// R&D labor in sector 1
v[3] = V( "L1d" ) - v[2];						// production labor in sector 1
v[4] = VS( CONSMKTL1, "L2d" );					// production labor in sector 2

// pointer to workers pool (s.1)
setT *workers = & V_EXTS( PARENT, country, firms1workers );

// split possible labor shortage proportionally (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] *= ( v[1] - v[2] ) / ( v[3] + v[4] );	// apply scaling factor

// fires in sector 1, scaled and rounded up
j = floor( ( VL( "L1", 1 ) - ( v[3] + v[2] ) ) / k );

// order firing list
update_workers( workers );						// update workers attributes
order_workers( ( int ) VS( PARENT, "flagFireOrder1" ), workers );

// then check firing worker by worker in sector 1 pool
for ( i = 0, its = workers->begin( ); i < j && its != workers->end( ); )
{
	object *worker = its->ptr;
	its1 = its++;								// save current, points next
	int Te = VLS( worker, "_Te", 1 ) + 1;

	if ( Te < VS( worker, "_Tc" ) )				// contract not finished?
		continue;								// go to next worker

	WRITES( worker, "_employed", 0 );			// register fire
	workers->erase( its1 );						// remove from workers pool
	++i;										// scaled equivalent fires
}

RESULT( i * k )


EQUATION( "hires1" )
/*
Number of workers hired by firms in capital-good sector
Start the labor market hiring all workers needed in capital-good sector
*/

V( "fires1" );									// make sure firing is done
VS( CONSMKTL1, "fires2" );						// in both sectors
VS( LABMKTL1, "applAvg" );						// and applications are done
VS( CONSMKTL1, "w2oAvg" );						// ensure firms have set offers

k = VS( LABMKTL1, "Lscale" );					// labor scaling

j = ceil( V( "JO1" ) / k );						// scaled open jobs in sector 1
setT *candidates = & V_EXTS( PARENT, country, firms1candidates );
												// pointer to candidates pool
// get current top wage offered
v[1] = VS( CONSMKTL1, "w2oMax" );

// sort sector 1 candidate list according to the defined mode
order_workers( ( int ) VS( PARENT, "flagHireOrder1" ), candidates );

// hire the ordered candidates until queue is exhausted
i = 0;											// counter to hired workers
while ( j > 0 && candidates->size() > 0 )
{
	// get the candidate worker object element and a pointer to it
	setElem candidate = candidates->front();
	cur = candidate.ptr;						// pointer to current worker

	// offered wage ok?
	if ( VS( cur, "_wR" ) <= v[1] )
	{
		// already employed? First quit current job
		if ( VS( cur, "_employed" ) )
			quit_worker( cur );

		// flag hiring and set wage, employer and vintage to be used by worker
		WRITES( cur, "_justHired", 1 );
		WRITES( cur, "_employed", 1 );			// job in sector 1
		WRITES( cur, "_w", v[1] );				// update worker object	
		WRITE_EXTS( cur, extWorker, employer2, NULL );// not applicable
		update_worker_vintage( cur );			// set vintage (none)

		// add worker to the sector 1 worker pool
		EXEC_EXTS( PARENT, country, firms1workers, push_back, candidate );
		
		++i;									// scaled count hire
		--j;									// adjust scaled labor demand
	}
	// remove worker from candidate queue
	candidates->pop_front();
}

candidates->clear( );							// clear job application queue

RESULT( i * k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A1" )
/*
Productivity of capital-good sector
*/
RESULT( V( "Q1e" ) / ( V( "L1" ) * V( "m1" ) ) )


EQUATION( "D1" )
/*
Potential demand (orders) received by firms in capital-good sector
*/
RESULT( SUM( "_D1" ) )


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
Number of firms in capital-good sector
*/
RESULT( COUNT( "Firm1" ) )


EQUATION( "L1" )
/*
Work force (labor) size employed by capital-good sector
Result is scaled according to the defined scale
*/

VS( CONSMKTL1, "hires2" );						// make sure hires are done

i = 0;											// count the worker objects
CYCLES( LABMKTL1, cur, "Worker" )
	if ( VS( cur, "_employed" ) == 1 )			// allocated in sector 1?
		++i;

RESULT( i * VS( LABMKTL1, "Lscale" ) )			// adjust for scale


EQUATION( "L1d" )
/*
Total labor demand from firms in capital-good sector
Includes R&D labor
*/
RESULT( SUM( "_L1d" ) )


EQUATION( "L1ent" )
/*
Entry rate of labor (hires over labor employed) in capital-good sector
*/

v[1] = V( "L1" );

RESULT( ( v[1] > 0 ) ? V( "hires1" ) / v[1] : 0 )


EQUATION( "L1ext" )
/*
Exit rate of labor (fires+quits over labor employed) in capital-good sector
*/

v[1] = V( "L1" );

RESULT( ( v[1] > 0 ) ? ( V( "fires1" ) + V( "quits1" ) + V( "retires1" ) ) / 
		v[1] : 0 )


EQUATION( "L1rd" )
/*
Total R&D labor demand from firms in capital-good sector
*/
RESULT( SUM( "_L1rd" ) )


EQUATION( "L1vac" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in 
capital-good sector
*/

v[1] = V( "L1" );								// current number of workers
v[2] = V( "JO1" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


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


EQUATION( "Q1" )
/*
Total planned output of firms in capital-good sector
*/
RESULT( SUM( "_Q1" ) )


EQUATION( "Q1e" )
/*
Total effective real output (orders) of capital-good sector
*/
RESULT( SUM( "_Q1e" ) )


EQUATION( "Tax1" )
/*
Total taxes paid by firms in capital-good sector
*/
RESULT( SUM( "_Tax1" ) )


EQUATION( "W1" )
/*
Total wages paid by firms in capital-good sector
*/

if ( EXEC_EXTS( PARENT, country, firms1workers, size ) <= 0 )
	END_EQUATION( 0 );							// no worker in sector

v[0] = 0;										// wage accumulator
for ( its = EXEC_EXTS( PARENT, country, firms1workers, begin ); 
	  its != EXEC_EXTS( PARENT, country, firms1workers, end ); ++its )
	v[0] += VS( its->ptr, "_w" );

RESULT( v[0] * VS( LABMKTL1, "Lscale" ) )		// consider labor scaling


EQUATION( "dA1" )
/*
Notional productivity (bounded) rate of change in capital-good sector
Used for wages adjustment only
*/

v[1] = VL( "A1", 1 );							// t-1 period productivity
v[2] = VS( PARENT, "mLim" );					// multiple to define limits

v[0] = V( "A1" ) / v[1] - 1;					// effective change

v[0] = min( v[0], v[1] * v[2] );				// apply bounds
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "s1avg" )
/*
Average workers compound skills in capital-good sector
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (sector 1)
setT *workers = & V_EXTS( PARENT, country, firms1workers );

v[0] = i = 0;									// accumulators
for ( its = workers->begin( ); its != workers->end( ); ++its )
{
	v[0] += VS( its->ptr, "_s" );				// worker current compound skills
	i++;				
}

RESULT( i > 0 ? v[0] / i : VS( LABMKTL1, "sAvg" ) )


EQUATION( "sT1min" )
/*
Minimum workers tenure skills in capital-good sector
*/

i = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (capital-good sector)
setT *workers = & V_EXTS( PARENT, country, firms1workers );

v[0] = DBL_MAX;									// current minimum
for ( its = workers->begin( ); its != workers->end( ); ++its )
{
	v[1] = VS( its->ptr, "_sT" );				// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "w1avg" )
/*
Average wage paid by firms in capital-good sector
*/

k = VS( LABMKTL1, "Lscale" );					// labor scaling
v[0] = 0;										// wage accumulator
v[1] = V( "L1" );								// workers in sector 1

if ( v[1] == 0 )
	v[0] =  VS( CONSMKTL1, "w2avg" );			// use sector 2 wage as proxy
else
{
	for ( its = EXEC_EXTS( PARENT, country, firms1workers, begin ); 
		  its != EXEC_EXTS( PARENT, country, firms1workers, end ); ++its )
		v[0] += VS( its->ptr, "_w" );
	
	v[0] *= k / v[1];							// compute average
}

RESULT( v[0] )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "n1ent", "entryExit1" )
/*
Number of entering firms in capital-good sector
Updated in 'entryExit1'
*/

EQUATION_DUMMY( "n1ext", "entryExit1" )
/*
Number of exiting firms in capital-good sector
Updated in 'entryExit1'
*/

EQUATION_DUMMY( "quits1", "" )
/*
Number of workers quitting jobs (not fired) in period in capital-good sector
Updated in 'quits', 'hires1' and 'hires2'
*/

EQUATION_DUMMY( "retires1", "retires" )
/*
Workers retiring (not fired) in capital-good sector
Updated in 'retires'
*/
