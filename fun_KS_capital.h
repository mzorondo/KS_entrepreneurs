/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "fires1e" )
/*
Apply the appropriate firing rule and count fires in sector 1 firms
*/

h = VS( LABMKTL1, "Tr" );						// retiring age
k = VS( LABMKTL1, "laborScale" );				// labor scaling
v[1] = VS( LABMKTL1, "Le" );					// available labor force
v[2] = V( "LD1rdtot" );							// R&D labor in sector 1
v[3] = V( "LD1dtot" );							// production labor in sector 1
v[4] = VS( CONSMKTL1, "LD2dtot" );				// production labor in sector 2
// pointer to workers pool (s.1)
set *workers = & VS_P_COUNTRY( PARENT, firms1workers );

// split possible labor shortage proportionally (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] *= ( v[1] - v[2] ) / ( v[3] + v[4] );	// scaling factor

// fires in sector 1, scaled and rounded up
j = floor( ( VL( "L1e", 1 ) - v[2] - v[3] ) / k );

// order firing list
update_workers( workers );						// update workers attributes
order_workers( ( int ) VS( PARENT, "flagFireOrder1" ), workers );

// first fire retiring workers in sector 1 pool
for ( i = 0, it = workers->begin(); it != workers->end(); )
{
	object *worker = it->ptr;
	it1 = it++;									// save current, points next
	int age =  VS( worker, "_age" );

	if ( h == 0 || age < h )					// not retiring?
		continue;								// go next
			
	WRITES( worker, "_employed", 0 );			// register fire
	workers->erase( it1 );						// remove from workers pool
	++i;										// scaled equivalent fires
}

// then check firing worker by worker in sector 1 pool
for ( it = workers->begin(); i < j && it != workers->end(); )
{
	object *worker = it->ptr;
	it1 = it++;									// save current, points next
	int Te = VLS( worker, "_Te", 1 ) + 1;

	if ( Te < VS( worker, "_Tc" ) )				// contract not finished?
		continue;								// go to next worker

	WRITES( worker, "_employed", 0 );			// register fire
	workers->erase( it1 );						// remove from workers pool
	++i;										// scaled equivalent fires
}

RESULT( i * k )


EQUATION( "hires1e" )
/*
Number of workers hired by firms in sector 1.
Start the labor market hiring all workers needed in sector 1.
*/

V( "fires1e" );									// make sure firing is done
VS( CONSMKTL1, "fires2e" );						// in both sectors
VS( LABMKTL1, "applAvg" );						// and applications are done
VS( CONSMKTL1, "woAvg2" );						// ensure firms have set offers

k = VS( LABMKTL1, "laborScale" );						// labor scaling

WRITE( "quits1", 0 );							// reset worker quits counter
j = ceil( V( "JO1" ) / k );						// scaled open jobs in sector 1
set *candidates = & VS_P_COUNTRY( PARENT, firms1candidates );
												// pointer to candidates pool

// get current top wage offered
v[1] = VS( CONSMKTL1, "woMax2" );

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
	if ( VS( cur, "_wr" ) <= v[1] )
	{
		// already employed? First quit current job
		if ( VS( cur, "_employed" ) )
			quit_worker( cur );

		// set wage
		WRITES( cur, "_w", v[1] );				// update worker object
		// flag hiring and set employer and vintage to be used by worker
		WRITES( cur, "_justHired", 1 );
		WRITES( cur, "_employed", 1 );			// job in sector 1
		WRITES_EXT( cur, extWorker, employer2, NULL );	// not applicable for
		WRITES( cur, "_vintage", 0.0 );			// sector 1
		// add worker to the sector 1 worker pool
		VS_OS_COUNTRY( PARENT, firms1workers, push_back, candidate );
		++i;									// scaled count hire
		--j;									// adjust scaled labor demand
	}
	// remove worker from candidate queue
	candidates->pop_front();
}
candidates->clear();							// clear job application queue

RESULT( i * k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "L1e" )
/*
Work force (labor) size employed by sector 1
Result is scaled according to the defined scale
*/

VS( CONSMKTL1, "hires2e" );						// make sure hires are done

i = 0;											// count the worker objects
CYCLES( LABMKTL1, cur, "Worker" )
	if ( VS( cur, "_employed" ) == 1 )			// allocated in sector 1?
		++i;

RESULT( i * VS( LABMKTL1, "laborScale" ) )		// adjust for scale


EQUATION( "JO1" )
/*
Open job positions in sector 1
*/

v[1] = VS( LABMKTL1, "Le" );					// available labor force
v[2] = V( "LD1rdtot" );							// R&D labor in sector 1
v[3] = V( "LD1dtot" );							// production labor in sector 1
v[4] = VS( CONSMKTL1, "LD2dtot" );				// production labor in sector 2
v[5] = VL( "L1e", 1 );							// existing workers in sector 1

WRITE( "quits1", 0 );							// reset worker quits counter

// split possible labor shortage proportionally up to a limit (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] = v[3] * max( ( v[1] - v[2] ) / ( v[3] + v[4] ), 1 - V( "short1max" ) );

// hires in sector 1, scaled and rounded up
RESULT( max( 0, ceil( v[2] + v[3] - v[5] ) ) )


EQUATION( "quits1" )
/*
Number of workers quitting jobs (not fired) in period in sector 1.
Should never be called by LSD, as the variable is calculated in equation
for variable "hires2e" (aggregated hires) above, return -1 indicates error.
*/

RESULT( -1 )


EQUATION( "Lentry1e" )
/*
Entry rate of labor (hires over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1e" );

RESULT( ( v[1] > 0 ) ? V( "hires1e" ) / v[1] : 0 )


EQUATION( "Lexit1e" )
/*
Exit rate of labor (fires+quits over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1e" );

RESULT( ( v[1] > 0 ) ? ( V( "fires1e" ) + V( "quits1" ) ) / v[1] : 0 )


EQUATION( "Lvacan1e" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 1
 (effective)
*/

v[1] = V( "L1e" );								// current number of workers
v[2] = V( "JO1" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


EQUATION( "W1" )
/*
Total wages paid by all firms in sector 1
*/

if ( VS_OS_COUNTRY( PARENT, firms1workers, size ) <= 0 )
	END_EQUATION( 0 );							// no worker in firm

v[0] = 0;										// wage accumulator
for ( it = VS_OS_COUNTRY( PARENT, firms1workers, begin ); 
	  it != VS_OS_COUNTRY( PARENT, firms1workers, end ); ++it )
	v[0] += VS( it->ptr, "_w" );

RESULT( v[0] * VS( LABMKTL1, "laborScale" ) )	// consider labor scaling


EQUATION( "wAvg1" )
/*
Average wage paid by firms in sector 1
*/

k = VS( LABMKTL1, "laborScale" );				// labor scaling
v[0] = 0;										// wage accumulator
v[1] = V( "L1e" );								// workers in sector 1

if ( v[1] == 0 )
	v[0] =  VS( CONSMKTL1, "wAvg2" );			// use sector 2 wage as proxy
else
{
	for ( it = VS_OS_COUNTRY( PARENT, firms1workers, begin ); 
		  it != VS_OS_COUNTRY( PARENT, firms1workers, end ); ++it )
		v[0] += VS( it->ptr, "_w" );
	
	v[0] *= k / v[1];							// compute average
}

RESULT( v[0] )


EQUATION( "d_Am1" )
/*
Variation in the average productivity in sector 1, SUBJECT TO LIMITS
*/

v[1] = VL( "Am1", 1 );							// t-1 period productivity
v[2] = VS( PARENT, "mdw" );						// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Am1" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limits
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "sTmin1" )
/*
Minimum workers tenure skills in sector 1
*/

i = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (sector 1)
set *workers = & VS_P_COUNTRY( PARENT, firms1workers );

v[0] = DBL_MAX;									// current minimum
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[1] = VS( it->ptr, "_sT" );				// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "sAvg1" )
/*
Average workers compound skills in sector 1
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (sector 1)
set *workers = & VS_P_COUNTRY( PARENT, firms1workers );

v[0] = i = 0;									// accumulators
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[0] += VS( it->ptr, "_s" );				// worker current compound skills
	i++;				
}

RESULT( i > 0 ? v[0] / i : VS( LABMKTL1, "sAvg" ) )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

FUNCTION( "adjFirms1" )
/*
Adjusts the objects representing the firms in sector 1 to reflect entry and exit
in the legacy K+S code
*/

h = V( "F1max" );								// max firms in sector 1

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm1" )							// scan operating firms
{
	int id = VS( cur, "ID1" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}
	
for ( v[0] = 0, i = 1; i <= h; ++i )			// scan all potential firms
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ i ] && ( ! VS_O_COUNTRY( PARENT, ind_op1, i ) || 
						 VS_O_COUNTRY( PARENT, ind_ee1, i ) ) )
	{
		DELETE( firmLsd[ i ] );
		opLsd[ i ] = false;
		v[0]--;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ i ] && VS_O_COUNTRY( PARENT, ind_ee1, i ) )
	{
		cur = ADDOBJL( "Firm1", t - 1 );		// add object (recompute in t)
		WRITES( cur, "ID1", i );				// save legacy id
		WRITES( cur, "_tEnt1", t );				// save time of entry
		v[0]++;
	}
}

RESULT( v[0] )
