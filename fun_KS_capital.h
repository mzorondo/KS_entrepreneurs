/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "fires1" )
/*
Apply the appropriate firing rule and count fires in sector 1 firms
*/

VS( LABMKTL1, "retires" );						// process retirements
VS( LABMKTL1, "quits" );						// process quits

k = VS( LABMKTL1, "Lscale" );					// labor scaling
v[1] = VS( LABMKTL1, "Le" );					// available labor force
v[2] = V( "L1rd" );								// R&D labor in sector 1
v[3] = V( "L1d" );								// production labor in sector 1
v[4] = VS( CONSMKTL1, "L2d0" );					// production labor in sector 2

// pointer to workers pool (s.1)
set *workers = & V_P_COUNTRYS( PARENT, firms1workers );

// split possible labor shortage proportionally (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] *= ( v[1] - v[2] ) / ( v[3] + v[4] );	// scaling factor

// fires in sector 1, scaled and rounded up
j = floor( ( VL( "L1", 1 ) - v[2] - v[3] ) / k );

// order firing list
update_workers( workers );						// update workers attributes
order_workers( ( int ) VS( PARENT, "flagFireOrder1" ), workers );

// then check firing worker by worker in sector 1 pool
for ( i = 0, it = workers->begin(); i < j && it != workers->end(); )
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


EQUATION( "hires1" )
/*
Number of workers hired by firms in sector 1.
Start the labor market hiring all workers needed in sector 1.
*/

V( "fires1" );									// make sure firing is done
VS( CONSMKTL1, "fires2" );						// in both sectors
VS( LABMKTL1, "applAvg" );						// and applications are done
VS( CONSMKTL1, "w2oAvg" );						// ensure firms have set offers

k = VS( LABMKTL1, "Lscale" );					// labor scaling

j = ceil( V( "JO1" ) / k );						// scaled open jobs in sector 1
set *candidates = & V_P_COUNTRYS( PARENT, firms1candidates );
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

		// set wage
		WRITES( cur, "_w", v[1] );				// update worker object
		// flag hiring and set employer and vintage to be used by worker
		WRITES( cur, "_justHired", 1 );
		WRITES( cur, "_employed", 1 );			// job in sector 1
		WRITE_EXTS( cur, extWorker, employer2, NULL );	// not applicable for
		WRITES( cur, "_vintage", 0.0 );			// sector 1
		// add worker to the sector 1 worker pool
		V_OS_COUNTRYS( PARENT, firms1workers, push_back, candidate );
		++i;									// scaled count hire
		--j;									// adjust scaled labor demand
	}
	// remove worker from candidate queue
	candidates->pop_front();
}
candidates->clear();							// clear job application queue

RESULT( i * k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION_DUMMY( "quits1", "quits" )
/*
Number of workers quitting jobs (not fired) in period in sector 1.
Updated in 'quits' or 'hires1'.
*/


EQUATION_DUMMY( "retires1", "retires" )
/*
Workers retiring (not fired) in sector 1.
Updated in 'retires'.
*/


EQUATION( "F1e" )
/*
Number of firms in capital-good sector.
Seeds turbo search for capital-good firms.
*/

i = COUNT( "Firm1" );							// count existing firms
INIT_TSEARCHT( "Firm1", i );					// prepare turbo search (indexing)

RESULT( i )


EQUATION( "L1" )
/*
Work force (labor) size employed by sector 1
Result is scaled according to the defined scale
*/

VS( CONSMKTL1, "hires2" );						// make sure hires are done

i = 0;											// count the worker objects
CYCLES( LABMKTL1, cur, "Worker" )
	if ( VS( cur, "_employed" ) == 1 )			// allocated in sector 1?
		++i;

RESULT( i * VS( LABMKTL1, "Lscale" ) )			// adjust for scale


EQUATION( "JO1" )
/*
Open job positions in sector 1
*/

v[1] = VS( LABMKTL1, "Le" );					// available labor force
v[2] = V( "L1rd" );								// R&D labor in sector 1
v[3] = V( "L1d" );								// production labor in sector 1
v[4] = VS( CONSMKTL1, "L2d0" );					// production labor in sector 2
v[5] = VL( "L1", 1 );							// existing workers in sector 1

// split possible labor shortage proportionally up to a limit (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] = v[3] * max( ( v[1] - v[2] ) / ( v[3] + v[4] ), 1 - V( "short1max" ) );

// hires in sector 1, scaled and rounded up
RESULT( max( 0, ceil( v[2] + v[3] - v[5] ) ) )


EQUATION( "L1ent" )
/*
Entry rate of labor (hires over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1" );

RESULT( ( v[1] > 0 ) ? V( "hires1" ) / v[1] : 0 )


EQUATION( "L1ext" )
/*
Exit rate of labor (fires+quits over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1" );

RESULT( ( v[1] > 0 ) ? ( V( "fires1" ) + V( "quits1" ) + V( "retires1" ) ) / 
		v[1] : 0 )


EQUATION( "L1vac" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 1
 (effective)
*/

v[1] = V( "L1" );								// current number of workers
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

if ( V_OS_COUNTRYS( PARENT, firms1workers, size ) <= 0 )
	END_EQUATION( 0 );							// no worker in firm

v[0] = 0;										// wage accumulator
for ( it = V_OS_COUNTRYS( PARENT, firms1workers, begin ); 
	  it != V_OS_COUNTRYS( PARENT, firms1workers, end ); ++it )
	v[0] += VS( it->ptr, "_w" );

RESULT( v[0] * VS( LABMKTL1, "Lscale" ) )		// consider labor scaling


EQUATION( "w1avg" )
/*
Average wage paid by firms in sector 1
*/

k = VS( LABMKTL1, "Lscale" );					// labor scaling
v[0] = 0;										// wage accumulator
v[1] = V( "L1" );								// workers in sector 1

if ( v[1] == 0 )
	v[0] =  VS( CONSMKTL1, "w2avg" );			// use sector 2 wage as proxy
else
{
	for ( it = V_OS_COUNTRYS( PARENT, firms1workers, begin ); 
		  it != V_OS_COUNTRYS( PARENT, firms1workers, end ); ++it )
		v[0] += VS( it->ptr, "_w" );
	
	v[0] *= k / v[1];							// compute average
}

RESULT( v[0] )


EQUATION( "dA1" )
/*
Variation in the average productivity in sector 1, SUBJECT TO LIMITS
*/

v[1] = VL( "A1", 1 );							// t-1 period productivity
v[2] = VS( PARENT, "mLim" );					// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "A1" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limits
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "sT1min" )
/*
Minimum workers tenure skills in sector 1
*/

i = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (sector 1)
set *workers = & V_P_COUNTRYS( PARENT, firms1workers );

v[0] = DBL_MAX;									// current minimum
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[1] = VS( it->ptr, "_sT" );				// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "s1avg" )
/*
Average workers compound skills in sector 1
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1
	
// pointer to workers pool (sector 1)
set *workers = & V_P_COUNTRYS( PARENT, firms1workers );

v[0] = i = 0;									// accumulators
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[0] += VS( it->ptr, "_s" );				// worker current compound skills
	i++;				
}

RESULT( i > 0 ? v[0] / i : VS( LABMKTL1, "sAvg" ) )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "adjFirms1" )
/*
Adjusts the objects representing the firms in sector 1 to reflect entry and exit
in the legacy K+S code.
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
	if ( opLsd[ i ] && ( ! V_O_COUNTRYS( PARENT, ind_op1, i ) || 
						 V_O_COUNTRYS( PARENT, ind_ee1, i ) ) )
	{
		// leave supplier lists of sector 2 firms
		v[1] = VS( firmLsd[ i ], "ID1" );
		CYCLES( firmLsd[ i ], cur, "Client" )
			if ( cur->hook != NULL )			// skip first empty object
			{
				cur1 = SEARCH_CNDS( cur->hook, "IDs", v[1] );	// find own entry
				DELETE( cur1 );					// remove entry
			}
		
		DELETE( firmLsd[ i ] );
		opLsd[ i ] = false;
		v[0]--;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ i ] && V_O_COUNTRYS( PARENT, ind_ee1, i ) )
	{
		j = VS( FINMKTL1, "pickBank" );			// draw bank
		cur = ADDOBJL( "Firm1", t - 1 );		// add object (recompute in t)
		WRITES( cur, "ID1", i );				// save legacy id
		WRITES( cur, "_t1ent", t );				// save time of entry
		WRITES( cur, "_bank1", j );
		WRITE_1A_COUNTRYS( PARENT, bank1, i, j );
		v[0]++;
	}
}

RESULT( v[0] )
