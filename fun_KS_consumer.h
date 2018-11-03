/******************************************************************************

	CONSUMER-GOODS MARKET OBJECT EQUATIONS
	--------------------------------------

	Equations that are specific to the consumer-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "hires2" )
/*
Effective number of workers hired by firms in sector 2

Run the labor market for the time step, moving workers into firms' queues and
allocating them to the firms using the following strategy:

Initially, the workers are hired by firms in sector 1. Then:

If firms don't use workers info: the firm with the highest offered wage picks 
all workers it can from its queue, hired workers are removed from other queues, 
then second highest paying firm picks workers from its queue and so on until the 
lowest paying firm tries to pick the remaining workers (if any) from its queue.

If firms use workers info: each firm hire as many workers they can (until 
its demand for labor), the order firms hire is draw each time period.

As result, the variable contains the total number of hires.
*/

VS( CAPMKTL1, "hires1" );						// make sure sector 1 is done

k = VS( LABMKTL1, "Lscale" );					// labor scaling
set *offers = & V_P_COUNTRYS( PARENT, firms2wo );// wage offers list

// define the firms order for hiring (random if homogeneous wages)
h =  VS( PARENT, "flagHeterWage" ) == 0 ? 0 : VS( PARENT, "flagHireSeq" );
order_offers( h, offers );

// firms hire employees according to the selected hiring order
for ( i = 0, it = offers->begin(); it != offers->end(); ++it )
{
	cur = it->ptr;								// pointer to current firm
	
	// sort firm's candidate list according to the defined strategy
	int hOrder = VS( cur, "_postChg" ) ? VS( PARENT, "flagHireOrder2Chg" ) : 
										  VS( PARENT, "flagHireOrder2" );
	order_workers( hOrder, & P_EXTS( cur, extFirm2 ) -> candidates );

	j = ceil( VS( cur, "_JO2" ) / k );			// firm's jobs open (scaled)
	v[1] = VS( cur, "_w2o" );					// current wage offer

	// hire the ordered candidates until queue is exhausted
	h = 0;										// firm hiring counter
	while ( j > 0 && EXEC_EXTS( cur, extFirm2, candidates, size ) > 0 )
	{
		// get the candidate worker object element and a pointer to it
		setElem candidate = EXEC_EXTS( cur, extFirm2, candidates, front );
		cur1 = candidate.ptr;					// pointer to current worker

		// candidate not yet hired in this period and offered wage ok?
		if ( ! VS( cur1, "_justHired" ) && VS( cur1, "_wR" ) <= v[1] )
		{
			// already employed? First quit current job
			if ( VS( cur1, "_employed" ) )
				quit_worker( cur1 );

			// set wage
			WRITES( cur1, "_w", v[1] );			// update worker object
			// flag hiring and set employer and vintage to be used by worker
			WRITES( cur1, "_justHired", 1 );
			WRITES( cur1, "_employed", 2 );		// job in sector 2
			WRITE_EXTS( cur1, extWorker, employer2, it->ptr );
			WRITES( cur1, "_vintage", VINTAGE( t, VS( cur, "_fornit" ) ) );
			// add worker to the firm's worker list
			EXEC_EXTS( cur, extFirm2, workers, push_back, candidate );
			++i;								// scaled count hire (total)
			++h;								// scaled count hire (firm)
			--j;								// adjust scaled labor demand
		}
		// remove worker from candidate queue
		EXEC_EXTS( cur, extFirm2, candidates, pop_front );
	}
	WRITES( cur, "_hires2", h * k );			// update hires count for firm
	EXEC_EXTS( cur, extFirm2, candidates, clear );// clear job application queue
}
offers->clear();								// clear offers set

RESULT( i * k )


EQUATION( "sV2avg" )
/*
Average skills for all technologies/vintages in sector 2.
Also updates the table of vintages productivities and skills.
Number of workers is scaled according to the defined scale.
*/

k = VS( CAPMKTL1, "F1max" );					// copy as integer
h = VL( "oldVint", 1 );							// oldest vintage in last period
v[0] = VINTAGE( 1, 1 );							// initial top vintage
v[1] = V_O_COUNTRYS( PARENT, A, 1, 1 );	

// pointer to global vintage table
vintageElem **vint = V_P_COUNTRYS( PARENT, vintProd );

for ( i = h; i < t ; ++i )						// prepare for average calc.
	for ( j = 0; j < k; ++j )
	{
		vint[ i ][ j ].sVavgLag = vint[ i ][ j ].sVavg;
		vint[ i ][ j ].sVavg = 0.0;
		vint[ i ][ j ].workers = 0;

		// look fot top vintage
		if ( V_O_COUNTRYS( PARENT, A, i + 1, j + 1 ) > v[1] )
		{
			v[0] = VINTAGE( i + 1, j + 1 );		// save new top
			v[1] = V_O_COUNTRYS( PARENT, A, i + 1, j + 1 );
		}
	}

WRITE( "topVint", v[0] );						// save top vintage

v[0] = v[1] = 0;								// global accumulators
v[2] = VS( LABMKTL1, "Lscale" );				// workers to objects ratio

CYCLES( LABMKTL1, cur, "Worker" )				// scan all workers
{
	v[3] = VLS( cur, "_vintage", 1 );
	if ( v[3] != 0.0 )							// discard unemployed & sector 1
	{
		i = T0( v[3] ) - 1;						// get last vintage coords.
		j = FIRM1( v[3] ) - 1;
		v[4] = VLS( cur, "_sV", 1 ) * v[2];		// last skills (weighted)
		vint[ i ][ j ].sVavg += v[4];			// accumulate values
		vint[ i ][ j ].workers += v[2];
		v[0] += v[4];
		v[1] += v[2];
	}
}

bool foundFirst = false;						// prepare to find oldest vint.
for ( i = h; i < t; ++i )						// update public skills
{
	bool noUser = true;							// check if someone is using
	for ( j = 0; j < k; ++j )
	{
		vint[ i ][ j ].sVpLag = vint[ i ][ j ].sVp;
		vint[ i ][ j ].sVp = vint[ i ][ j ].sVpLag + 
							 VS( LABMKTL1, "sigma" ) * 
							 ( vint[ i ][ j ].sVavgLag - vint[ i ][ j ].sVpLag );
		if ( vint[ i ][ j ].workers != 0 )
			vint[ i ][ j ].sVavg /= vint[ i ][ j ].workers;
		else
			vint[ i ][ j ].sVavg = vint[ i ][ j ].sVp;

		if ( vint[ i ][ j ].workers != 0 )
			noUser = false;
	}

	if ( ! noUser )								// can't change oldest?
		foundFirst = true;						// keep current
	else
		if ( ! foundFirst )						// update oldest vintage time?
			WRITE( "oldVint", i );				// yes: save
}

RESULT( v[1] == 0 ? 0 : v[0] / v[1] )


EQUATION_DUMMY( "topVint", "sV2avg" )
/*
Newest vintage (time) in use by any firm in sector 2 in period.
This is the time of vintage launch.
Updated in sV2avg.
*/


EQUATION_DUMMY( "oldVint", "sV2avg" )
/*
Oldest vintage (time) in use by any firm in sector 2 in period.
This is the time of vintage launch.
Updated in sV2avg.
*/


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "L2d" )
/*
Desired work force (labor) size by sector 2
Result is scaled according to the defined scale
*/

RESULT( SUM( "_L2d" ) )							// add up firms labor demand


EQUATION( "L2" )
/*
Work force (labor) size employed by sector 2
Result is scaled according to the defined scale
*/

VS( CAPMKTL1, "L1" );							// make sure sector 1 is done

RESULT( SUM( "_L2" ) )							// add up firms labor employed


EQUATION( "JO2" )
/*
Open job positions in sector 2
*/

RESULT( SUM( "_JO2" ) )							// add up firms open positions


EQUATION( "fires2" )
/*
Workers fired in sector 2
*/

RESULT( SUM( "_fires2" ) + V( "fires2exit" ) )	// add up firms fires


EQUATION( "quits2" )
/*
Workers quitting (not fired) in sector 2
*/

i = SUM( "_quits2" );							// count the quits
WRITES( LABMKTL1, "quits", VS( CAPMKTL1, "quits1" ) + i );

RESULT( i + V( "quits2exit" ) )					// sum ( quits )


EQUATION_DUMMY( "retires2", "" )
/*
Workers retiring (not fired) in sector 2.
Updated in 'retires'. 
*/


EQUATION_DUMMY( "fires2exit", "" )
/*
Workers fired in sector 2 due to exiting firms.
Updated in 'adjFirms2'.
*/


EQUATION_DUMMY( "quits2exit", "" )
/*
Workers quitting in sector 2 from exiting firms.
Updated in 'adjFirms2'.
*/


EQUATION( "L2ent" )
/*
Entry rate of labor (hires over labor employed) in sector 2 (effective)
*/

v[1] = V( "L2" );

RESULT( ( v[1] > 0 ) ? V( "hires2" ) / v[1] : 0 )


EQUATION( "L2ext" )
/*
Exit rate of labor (fires+quits over labor employed) in sector 2 (effective)
*/

v[1] = V( "L2" );

RESULT( ( v[1] > 0 ) ? ( V( "fires2" ) + V( "quits2" ) + V( "retires2" ) ) / 
		v[1] : 0 )


EQUATION( "L2vac" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 2
 (effective)
*/

v[1] = V( "L2" );								// current number of workers
v[2] = V( "JO2" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


EQUATION( "w2oAvg" )
/*
Average wage offered by firms in sector 2
*/

RESULT( AVE( "_w2o" ) )							// compute average offered wage


EQUATION( "w2oMax" )
/*
Highest wage offered by a firm in sector 2.
*/

set *offers = & V_P_COUNTRYS( PARENT, firms2wo );	// wage offers list

v[0] = 0;										// current maximum
for ( it = offers->begin(); it != offers->end(); ++it )
	if ( it->attr1 > v[0] )
		v[0] = it->attr1;

RESULT( v[0] )									// best offer value


EQUATION( "W2" )
/*
Total wages paid by all firms in sector 2
*/

RESULT( SUM( "_W2" ) )							// add up firms paid wages


EQUATION( "w2avg" )
/*
Weighted average wage paid by firms in sector 2
Also updates:
	L2larg: number of workers of largest firm in sector 2
	w2avgLarg: average wage paid by largest firm in sector 2
*/

v[0] = v[1] = v[2] = 0;							// wage average/max accumulator
v[3] = V( "L2" );								// workers in sector 2

if ( v[3] <= 0 )								// no worker
	END_EQUATION( VS( LABMKTL1, "wMinPol" ) );	// use minimum as proxy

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


EQUATION_DUMMY( "L2larg", "" )
/*
Number of workers of largest firm in sector 2.
Updated in 'w2avg'.
*/


EQUATION_DUMMY( "w2avgLarg", "" )
/*
Average wage paid by largest firm in sector 2.
Updated in 'w2avg'.
*/


EQUATION( "firms2wgtd" )
/*
Updates the table of log transformed market share cumulative weights, used by 
workers when choosing where to queue for jobs (bigger firms get more applicants)
market shares are rescaled based on the minimum market share and log transformed
*/

h = V( "F2max" );								// max firms in sector 2
v[1] = V( "f2min" );							// market exit threshold

for ( i = 0; i < h; ++i )						// clear vector
	WRITE_1A_COUNTRYS( PARENT, firms2wgtd, i, 1 );

// transform market share
i = 0;											// firm index in array
v[0] = v[2] = 0;								// cumulative market share
CYCLE( cur, "Firm2" )
{
	v[2] += v[3] = max( log( ( VLS( cur, "_f2", 1 ) / v[1] ) + 1 ), 0 );
	WRITE_1A_COUNTRYS( PARENT, firms2wgtd, i++, v[3] );
}

// rescale the transformed shares to 1 and accumulate them
v[3] = 1.0 / i;									// fair share
for ( j = 0; j < i; ++j )
{
	if ( v[2] > 0 )								// active firms?
		v[0] += V_1A_COUNTRYS( PARENT, firms2wgtd, j ) / v[2];
	else										// distribute on existing firms
		v[0] += v[3];							// with same probability 
	
	WRITE_1A_COUNTRYS( PARENT, firms2wgtd, j, min( v[0], 1 ) );
}

RESULT( i )


EQUATION( "f2posChg" )
/*
Joint market share hold by all firms of post-change type in sector 2
*/

V( "f2avg" );									// ensure m.s. add to 1
v[0] = 0;										// market share accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// is a post-change firm?
		v[0] += VS( cur, "_f2e" );

RESULT( v[0] )


EQUATION( "f2critChg" )
/*
Check if critical threshold for post-change firms was met.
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


EQUATION( "Pi2rateAvg" )
/*
Average (weighted by market share) profit rate of firm in sector 2
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_ind2ee" ) )				// consider only non-entrants
		v[0] += VS( cur, "_Pi2rate" ) * VLS( cur, "_f2", 1 );
												// compute weighted average
RESULT( v[0] )


EQUATION( "Eavg" )
/*
Average (weighted by market share) competitiveness of firms in sector 2
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_ind2ee" ) )				// consider only non-entrants
		v[0] += VS( cur, "_E" ) * VLS( cur, "_f2", 1 );
												// compute weighted average
RESULT( v[0] )


EQUATION( "p2avg" )
/*
Average price charged by firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_ind2ee" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2e" );	// select weight to use
	v[0] += VS( cur, "_p2" ) * v[1];			// compute weighted sum
	i++;
}

v[2] = ( h == 0 ) ? i : V( "Q2" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : 0;				// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "l2avg" )
/*
Average unfilled demand of firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_ind2ee" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2e" );	// select weight to use
	v[0] += VS( cur, "_l2" ) * v[1];			// compute weighted sum
	i++;
}

v[2] = ( h == 0 ) ? i : V( "Q2" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : 0;				// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "q2avg" )
/*
Average product quality offered by firms in sector 2. It can be weighted by 
effective production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_ind2ee" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2e" );	// select weight to use
	v[0] += VS( cur, "_q2" ) * v[1];			// compute weighted sum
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
	if ( v[1] > v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "l2max" )
/*
Maximum unfilled demand of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] > v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "q2max" )
/*
Maximum product quality of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] > v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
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
	if ( v[1] < v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1e-9 : v[0] )


EQUATION( "l2min" )
/*
Minimum unfilled demand of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] < v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "q2min" )
/*
Minimum product quality of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] < v[0] && ! VS( cur, "_ind2ee" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "s2avg" )
/*
Average weighted firms' workers compound skills in sector 2
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = WHTAVE( "_s2avg", "_f2" );

RESULT( v[0] > 0 ? v[0] : VS( LABMKTL1, "sAvg" ) )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "adjFirms2" )
/*
Adjusts the objects representing the firms in sector 2 to reflect entry and exit
in the legacy K+S code
*/

h = V( "F2max" );								// max firms in sector 2

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm2" )							// scan operating firms
{
	int id = VS( cur, "ID2" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}

// scan all potential firms
for ( v[0] = v[1] = v[2] = 0, j = 1; j <= h; ++j )
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ j ] && ( ! V_O_COUNTRYS( PARENT, ind_op2, j ) || 
						 V_O_COUNTRYS( PARENT, ind_ee2, j ) ) )
	{
		// first fire all workers
		v[1] += fire_workers( firmLsd[ j ], MODE_EXIT, 0, &v[2] );
		v[2] += VS( firmLsd[ j ], "_quits2" );	// account quits
		
		// leave customer lists of sector 1 firms
		v[3] = VS( firmLsd[ j ], "ID2" );
		CYCLES( firmLsd[ j ], cur, "Supplier" )
			if ( cur->hook != NULL )			// skip first empty object
			{
				cur1 = SEARCH_CNDS( cur->hook, "IDc", v[3] );	// find own entry
				DELETE( cur1 );					// remove entry
			}
		
		WRITES( firmLsd[ j ], "_life2cycle", 3 );	// mark as exiting firm
		DELETE( firmLsd[ j ] );
		opLsd[ j ] = false;
		v[0]--;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ j ] && V_O_COUNTRYS( PARENT, ind_ee2, j ) )
	{
		i = VS( FINMKTL1, "pickBank" );			// draw bank
		cur = ADDOBJL( "Firm2", t - 1 );		// add object (recompute in t)
		ADDEXTS( cur, extFirm2 );				// allocate extended data
		WRITES( cur, "ID2", j );				// save legacy id
		WRITES( cur, "_t2ent", t );				// save time of entry
		WRITES( cur, "_life2cycle", 0 );		// mark as pre-operational firm
		WRITES( cur, "_bank2", i );
		WRITE_1A_COUNTRYS( PARENT, bank2, j, i );
		
		// draw current machine supplier
		cur1 = RNDDRAW_FAIRS( CAPMKTL1, "Firm1" );	// draw a suppliers
		cur2 = ADDOBJS( cur1, "Client" );		// add object to new client
		WRITES( cur2, "IDc", j );				// update object
		WRITES( cur2, "_tSel", t );
		cur2->hook = cur;
		cur3 = ADDOBJS( cur, "Supplier" );			// add supplier object to firm
		WRITES( cur3, "IDs", VS( cur1, "ID1" ) );	// update object
		cur3->hook = cur1;
			
		v[0]++;
	}
}

// update the firm ID to pointer map table
V( "updFirms2ptr" );

WRITE( "fires2exit", v[1] );					// register fires
WRITE( "quits2exit", v[2] );					// register quits

RESULT( v[0] )


EQUATION( "updFirms2ptr" )
/*
Updates the static maps of firm ID to firm object pointers, to avoid
repeated searches. It has to be called only if firm objects in sector 
2 are created or destroyed
*/

V_OS_COUNTRYS( PARENT, firms2ptr, clear );		// adjust object address vector size
V_OS_COUNTRYS( PARENT, firms2map, clear );		// reset id to address map

CYCLE( cur, "Firm2" )							// do for all firms in sector 2
{
	V_OS_COUNTRYS( PARENT, firms2ptr, push_back, cur );	// save pointer to firm
	
	// recreate address map
	V_OS_COUNTRYS( PARENT, firms2map, insert, firmPairT( ( int ) VS( cur, "ID2" ), cur ) );
}

RESULT( 1 )
