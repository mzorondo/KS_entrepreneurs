/******************************************************************************

	CONSUMER-GOODS MARKET OBJECT EQUATIONS
	--------------------------------------

	Equations that are specific to the consumer-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*========================== TO REMOVE EQUATIONS =============================*/

EQUATION( "L2dLeg" )
/*
Desired labor demand in the consumption-good sector
*/
RESULT( SUM( "_L2dLeg" ) )						// add up firms labor demand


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
setT *offers = & V_EXTS( PARENT, KScountry, firms2wo );// wage offers list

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
			WRITES( cur1, "_vintage", VINT( t, VS( cur, "_supplierLeg" ) ) );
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
v[0] = VINT( 1, 1 );							// initial top vintage
v[1] = DO_EXTS( PARENT, KScountry, A, 1, 1 );	

// pointer to global vintage table
vintageElem **vint = V_EXTS( PARENT, KScountry, vintProd );

for ( i = h; i < t ; ++i )						// prepare for average calc.
	for ( j = 0; j < k; ++j )
	{
		vint[ i ][ j ].sVavgLag = vint[ i ][ j ].sVavg;
		vint[ i ][ j ].sVavg = 0.0;
		vint[ i ][ j ].workers = 0;

		// look fot top vintage
		if ( DO_EXTS( PARENT, KScountry, A, i + 1, j + 1 ) > v[1] )
		{
			v[0] = VINT( i + 1, j + 1 );		// save new top
			v[1] = DO_EXTS( PARENT, KScountry, A, i + 1, j + 1 );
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
		j = SUP( v[3] ) - 1;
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


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "B2" )
/*
Total bonuses paid by firms in consumption-good sector
*/
RESULT( SUMS( CONSMKTL1, "_B2leg" ) )			// add up firms paid bonus


EQUATION( "Eavg" )
/*
Average (weighted by market share) competitiveness of firms in sector 2
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_entrant2leg" ) )				// consider only non-entrants
		v[0] += VS( cur, "_E" ) * VLS( cur, "_f2leg", 1 );
												// compute weighted average
RESULT( v[0] )


EQUATION( "JO2" )
/*
Open job positions in sector 2
*/
RESULT( SUM( "_JO2" ) )							// add up firms open positions


EQUATION( "L2" )
/*
Work force (labor) size employed by sector 2
*/

VS( CAPMKTL1, "L1" );							// make sure sector 1 is done

RESULT( SUM( "_L2" ) )							// add up firms labor employed


EQUATION( "L2d" )
/*
Desired labor demand in the consumption-good sector
*/
RESULT( SUM( "_L2d" ) )							// add up firms labor demand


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


EQUATION( "Pi2rateAvg" )
/*
Average (weighted by market share) profit rate of firm in sector 2
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_entrant2leg" ) )				// consider only non-entrants
		v[0] += VS( cur, "_Pi2rate" ) * VLS( cur, "_f2leg", 1 );
												// compute weighted average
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


EQUATION( "f2posChg" )
/*
Joint market share hold by all firms of post-change type in sector 2
*/

V( "f2avg" );									// ensure m.s. add to 1
v[0] = 0;										// market share accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// is a post-change firm?
		v[0] += VS( cur, "_f2" );

RESULT( v[0] )


EQUATION( "fires2" )
/*
Workers fired in sector 2
*/
RESULT( SUM( "_fires2" ) + V( "fires2exit" ) )	// add up firms fires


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
	v[2] += v[3] = max( log( ( VLS( cur, "_f2leg", 1 ) / v[1] ) + 1 ), 0 );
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


EQUATION( "l2avg" )
/*
Average unfilled demand of firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_entrant2leg" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2eLeg" );	// select weight to use
	v[0] += VS( cur, "_l2leg" ) * v[1];			// compute weighted sum
	i++;
}

v[2] = ( h == 0 ) ? i : V( "Q2" );				// total weights sum
v[0] = v[2] > 0 ? v[0] / v[2] : 0;				// calculate average

RESULT( v[0] != 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "l2max" )
/*
Maximum unfilled demand of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2leg" );
	if ( v[1] > v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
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
	v[1] = VS( cur, "_l2leg" );
	if ( v[1] < v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "p2avg" )
/*
Average price charged by firms in sector 2. It can be weighted by effective 
production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_entrant2leg" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2eLeg" );	// select weight to use
	v[0] += VS( cur, "_p2leg" ) * v[1];			// compute weighted sum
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
	v[1] = VS( cur, "_p2leg" );
	if ( v[1] > v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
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
	v[1] = VS( cur, "_p2leg" );
	if ( v[1] < v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1e-9 : v[0] )


EQUATION( "q2avg" )
/*
Average product quality offered by firms in sector 2. It can be weighted by 
effective production according to the competitiveness equation mode in place.
*/

h = VS( PARENT, "flagCompetEq" );				// competitiveness equation mode

v[0] = i = 0;									// accumulators
CYCLE( cur, "Firm2" )
{
	if ( VS( cur, "_entrant2leg" ) )
		continue;								// ignore entrants
	
	v[1] = ( h == 0 ) ? 1 : VS( cur, "_Q2eLeg" );	// select weight to use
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
	if ( v[1] > v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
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
	if ( v[1] < v[0] && ! VS( cur, "_entrant2leg" ) )// ignore entrants
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "quits2" )
/*
Workers quitting (not fired) in sector 2
*/

i = SUM( "_quits2" );							// count the quits
WRITES( LABMKTL1, "quits", VS( CAPMKTL1, "quits1" ) + i );

RESULT( i + V( "quits2exit" ) )					// sum ( quits )


EQUATION( "s2avg" )
/*
Average weighted firms' workers compound skills in sector 2
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = WHTAVE( "_s2avg", "_f2leg" );

RESULT( v[0] > 0 ? v[0] : VS( LABMKTL1, "sAvg" ) )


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


EQUATION( "w2oAvg" )
/*
Average wage offered by firms in sector 2
*/
RESULT( AVE( "_w2o" ) )							// compute average offered wage


EQUATION( "w2oMax" )
/*
Highest wage offered by a firm in sector 2.
*/

setT *offers = & V_EXTS( PARENT, KScountry, firms2wo );// wage offers list

v[0] = 0;										// current maximum
for ( it = offers->begin(); it != offers->end(); ++it )
	if ( it->attr1 > v[0] )
		v[0] = it->attr1;

RESULT( v[0] )									// best offer value


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "L2larg", "" )
/*
Number of workers of largest firm in sector 2.
Updated in 'w2avg'.
*/

EQUATION_DUMMY( "fires2exit", "" )
/*
Workers fired in sector 2 due to exiting firms.
Updated in 'entryExit2'.
*/

EQUATION_DUMMY( "oldVint", "sV2avg" )
/*
Oldest vintage (time) in use by any firm in sector 2 in period.
This is the time of vintage launch.
Updated in sV2avg.
*/

EQUATION_DUMMY( "quits2exit", "" )
/*
Workers quitting in sector 2 from exiting firms.
Updated in 'entryExit2'.
*/

EQUATION_DUMMY( "retires2", "" )
/*
Workers retiring (not fired) in sector 2.
Updated in 'retires'. 
*/

EQUATION_DUMMY( "topVint", "sV2avg" )
/*
Newest vintage (time) in use by any firm in sector 2 in period.
This is the time of vintage launch.
Updated in sV2avg.
*/

EQUATION_DUMMY( "w2avgLarg", "" )
/*
Average wage paid by largest firm in sector 2.
Updated in 'w2avg'.
*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "f2avg" )
/*
Average market share of firms in sector 2.
Rescale market shares to ensure adding to 1.
*/

v[0] = v[1] = j = 0;							// accumulators
CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_entrant2leg" ) )				// consider only operating firms
		v[1] += VS( cur, "_f2" );				// check if m.s. adds up to 1	
	else
		VS( cur, "_f2" );						// simply make sure updating now

CYCLE( cur, "Firm2" )							// do first rescale round
	if ( ! VS( cur, "_entrant2leg" ) )				// consider only operating firms
	{
		v[2] = VS( cur, "_f2" ) / v[1];		// rescaled market share
		WRITES( cur, "_f2", v[2] );			// save updated m.s.
		v[0] += v[2];							// check adding up to 1 again
		j++;
	}
	else
		WRITES( cur, "_f2", 0 );				// make sure m.s. is zero

RESULT( j > 0 ? v[0] / j : -1 )					// indicate error if no op. firm


EQUATION( "f2rescale" )
/*
Rescales K+S market shares (3 lags) to make sure they add to 1 and do not
consider non-operating firms
*/

list < int >::iterator it2;						// iterator to operating list

v[1] = v[2] = v[3] = 0;							// accumulators

for ( it2 = EXEC_EXTS( PARENT, KScountry, op2, begin ); 
	  it2 != EXEC_EXTS( PARENT, KScountry, op2, end ); ++it2 )
												// consider all operating firms
	if ( DO_EXTS( PARENT, KScountry, Ke, *it2 ) > 0 )
	{
		WRITE_ARG_EXTS( PARENT, KScountry, f2, 0, 1, *it2 );
		WRITE_ARG_EXTS( PARENT, KScountry, f2, 0, 2, *it2 );
		WRITE_ARG_EXTS( PARENT, KScountry, f2, 0, 3, *it2 );
	}
	else										// zero entering firms m.s.
	{
		v[1] += DO_EXTS( PARENT, KScountry, f2, 1, *it2 ); 
		v[2] += DO_EXTS( PARENT, KScountry, f2, 2, *it2 );
		v[3] += DO_EXTS( PARENT, KScountry, f2, 3, *it2 );
	}

if ( v[1] <= 0 || v[2] <= 0 || v[3] <= 0 )
	END_EQUATION( -1 );							// invalid market shares

for ( it2 = EXEC_EXTS( PARENT, KScountry, op2, begin ); 
	  it2 != EXEC_EXTS( PARENT, KScountry, op2, end ); ++it2 )
{												// consider all op. firms again
	v[4] = DO_EXTS( PARENT, KScountry, f2, 1, *it2 );
	v[5] = DO_EXTS( PARENT, KScountry, f2, 2, *it2 );
	v[6] = DO_EXTS( PARENT, KScountry, f2, 3, *it2 );
	WRITE_ARG_EXTS( PARENT, KScountry, f2, v[4] / v[1], 1, *it2 );
	WRITE_ARG_EXTS( PARENT, KScountry, f2, v[5] / v[2], 2, *it2 );
	WRITE_ARG_EXTS( PARENT, KScountry, f2, v[6] / v[3], 3, *it2 );
}

CYCLE( cur, "Firm2" )							// sync with LSD m.s. variable
	WRITES( cur, "_f2", DO_EXTS( PARENT, KScountry, f2, 1, VS( cur, "_ID2" ) ) );

// average absolute error
RESULT( ( fabs( v[1] ) + fabs( v[2] ) + fabs( v[3] ) ) / 3 - 1 )


EQUATION( "updFirms2ptr" )
/*
Updates the static maps of firm ID to firm object pointers, to avoid
repeated searches. It has to be called only if firm objects in sector 
2 are created or destroyed
*/

EXEC_EXTS( PARENT, KScountry, firms2ptr, clear );// adjust object address vector size
EXEC_EXTS( PARENT, KScountry, firms2map, clear );// reset id to address map

CYCLE( cur, "Firm2" )							// do for all firms in sector 2
{
	EXEC_EXTS( PARENT, KScountry, firms2ptr, push_back, cur );// save pointer to firm
	EXEC_EXTS( PARENT, KScountry, firms2map, insert, 
			   firmPairT( ( int ) VS( cur, "_ID2" ), cur ) );// save in firm's map
}

RESULT( 1 )
