/******************************************************************************

	LABOR MARKET OBJECT EQUATIONS
	-----------------------------

	Equations that are specific to the Labor Market objects in the K+S LSD 
	model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "Gtrain" )
/*
Public expenditure on unemployed worker training
*/

// training cost per worker
v[1] = V( "wAvgEmp" ) * V( "GammaCost" );

RESULT( V( "Ltrain" ) * v[1] )


EQUATION( "Ls" )
/*
Effective work force (labor) size, increase workforce if full employment and
flagAddWorkers is set to 1
Result is scaled according to the defined scale
*/

k = V( "Lscale" );								// labor scaling

i = 0;											// count the worker objects
CYCLE( cur, "Worker" )
	++i;

h = i * k;										// adjust for scale
	
v[0] = V( "delta" );							// population growth rate

// growing workforce and demand is higher than labor supply?
if ( VS( PARENT, "flagAddWorkers" ) == 1 && 
	 VS( CAPSECL1, "L1d" ) + VS( CONSECL1, "L2d" ) > h )
	v[0] += 0.02;								// lump grow in labor supply
	
j = h * ( 1 + v[0] );							// grow population

v[1] = V( "wU" );								// unemployed wage (benefit)
v[2] = V( "Tc" );								// contract term
v[3] = V( "sigma" );							// public vintage skills
v[4] = VS( PARENT, "flagWorkerLBU" );			// learning mode
	
for ( ; h < j ; h += k ) 						// add missing workers
{	
	cur = ADDOBJL( "Worker", t - 1 );			// insert object to be updated
	ADDHOOKS( cur, WORKERHK );					// add object hooks
	ADDEXTS( cur, extWorker );					// allocate extended data
	
	WRITES( cur, "_ID", ++i );					// new ID
	WRITES( cur, "_Tc", v[2] );					// set work contract term,
	WRITES( cur, "_wRes", v[1] );				// reservation wage
	WRITES( cur, "_employed", 0 );
	
	if ( t > 4 )								// set wage lags
		WRITELS( cur, "_w", v[1], t - 4 );
	if ( t > 3 )
		WRITELS( cur, "_w", v[1], t - 3 );	
	if ( t > 2 )
		WRITELS( cur, "_w", v[1], t - 2 );	
	if ( t > 1 )
		WRITELS( cur, "_w", v[1], t - 1 );	
	
	if ( v[4] == 1 || v[4] == 3 )				// vintage skills in use?
		v[5] = v[3];							// get public skills
	else
		v[5] = 1;
	
	WRITES( cur, "_sV", v[5] );
	WRITES( cur, "_s", v[5] );
	
}

RESULT( h )


EQUATION( "quits" )
/*
Process and accounts workers quits
As a first step accounts quits because of too low wages
Must be computed in the very beginning of each time step
Final quits number may be updated because of better offer quits in 'quits2'
*/

k = V( "Lscale" );								// labor scaling
v[1] = V( "wU" );								// unemployment benefit in t

// first process sector 1 workers pool
setT *workers = & V_EXTS( PARENT, country, firms1workers );
for ( i = 0, its = workers->begin( ); its != workers->end( ); )
{
	object *worker = its->ptr;
	its1 = its++;								// save current, points next

	if ( VS( worker, "_w" ) <= v[1] )			// wage under unemp. benefit?
	{
		fire_worker( worker );					// register quit
		workers->erase( its1 );					// remove from workers pool
		++i;									// scaled equivalent fires
	}
}
WRITES( CAPSECL1, "quits1", i * k );			// account sector quitting

// then process sector 2 workers firm by firm
j = 0;
CYCLES( CONSECL1, cur, "Firm2" )
{
	for ( h = 0, its = EXEC_EXTS( cur, extFirm2, workers, begin );
		  its != EXEC_EXTS( cur, extFirm2, workers, end ); )
	{
		object *worker = its->ptr;
		its1 = its++;							// save current, points next

		if ( VS( worker, "_w" ) <= v[1] )		// wage under unemp. benefit?
		{
			fire_worker( worker );				// register quit
			EXEC_EXTS( cur, extFirm2, workers, erase, its1 );
			++h;								// scaled equivalent fires
		}
	}
	WRITES( cur, "_quits2", h * k );			// account firm quitting
	j += h;
}

RESULT( ( i + j ) * k )


EQUATION( "retires" )
/*
Process and accounts workers retirement.
Must be computed in the very beginning of each time step.
*/

if ( V( "Tr" ) == 0 )							// retirement disabled?
	END_EQUATION( 0 )

k = V( "Lscale" );								// labor scaling

// first process sector 1 workers pool
setT *workers = & V_EXTS( PARENT, country, firms1workers );
for ( i = 0, its = workers->begin(); its != workers->end(); )
{
	object *worker = its->ptr;
	its1 = its++;								// save current, points next

	if ( VS( worker, "_age" ) == 1 )			// is a "reborn"?
	{		
		fire_worker( worker );					// register retirement
		workers->erase( its1 );					// remove from workers pool
		++i;									// scaled equivalent fires
	}
}
WRITES( CAPSECL1, "retires1", i * k );			// account sector retiring

// then process sector 2 workers firm by firm
j = 0;
CYCLES( CONSECL1, cur, "Firm2" )
{
	for ( h = 0, its = EXEC_EXTS( cur, extFirm2, workers, begin );
		  its != EXEC_EXTS( cur, extFirm2, workers, end ); )
	{
		object *worker = its->ptr;
		its1 = its++;							// save current, points next

		if ( VS( worker, "_age" ) == 1 )		// is a "reborn"?
		{		
			fire_worker( worker );				// register retirement
			EXEC_EXTS( cur, extFirm2, workers, erase, its1 );
			++h;								// scaled equivalent fires
		}
	}
	WRITES( cur, "_retires2", h * k );			// account firm retiring
	j += h;
}
WRITES( CONSECL1, "retires2", j * k );			// account sector retiring

RESULT( ( i + j ) * k )


EQUATION( "searchProb" )
/*
Probability of searching for job in period (global)
*/

if ( VS( PARENT, "flagSearchDisc" ) == 1 )		// global discouragement mode?
{
	v[1] = V( "kappa" );
	v[2] = VL( "Ue", 1 );						// unemployment rate
	v[0] = v[1] * exp( - v[1] * v[2] );			// compute global prob.
}
else
	v[0] = 1;									// no: always search 

RESULT( v[0] )


EQUATION( "wCent" )
/*
Centralized wage imposed to all workers
Only used if 'flagHeterWage' is set to zero
*/

if ( VS( PARENT, "flagHeterWage" ) == 0 )
{
	v[1] = VS( LABSUPL2, "psi1" );				// inflation adjust. parameter
	v[2] = VS( LABSUPL2, "psi2" );				// general prod. adjust. param.
	v[3] = VS( LABSUPL2, "psi3" );				// unemploym. adjust. parameter
	v[5] = VLS( CONSECL1, "dCPI", 1 );			// inflation variation
	v[6] = VLS( PARENT, "dA", 1 );				// general productivity variat.
	v[7] = VL( "dUe", 1 );						// unemployment variation

	v[0] = CURRENT * ( 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] );
}
else
	v[0] = VL( "wAvg", 1 );						// simply equal to mkt avg

RESULT( v[0] )


EQUATION( "wMinPol" )
/*
Minimum wage set by government policy
*/

v[0] = CURRENT;									// previous period min wage
v[4] = VS( PARENT, "flagIndexMinWage" );		// flag and weight for indexat.
v[8] = V( "w0min" );							// absolute minimum

if ( v[4] != 0 )								// if minimum wage is indexed
{												// and it is time
	v[1] = V( "psi1" );							// inflation adjust. parameter
	v[2] = V( "psi2" );							// general prod. adjust. param.
	v[3] = V( "psi3" );							// unemploym. adjust. parameter
	v[5] = VLS( CONSECL1, "dCPI", 1 );			// inflation variation
	v[6] = VLS( PARENT, "dA", 1 );				// general productivity variat.
	v[7] = VL( "dUe", 1 );						// unemployment variation

	v[0] *= 1 + ( v[1] * v[5] + v[2] * v[6] + v[3] * v[7] ) * v[4];
}

RESULT( v[0] < v[8] ? v[8] : v[0] )


EQUATION( "wU" )
/*
Unemployment benefit ("wage") paid by government.
Any change in the formula has to be matched in PROFIT (G and C calculation).
*/
RESULT( VL( "wAvgEmp", 1 ) * VS( FINSECL1, "phi" ) )// a fraction of last t avg wage


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "L" )
/*
Labor aggregated demand
*/
RESULT( VS( CAPSECL1, "L1" ) + VS( CONSECL1, "L2" ) )


EQUATION( "Ltrain" )
/*
Number of workers under government-supplied training
*/
RESULT( ( V( "Ls" ) - V( "L" ) ) * V( "Gamma" ) )// workers under training


EQUATION( "Ue" )
/*
Effective unemployment rate excluding discouraged workers
Also updates:
	U: Unemployment rate including discouraged workers
	Us: Short term unemployment rate (workers unemployed for less than 1 period)
	TeAvg: Average number of periods in the current job
*/

v[1] = V( "Ls" );								// available workers
v[2] = V( "Lscale" );							// labor scaling

h = i = j = k = 0;								// count unemployed by type
CYCLE( cur, "Worker" )
	if ( ! VS( cur, "_employed" ) )
	{
		++h;									// not employed
		
		if ( VS( cur, "_discouraged" ) )
			++i;								// and not searching for work
		
		if ( VS( cur, "_Tu" ) <= 1 )
			++j;								// and briefly unemployed
	}
	else
		k += VS( cur, "_Te" );					// add time in job

WRITE( "U", h * v[2] / v[1] );
WRITE( "Us", j * v[2] / ( v[1] - ( h - j ) ) );
WRITE( "TeAvg", k / ( v[1] - h ) );
	
RESULT( ( h - i ) * v[2] / ( v[1] - i ) )


EQUATION( "applAvg" )
/*
Number of worker applications for firms in sector 2
Required to make sure all workers have applied for jobs (if applicable)
*/

// sum ( applications ) * scale / labor supply
RESULT( SUM( "_appl" ) * V( "Lscale" ) / V( "Ls" ) )


EQUATION( "dUe" )
/*
Notional unemployment (bounded) rate of change
Used for wages adjustment only
*/

v[1] = VL( "Ue", 1 );							// t-1 period unemployment
v[2] = VS( PARENT, "mLim" );					// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Ue" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply bounds
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "wAvg" )
/*
Average wages received by workers (including unemployment benefits)
Also updates other worker level wage statistics at once:
	wAvgEmp: average wage of employed workers (excluding unemployment benefits)
	wLogSDemp: employed workers wage standard deviation of wage log
*/

i = j = 0;										// counters
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators

CYCLE( cur, "Worker" )							// consider all workers
{
	v[0] = VS( cur, "_w" );						// current wage or un. benefit
	v[1] += v[0];								// sum of wages & benefits
	
	if ( VS( cur, "_employed" ) )				// account only employed
	{
		v[2] += v[0];							// sum of wages
		v[3] += log( v[0] + 1 );				// sum of log wages
		v[4] += pow( log( v[0] + 1 ), 2 );		// sum of squared log wages
		
		++j;
	}
	
	++i;
}

if ( j > 0 )
{
	WRITE( "wAvgEmp", v[2] / j );
	WRITE( "wLogSDemp", sqrt( max( ( v[4] / j ) - pow( v[3] / j, 2 ), 0 ) ) );
}
else
{
	WRITE( "wAvgEmp", CURRENT );
	WRITE( "wLogSDemp", 0 );
}

RESULT( i > 0 ? v[1] / i : CURRENT )


EQUATION( "sAvg" )
/*
Average workers compound skills in all sectors
Also updates:
	sTavg: average workers tenure skills in all sectors
	sTsd: workers tenure skills standard deviation in all sectors
	sTmax: maximum workers tenure skills in all sectors
	sTmin: minimum workers tenure skills in all sectors
	sVavg: average workers vintage skills in all sectors
	sVsd: workers vintage skills standard deviation in all sectors
*/

h = VS( PARENT, "flagWorkerLBU" );				// learning-by-use mode
if ( h == 0 )									// no worker-level learning?
	END_EQUATION( 1 );
	
v[0] = v[1] = v[2] = v[3] = v[4] = i = 0;		// accumulators
v[5] = 0;										// current maximum
v[6] = DBL_MAX;									// current minimum
CYCLE( cur, "Worker" )
{
	v[0] += VS( cur, "_s" );
	++i;
	
	if ( h >= 2 )
	{
		v[8] = VS( cur, "_sT" );
		v[1] += v[8];							// sum of tenure skills
		v[2] += pow( v[8], 2 );					// sum of square skills
			
		if ( v[8] > v[5] )
			v[5] = v[8];						// new maximum					

		if ( v[8] < v[6] )
			v[6] = v[8];						// new minimum					
	}
	
	if ( h == 1 || h == 3 )
	{
		v[9] = VS( cur, "_sV" );
		
		v[3] += v[9];							// sum of vintage skills
		v[4] += pow( v[9], 2 );					// sum of square skills
	}
}

if ( h >= 2 )
{
	WRITE( "sTavg", v[1] / i );
	WRITE( "sTsd", sqrt( max( ( v[2] / i ) - pow( v[1] / i, 2 ), 0 ) ) );
	WRITE( "sTmax", v[5] );
	WRITE( "sTmin", v[6] );
}
else
{
	WRITE( "sTavg", 1 );
	WRITE( "sTsd", 0 );
	WRITE( "sTmax", 1 );
	WRITE( "sTmin", 1 );
}
	
if ( h == 1 || h == 3 )
{
	WRITE( "sVavg", v[3] / i );
	WRITE( "sVsd", sqrt( max( ( v[4] / i ) - pow( v[3] / i, 2 ), 0 ) ) );
}
else
{
	WRITE( "sVavg", 1 );
	WRITE( "sVsd", 0 );
}
	
RESULT( v[0] / i )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "sTavg", "sAvg" )
/*
Average workers tenure skills in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "sTmax", "sAvg" )
/*
Maximum workers tenure skills in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "sTmin", "sAvg" )
/*
Minimum workers tenure skills in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "sTsd", "sAvg" )
/*
Workers tenure skills standard deviation in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "sVavg", "sAvg" )
/*
Average workers vintage skills in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "sVsd", "sAvg" )
/*
Workers vintage skills standard deviation in all sectors
Updated in 'sAvg'
*/

EQUATION_DUMMY( "TeAvg", "" )
/*
Average number of periods in the current job
Updated in 'Ue'
*/

EQUATION_DUMMY( "U", "" )
/*
Unemployment rate including discouraged workers
Updated in 'Ue'
*/

EQUATION_DUMMY( "Us", "" )
/*
Short term unemployment rate (workers unemployed for less than 1 period)
Updated in 'Ue'
*/

EQUATION_DUMMY( "wAvgEmp", "" )
/*
Average wage received by employed workers (excluding unemployment benefits)
Updated in 'wAvg'
*/

EQUATION_DUMMY( "wLogSDemp", "" )
/*
Employed workers wage standard deviation of wage log
Updated in 'wAvg'
*/
