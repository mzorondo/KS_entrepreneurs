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


EQUATION( "Le" )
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
	 ( VS( CAPMKTL1, "L1rdLeg" ) + VS( CAPMKTL1, "L1dLeg" ) + 
	   VS( CONSMKTL1, "L2d0leg" ) ) > h )
	v[0] += 0.02;								// lump grow in labor supply
	
j = h * ( 1 + v[0] );							// grow population

v[1] = V( "wU" );								// unemployed wage (benefit)
v[2] = V( "Tc" );								// contract term
	
for ( ; h < j ; h += k ) 						// add missing workers
{	
	cur = ADDOBJL( "Worker", t - 1 );			// insert object to be updated
	WRITES( cur, "_ID", ++i );					// new ID
	WRITES( cur, "_employed", 0 );				// unemployed
	if ( t > 4 )								// set wage lags
		WRITELS( cur, "_w", v[1], t - 4 );
	if ( t > 3 )
		WRITELS( cur, "_w", v[1], t - 3 );	
	if ( t > 2 )
		WRITELS( cur, "_w", v[1], t - 2 );	
	if ( t > 1 )
		WRITELS( cur, "_w", v[1], t - 1 );	
	WRITES( cur, "_wRes", v[1] );				// reservation wage
	WRITES( cur, "_Tc", v[2] );					// set work contract term
	ADDEXTS( cur, extWorker );					// allocate extended data
}

RESULT( h )


EQUATION( "quits" )
/*
Process and accounts workers quits.
Must be computed in the very beginning of each time step.
*/

k = V( "Lscale" );								// labor scaling
v[1] = V( "wU" );								// unemployment benefit in t

// first process sector 1 workers pool
setT *workers = & V_EXTS( PARENT, KScountry, firms1workers );
for ( i = 0, it = workers->begin(); it != workers->end(); )
{
	object *worker = it->ptr;
	it1 = it++;									// save current, points next

	if ( VS( worker, "_w" ) <= v[1] )			// wage under unemp. benefit?
	{
		WRITES( worker, "_employed", 0 );		// register quit
		workers->erase( it1 );					// remove from workers pool
		++i;									// scaled equivalent fires
	}
}
WRITES( CAPMKTL1, "quits1", i * k );			// account sector quitting

// then process sector 2 workers firm by firm
j = 0;
CYCLES( CONSMKTL1, cur, "Firm2" )
{
	for ( h = 0, it = EXEC_EXTS( cur, extFirm2, workers, begin );
		  it != EXEC_EXTS( cur, extFirm2, workers, end ); )
	{
		object *worker = it->ptr;
		it1 = it++;								// save current, points next

		if ( VS( worker, "_w" ) <= v[1] )		// wage under unemp. benefit?
		{
			WRITES( worker, "_employed", 0 );	// register quit
			WRITES( worker, "_vintage", 0.0 );	// no vintage assigned
			EXEC_EXTS( cur, extFirm2, workers, erase, it1 );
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
setT *workers = & V_EXTS( PARENT, KScountry, firms1workers );
for ( i = 0, it = workers->begin(); it != workers->end(); )
{
	object *worker = it->ptr;
	it1 = it++;									// save current, points next

	if ( VS( worker, "_age" ) == 1 )			// is a "reborn"?
	{		
		WRITES( worker, "_employed", 0 );		// register retirement
		workers->erase( it1 );					// remove from workers pool
		++i;									// scaled equivalent fires
	}
}
WRITES( CAPMKTL1, "retires1", i * k );			// account sector retiring

// then process sector 2 workers firm by firm
j = 0;
CYCLES( CONSMKTL1, cur, "Firm2" )
{
	for ( h = 0, it = EXEC_EXTS( cur, extFirm2, workers, begin );
		  it != EXEC_EXTS( cur, extFirm2, workers, end ); )
	{
		object *worker = it->ptr;
		it1 = it++;								// save current, points next

		if ( VS( worker, "_age" ) == 1 )		// is a "reborn"?
		{		
			WRITES( worker, "_employed", 0 );	// register fire
			WRITES( worker, "_vintage", 0.0 );	// no vintage assigned
			EXEC_EXTS( cur, extFirm2, workers, erase, it1 );
			++h;								// scaled equivalent fires
		}
	}
	WRITES( cur, "_retires2", h * k );			// account firm retiring
	j += h;
}
WRITES( CONSMKTL1, "retires2", j * k );			// account sector retiring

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


EQUATION( "wMinPol" )
/*
Minimum wage set by government policy
*/

v[4] = VS( PARENT, "flagIndexMinWage" );		// flag and weight for indexat.
v[8] = V( "w0min" );							// absolute minimum
v[0] = ( t == 1 ) ? v[8] : CURRENT;				// previous period min wage

if ( v[4] != 0 && t > 1 )						// if minimum wage is indexed
{												// and it is time
	v[1] = V( "psi1" );							// inflation adjust. parameter
	v[2] = V( "psi2" );							// general prod. adjust. param.
	v[3] = V( "psi3" );							// unemploym. adjust. parameter
	v[5] = VLS( CONSMKTL1, "dCPIleg", 1 );			// inflation variation
	v[6] = VS( PARENT, "dAleg");					// general productivity variat.
	v[7] = VL( "dUe", 1 );						// unemployment variation

	v[0] *= 1 + ( v[1] * v[5] + v[2] * v[6] + v[3] * v[7] ) * v[4];
}

RESULT( v[0] < v[8] ? v[8] : v[0] )


EQUATION( "wU" )
/*
Unemployment benefit ("wage") paid by government.
Any change in the formula has to be matched in PROFIT (G and C calculation).
*/
RESULT( VL( "wAvgEmp", 1 ) * VS( FINMKTL1, "phi" ) )// a fraction of last t avg wage


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "Ltrain" )
/*
Number of workers under government-supplied training
*/

// unemployed workers
v[1] = V( "Le" ) - VS( CAPMKTL1, "L1" ) - VS( CONSMKTL1, "L2" );

RESULT( v[1] * V( "Gamma" ) )					// workers under training


EQUATION( "TeAvg" )
/*
Average number of periods in the current job
*/

i = j = 0;										// count the time at job
CYCLE( cur, "Worker" )
	if ( VS( cur, "_employed" ) )				// account only employed
	{
		i += VS( cur, "_Te" );
		++j;
	}

RESULT( j == 0 ? 0 : ( double ) i / j )			// sum ( Te ) / Lempl


EQUATION( "Ue" )
/*
Effective unemployment rate, excluding discouraged workers
*/

i = 0;											// count discouraged unemployed
CYCLE( cur, "Worker" )
	if ( ! VS( cur, "_employed" ) && VS( cur, "_discouraged" ) )
		++i;

// total working + discouraged workers
v[1] = VS( CAPMKTL1, "L1" ) + VS( CONSMKTL1, "L2" ) + i * V( "Lscale" );
	
RESULT( 1 - v[1] / V( "Le" ) )					// unemployed share


EQUATION( "Us" )
/*
Short term unemployment rate (workers unemployed for less than 1 period)
*/

i = 0;											// count the fresh unempl.
CYCLE( cur, "Worker" )
	if ( ! VS( cur, "_employed" ) && VS( cur, "_Tu" ) <= 1 )
		++i;

RESULT( i * V( "Lscale" ) / V( "Le" ) )


EQUATION( "applAvg" )
/*
Number of worker applications for firms in sector 2
Required to make sure all workers have applied for jobs (if applicable)
*/

// sum ( applications ) * scale / labor supply
RESULT( SUM( "_appl" ) * V( "Lscale" ) / V( "Le" ) )


EQUATION( "dUe" )
/*
Effective variation in the unemployment, SUBJECT TO LIMITS
*/

v[1] = VL( "Ue", 1 );							// t-1 period unemployment
v[2] = VS( PARENT, "mLim" );					// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Ue" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limit
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "wAvg" )
/*
Average wages received by workers (including unemployment benefits)
Also updates other worker level wage statistics at once:
	wAvgEmp: average wage of employed workers (excluding unemployment benefits)
	wLogSDEmp: employed workers wage standard deviation of wage log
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
		v[3] += log( v[0] );					// sum of log wages
		v[4] += pow( log( v[0] ), 2 );			// sum of squared log wages
		
		++j;
	}
	
	++i;
}

if ( j > 0 )
{
	v[5] = v[2] / j;							// average of wages
	v[6] = sqrt( ( v[4] / j ) - pow( v[3] / j, 2 ) );// SD of log wages
}
else
{
	v[5] = CURRENT;
	v[6] = 0;
}

// write results into dummy vars
WRITE( "wAvgEmp", v[5] );						// average employed wage SD
WRITE( "wLogSDEmp", v[6] );						// log wage SD

RESULT( i > 0 ? v[1] / i : CURRENT )			// average wage + benefits


EQUATION( "sAvg" )
/*
Average workers compound skills in all sectors
*/

if ( VS( PARENT, "flagWorkerLBU" ) == 0 )		// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1

RESULT( AVE( "_s" ) )							// average compound skills


EQUATION( "sTavg" )
/*
Average workers tenure skills in all sectors
Also updates:
	sTsd: workers tenure skills standard deviation in all sectors
	sVavg: average workers vintage skills in all sectors
	sVsd: workers vintage skills standard deviation in all sectors
*/

h = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( h == 0 )									// no learning?
	END_EQUATION( 1 );							// avg skills = 1

v[0] = v[1] = v[2] = v[3] = i = 0;				// accumulators
CYCLE( cur, "Worker" )
{
	v[4] = VS( cur, "_sT" );
	v[5] = VS( cur, "_sV" );
	v[0] += v[4];								// sum of tenure skills
	v[1] += pow( v[4], 2 );						// sum of square skills
	v[2] += v[5];								// sum of vintage skills
	v[3] += pow( v[5], 2 );						// sum of square skills
	i++;
}

v[6] = sqrt( ( v[1] / i ) - pow( v[0] / i, 2 ) );// SD of tenure skills
v[7] = sqrt( ( v[3] / i ) - pow( v[2] / i, 2 ) );// SD of vintage skills

// write results into parameters
WRITE( "sTsd", v[6] );							// tenure skills SD
WRITE( "sVavg", v[2] / i );						// average vintage skills
WRITE( "sVsd", v[7] );							// vintage skills SD

RESULT( v[0] / i )


EQUATION( "sTmax" )
/*
Maximum workers tenure skills in all sectors
*/

i = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// max skills = 1

v[0] = 1;										// current maximum
CYCLE( cur, "Worker" )
{
	v[1] = VS( cur, "_sT" );					// worker current tenure skills
	if ( v[1] > v[0] )
		v[0] = v[1];							// save maximum					
}

RESULT( v[0] )


EQUATION( "sTmin" )
/*
Minimum workers tenure skills in all sectors
*/

i = VS( PARENT, "flagWorkerLBU" );				// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// min skills = 1
	
v[0] = DBL_MAX;									// current minimum
CYCLE( cur, "Worker" )
{
	v[1] = VS( cur, "_sT" );					// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "sTsd", "sTavg" )
/*
Workers tenure skills standard deviation in all sectors.
Updated in 'sTavg'. 
*/

EQUATION_DUMMY( "sVavg", "sTavg" )
/*
Average workers vintage skills in all sectors.
Updated in 'sTavg'. 
*/

EQUATION_DUMMY( "sVsd", "sTavg" )
/*
Workers vintage skills standard deviation in all sectors.
Updated in 'sTavg'. 
*/

EQUATION_DUMMY( "wAvgEmp", "" )
/*
Average wage received by employed workers (excluding unemployment benefits)
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wLogSDEmp", "" )
/*
Employed workers wage standard deviation of wage log
Updated in 'wAvg'. 
*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
