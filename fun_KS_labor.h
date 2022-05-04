/******************************************************************************

	LABOR MARKET OBJECT EQUATIONS
	-----------------------------

	Written by Marcelo C. Pereira, University of Campinas

	Copyright Marcelo C. Pereira
	Distributed under the GNU General Public License

	Equations that are specific to the Labor Market objects in the K+S LSD
	model are coded below.

 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "Ged" )
/*
Public expenditure on education
*/
RESULT( VS( PARENT, "flagEduc" ) == 0 ? 0 :
		V( "epsilonEd" ) * VLS( PARENT, "GDPnom", 1 ) )


EQUATION( "Gtrain" )
/*
Public expenditure on unemployed worker training
*/
RESULT( V( "Ltrain" ) * V( "GammaCost" ) * V( "wAvg" ) )


EQUATION( "Ls" )
/*
Effective work force (labor) size
Increase workforce if full employment and flagAddWorkers is set to 1
Result is scaled according to the defined scale
*/

v[1] = V( "Lscale" );							// labor scaling
v[2] = V( "delta" );							// population growth rate

i = COUNT( "Worker" );							// count the worker objects
h = i * v[1];									// adjust for scale

// growing workforce and demand is higher than labor supply?
if ( VS( CAPSECL1, "L1d" ) + VS( CONSECL1, "L2d" ) > h )
	v[2] += V( "deltaF" );						// lump grow in labor supply

v[0] = round( CURRENT * ( 1 + v[2] ) );			// update population
j = ceil( v[0] / v[1] ) * v[1];					// rounded-up effective population

if ( j > h )									// growing?
{
	v[3] = V( "wU" );							// unemployed wage (benefit)
	v[4] = V( "Tc" );							// contract term
	v[5] = VS( PARENT, "flagWorkerLBU" );		// learning mode

	if ( v[5] == 1 || v[5] == 3 )				// vintage skills in use?
		v[6] = V( "sigma" );					// public vintage skills
	else
		v[6] = INISKILL;

	for ( ; j > h ; h += v[1] )					// add missing workers
	{
		cur = ADDOBJL( "Worker", T - 1 );		// insert object to be updated
		ADDHOOKS( cur, WORKERHK );				// add object hooks
		set_education( cur );					// draw education

		WRITES( cur, "_ID", ++i );				// new ID
		WRITES( cur, "_Tc", v[4] );				// set work contract term,
		WRITES( cur, "_wRes", v[3] );			// reservation wage
		WRITES( cur, "_emig", 0 );
		WRITES( cur, "_employed", 0 );

		for ( i = 1; i <= 8; ++i )				// lagged wage memory
			WRITELLS( cur, "_w", v[3], T - 1, i );

		WRITELLS( cur, "_sV", v[6], T - 1, 1 );
		WRITELLS( cur, "_sT", INISKILL, T - 1, 1 );
	}
}
else
	for ( k = 0; j < h && k < i; ++k )			// shrink labor force if needed
	{
		cur = RNDDRAW_FAIR( "Worker" );			// pick worker at chance
		if ( ! VS( cur, "_emig" ) )				// not already emigrating?
		{
			WRITES( cur, "_emig", 1 );			// mark for emigration
			h -= v[1];							// account scaled emigrants
		}
	}

RESULT( v[0] )


EQUATION( "emig" )
/*
Number of leaving emigrants
*/

VS( CAPSECL1, "fires1" );						// make sure firing is done
VS( CONSECL1, "fires2" );						// in both sectors

v[1] = V( "Lscale" );							// labor scaling

v[0] = 0;										// emigrant counter
CYCLE_SAFE( cur, "Worker" )
	if ( VS( cur, "_emig" ) )					// emigrating?
	{
		DELETE( cur );							// remove from country
		v[0] += v[1];
	}

RESULT( v[0] )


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
	v[1] = V( "psi1" );							// inflation adjust. parameter
	v[2] = V( "psi2" );							// general prod. adjust. param.
	v[3] = V( "psi3" );							// unemploym. adjust. parameter
	v[4] = VS( FINSECL1, "piT" );				// target inflation
	v[5] = VLS( CONSECL1, "dCPIb", 1 );			// current inflation
	v[6] = VLS( PARENT, "dAb", 1 );				// general productivity variat.
	v[7] = VL( "dUeB", 1 );						// unemployment variation

	v[0] = CURRENT * ( 1 + v[4] + v[1] * ( v[5] - v[4] ) + v[2] * v[6] +
					   v[3] * v[7] );
	v[0] = max( v[0], V( "wMinPol" ) );			// adjust to minimum if needed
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
	v[5] = VLS( CONSECL1, "dCPIb", 1 );			// inflation variation
	v[6] = VLS( PARENT, "dAb", 1 );				// general productivity variat.
	v[7] = VL( "dUeB", 1 );						// unemployment variation

	v[0] *= 1 + ( v[1] * v[5] + v[2] * v[6] + v[3] * v[7] ) * v[4];
}

RESULT( v[0] < v[8] ? v[8] : v[0] )


EQUATION( "wU" )
/*
Unemployment benefit ("wage") paid by government
*/
RESULT( V( "phi" ) * VL( "wAvg", 1 ) )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "Bon" )
/*
Total (nominal) bonuses
*/
RESULT( SUM( "_Bon" ) * V( "Lscale" ) )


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


EQUATION( "TaxW" )
/*
Total taxes paid by workers on wages
*/
RESULT( SUM( "_TaxW" ) )


EQUATION( "Ue" )
/*
Effective unemployment rate excluding discouraged workers
Also updates:
	U: Unemployment rate including discouraged workers
	U1, U2, U3: Category-level unemployment rate including discouraged
	Us: Short term unemployment rate (workers unemployed for less than 1 period)
	TeAvg: Average number of periods in the current job
*/

v[7] = V( "Ls" );								// available workers
v[8] = V( "Lscale" );							// labor scaling

h = i = j = k = v[1] = v[2] = v[3] = 0;			// count unemployed by type
v[4] = v[5] = v[6] = 0;							// available category workers
CYCLE( cur, "Worker" )
{
	v[9] = VS( cur, "_cat" );					// worker category

	if ( ! VS( cur, "_employed" ) )
	{
		++h;									// not employed

		if ( VS( cur, "_discouraged" ) )
			++i;								// and not searching for work

		if ( VS( cur, "_Tu" ) <= 1 )
			++j;								// and briefly unemployed

		++ v[ ( int ) v[9] ];					// by-category unemployed
	}
	else
		k += VS( cur, "_Te" );					// add time in job

	++ v[ ( int ) v[9] + 3 ];					// by category workers
}

v[10] = v[7] - ( h - j ) * v[8];				// long-term unemployed workers
v[11] = v[7] - h * v[8];						// employed workers
v[12] = v[7] - i * v[8];						// non-discouraged total workers

WRITE( "U", h * v[8] / v[7] );
WRITE( "Us", v[10] > 0 ? j * v[8] / v[10] : 1 );
WRITE( "TeAvg", v[11] > 0 ? k * v[8] / v[11] : 0 );
WRITES( LABSTAL1, "U1", v[4] > 0 ? v[1] / v[4] : 0 );
WRITES( LABSTAL1, "U2", v[5] > 0 ? v[2] / v[5] : 0 );
WRITES( LABSTAL1, "U3", v[6] > 0 ? v[3] / v[6] : 0 );

RESULT( v[12] > 0 ? ( h - i ) * v[8] / v[12] : 1 )


EQUATION( "W" )
/*
Total (nominal) wages
*/
RESULT( SUM_CND( "_w", "_employed", ">", 0 ) * V( "Lscale" ) )


EQUATION( "appl" )
/*
Number of worker applications for jobs
*/
RESULT( SUM( "_appl" ) * V( "Lscale" ) )


EQUATION( "dUeB" )
/*
Notional unemployment (bounded) rate of change
Used for wages adjustment only
*/
RESULT( mov_avg_bound( THIS, "Ue", VS( PARENT, "mLim" ), VS( PARENT, "mPer" ) ) )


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
	END_EQUATION( INISKILL );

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

v[0] /= i;

if ( h >= 2 )
{
	WRITE( "sTavg", v[1] / i );
	WRITE( "sTsd", sqrt( max( ( v[2] / i ) - pow( v[1] / i, 2 ), 0 ) ) );
	WRITE( "sTmax", v[5] );
	WRITE( "sTmin", v[6] );
}
else
{
	WRITE( "sTavg", INISKILL );
	WRITE( "sTsd", 0 );
	WRITE( "sTmax", INISKILL );
	WRITE( "sTmin", INISKILL );
}

if ( h == 1 || h == 3 )
{
	WRITE( "sVavg", v[3] / i );
	WRITE( "sVsd", sqrt( max( ( v[4] / i ) - pow( v[3] / i, 2 ), 0 ) ) );
}
else
{
	WRITE( "sVavg", INISKILL );
	WRITE( "sVsd", 0 );
}

RESULT( v[0] )


EQUATION( "wAvg" )
/*
Average wage received by workers (excluding bonus & unemployment benefits)
*/
v[0] = AVE_CND( "_w", "_employed", ">", 0 );
RESULT( ! isnan( v[0] ) ? v[0] : CURRENT )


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
