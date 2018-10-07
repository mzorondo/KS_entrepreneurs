/******************************************************************************

	STATISTICS EQUATIONS
	--------------------

	Equations that are not required for the model to run but may produce
	useful country- or sector-level statistics for analysis.
 
 ******************************************************************************/

/*========================= COUNTRY-LEVEL STATS ==============================*/

EQUATION( "GDI" )
/*
Gross Domestic Income (real terms)
*/

RESULT( ( VS( CAPMKTL0, "W1" ) + VS( CONSMKTL0, "W2" ) +
		  VS( CAPMKTL0, "Pi1" ) + VS( CONSMKTL0, "Pi2" ) + 
		  VS( FINMKTL0, "PiB" ) + ( V( "G" ) - V( "Tax" ) ) ) / 
		  VS( CONSMKTL0, "CPI" ) + VS( CONSMKTL0, "SI" ) )


EQUATION( "V" )
/*
Effective vacancy rate (unfilled positions over total labor supply)
*/

if ( t == 1 )
	v[0] = 0;									// ignore initial vacancy
else
	v[0] = ( VS( CAPMKTL1, "JO1" ) + VS( CONSMKTL1, "JO2" ) ) / V( "Le" ) ;

RESULT( v[0] )


EQUATION( "Lent" )
/*
Entry rate of labor (hires over total labor)
*/

RESULT( ( VS( CAPMKTL1, "hires1" ) + VS( CONSMKTL1, "hires2" ) ) / V( "Le" ) )


EQUATION( "Lext" )
/*
Exit rate of labor (fires+quits+retires over labor employed)
*/

v[1] = VS( CAPMKTL1, "fires1" ) + VS( CAPMKTL1, "quits1" ) + 
	   VS( CAPMKTL1, "retires1" ) + VS( CONSMKTL1, "fires2" ) +
	   VS( CONSMKTL1, "quits2" ) + VS( CONSMKTL1, "retires2" );

RESULT( v[1] / V( "Le" ) )


EQUATION( "wAvg" )
/*
Average wages received by workers (including unemployment benefits)
Also updates several worker level wage/income statistics at once:
	wAvgReal: real average wage (CPI adjusted)
	wMax: highest wage
	wMin: lowest wage
	wrAvg: average wage requested by workers
	wrMax: highest wage requested by workers
	wrMin: lowest wage requested by workers
	wsAvg: average satisficing wage of workers
	wsMax: highest satisficing wage of workers
	wsMin: lowest satisficing wage of workers
	wLogSD: wage dispersion measured by the standard deviation of wage log
	wrLogSD: log wage requested standard deviation
	wsLogSD: log satisficing wage standard deviation
	wGini: wage dispersion measured by the Gini index (Jasso-Deaton formula)
	Gini: Gini index including workers all income and firm owners net cash flows
Wages include unemployment benefits (if available) but not bonuses.
Income includes wages and bonuses.
*/

int scale = V( "Lscale" );						// workers per object
h = i = j = k = 0;								// counters
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators
v[11] = v[12] = v[13] = v[14] = 0;
v[21] = v[22] = v[23] = v[24] = 0;
v[5] = v[15] = v[25] = DBL_MAX;					// minimum register

CYCLE( cur, "Worker" )							// count scaled workers
	++j;
CYCLES( CAPMKTL1, cur, "Firm1" )				// count firms (after entry-exit)
	++h;
CYCLES( CONSMKTL1, cur, "Firm2" )
	++h;
h += j * scale;									// number of worker+firm objects
	
double *rank1 = new double[ j ];				// allocate space for rank
double *rank2 = new double[ h ];				// allocate space for indiv. rank

CYCLE( cur, "Worker" )							// consider all workers
{
	v[0] = VS( cur, "_w" ) + VS( cur, "_B" );	// current wage + bonus
	v[1] += v[0];								// sum of wages + bonus
	v[2] += log( v[0] );						// sum of log wages
	v[3] += pow( log( v[0] ), 2 );				// sum of squared log wages
	v[4] = max( v[0], v[4] );					// max wage
	v[5] = min( v[0], v[5] );					// min wage
	
	rank1[ i++ ] = v[0];						// insert wage in rank array
	
	for ( int worker = 0; worker < scale; ++worker )
		rank2[ k++ ] = v[0];					// same for income (wage+bonus)
	
	v[0] = VS( cur, "_wS" );					// current satisfacing wage
	v[11] += v[0];								// sum of satisfacing wages
	v[12] += log( v[0] );						// sum of log satisfacing wages
	v[13] += pow( log( v[0] ), 2 );				// sum of sq. log satisf. wages
	v[14] = max( v[0], v[14] );					// max satisfacing wage
	v[15] = min( v[0], v[15] );					// min satisfacing wage
	
	v[0] = VS( cur, "_wR" );					// current requested wage
	v[21] += v[0];								// sum of requested wages
	v[22] += log( v[0] );						// sum of log requested wages
	v[23] += pow( log( v[0] ), 2 );				// sum of sq. log req.  wages
	v[24] = max( v[0], v[24] );					// max requested wage
	v[25] = min( v[0], v[25] );					// min requested wage
}

CYCLES( CAPMKTL1, cur, "Firm1" )				// consider sector 1 firm owners
	rank2[ k++ ] = max( VS( cur, "_NW1chg" ), 0 );// Positive net wealth change

CYCLES( CONSMKTL1, cur, "Firm2" )				// consider sector 2 firm owners
	rank2[ k++ ] = max( VS( cur, "_NW2chg" ), 0 );// Positive net wealth change

// averages
v[6] = v[1] / i;								// average of wages
v[16] = v[11] / i;								// average of satisfacing wages
v[26] = v[21] / i;								// average of requested wages

// SDs
v[7] = sqrt( ( v[3] / i ) - pow( v[2] / i, 2 ) );	// SD of log wages
v[17] = sqrt( ( v[13] / i ) - pow( v[12] / i, 2 ) );// SD of log satisf. wages
v[27] = sqrt( ( v[23] / i ) - pow( v[22] / i, 2 ) );// SD of log req. wages

// sort ranks in descending order
sort( rank1, rank1 + j, greater< double >() );
sort( rank2, rank2 + h, greater< double >() );

for ( v[8] = v[9] = 0, k = 0; k < j; ++k )
{
	v[8] += ( k + 1 ) * rank1[ k ];				// sum rank x wage
	v[9] += rank1[ k ];							// sum wage
}

for ( v[18] = v[19] = 0, k = 0; k < h; ++k )
{
	v[18] += ( k + 1 ) * rank2[ k ];			// sum rank x wage
	v[19] += rank2[ k ];						// sum wage
}

delete [] rank1;
delete [] rank2;

// apply the Jasso-Deaton formula
v[10] = ( double ) ( j + 1 ) / ( j - 1 ) - 2 * v[8] / ( ( j - 1 ) * v[9] );
v[20] = ( double ) ( h + 1 ) / ( h - 1 ) - 2 * v[18] / ( ( h - 1 ) * v[19] );

v[0] = ( t == 1 ) ? 1 : VS( CONSMKTL1, "CPI" );	// handle initial period

// write results into parameters
WRITE( "wAvgReal", v[6] / v[0] );				// real wage
WRITE( "wMax", v[4] );							// max wage
WRITE( "wMin", v[5] );							// min wage
WRITE( "wLogSD", v[7] );						// log wage SD
WRITE( "wGini", v[10] );						// Gini index
WRITE( "wsAvg", v[16] );						// average satisficing wage
WRITE( "wsMax", v[14] );						// max satisficing wage
WRITE( "wsMin", v[15] );						// min satisficing wage
WRITE( "wsLogSD", v[17] );						// log satisficing wage SD
WRITE( "wrAvg", v[26] );						// average requested wage
WRITE( "wrMax", v[24] );						// max requested wage
WRITE( "wrMin", v[25] );						// min requested wage
WRITE( "wrLogSD", v[27] );						// log requested wage SD
WRITES( PARENT, "Gini", v[20] );				// overall Gini index

RESULT( v[6] )


EQUATION( "wAvgReal" )
/*
Real average wage (CPI adjusted).
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wMax" )
/*
Highest wage.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wMin" )
/*
Lowest wage.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wLogSD" )
/*
Wage dispersion measured by the standard deviation of wage log.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wGini" )
/*
Wage dispersion measured by the Gini index (Jasso-Deaton formula).
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "Gini" )
/*
Gini index including workers all income and firm owners net cash flows.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wsAvg" )
/*
Average satisficing wage of workers.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wsMax" )
/*
Highest satisficing wage of workers.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wsMin" )
/*
Lowest satisficing wage of workers.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wsLogSD" )
/*
Log satisficing wage standard deviation.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wrAvg" )
/*
Average wage requested by workers.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wrMax" )
/*
Highest wage requested by workers.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wrMin" )
/*
Lowest wage requested by workers
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wrLogSD" )
/*
Log wage requested standard deviation.
Updated in 'wAvg'. 
*/
RESULT( CURRENT )	


EQUATION( "wAvgRealEmp" )
/*
Average real wage received by employed workers (excluding unemployment benefits)
Also updates other worker level wage statistics at once:
	wMaxEmp: highest wage of employed workers
	wMinEmp: lowest wage of employed workers
*/

i = 0;											// counter
v[1] = v[2] = 0;								// accumulators
v[3] = DBL_MAX;									// minimum register

CYCLE( cur, "Worker" )							// consider all workers
	if ( VS( cur, "_employed" ) )				// account only employed
	{
		v[0] = VS( cur, "_w" ) + VS( cur, "_B" );	// current wage + bonus
		v[1] += v[0];							// sum of wages
		v[2] = max( v[0], v[2] );				// max wage
		v[3] = min( v[0], v[3] );				// min wage
		
		++i;
	}

// write results into parameters
WRITE( "wMaxEmp", v[2] );						// max wage
WRITE( "wMinEmp", v[3] );						// min wage

v[6] = ( i > 0 ) ? v[1] / i : CURRENT;			// average of wages
v[7] = ( t == 1 ) ? 1 : VS( CONSMKTL1, "CPI" );	// handle initial period
v[0] = ( v[7] > 0 ) ? v[6] / v[7] : CURRENT;	// handle invalid CPI

RESULT( is_inf( v[0] ) ? CURRENT : v[0] )		// handle degenerate runs


EQUATION( "wMaxEmp" )
/*
Highest wage of employed workers.
Updated in 'wAvgRealEmp'. 
*/
RESULT( CURRENT )	


EQUATION( "wMinEmp" )
/*
Lowest wage of employed workers.
Updated in 'wAvgRealEmp'. 
*/
RESULT( CURRENT )	


EQUATION( "part" )
/*
Participation rate of the work force (employed + looking for jobs)
*/

i = 0;											// counter

CYCLE( cur, "Worker" )							// consider all workers
	// but account only employed or searching workers
	if ( VS( cur, "_employed" ) || VS( cur, "_appl" ) > 0 )
		++i;

RESULT( i * V( "Lscale" ) / V( "LS" ) )


EQUATION( "TuAvg" )
/*
Average number of periods of unemployment for unemployed workers
*/

i = j = 0;										// counters

CYCLE( cur, "Worker" )							// consider all workers
	if ( ! VS( cur, "_employed" ) )				// but account only unemployed
	{
		++i;									// add unemployed
		j += VS( cur, "_Tu" );					// add unemployment periods
	}

RESULT( ( i > 0 ) ? j / ( double ) i : 0 )


/*========================= MARKET-LEVEL STATS ===============================*/

EQUATION( "B2" )
/*
Total bonuses paid by firms in sector 2
*/

RESULT( SUM( "_B2" ) )							// add up firms paid bonus


EQUATION( "B2payers" )
/*
Number of bonus paying firms in sector 2
*/

i = 0;											// firm counter
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_B2" ) > 0 )
		++i;

RESULT( i )


EQUATION( "NW1chg" )
/*
Total change in net wealth in sector 1
*/

RESULT( V( "NW1" ) - VL( "NW1", 1 ) )


EQUATION( "NW2chg" )
/*
Total change in net wealth in sector 2
*/

RESULT( V( "NW2" ) - VL( "NW2", 1 ) )


EQUATION( "Q2" )
/*
Total production of sector 2 (effective)
*/

RESULT( SUM( "_Q2e" ) )							// add up firms production


EQUATION( "Q2d" )
/*
Total desired production of sector 2 (effective)
*/

RESULT( SUM( "_Q2d" ) )							// add up firms desired production


EQUATION( "Q2f" )
/*
Production volume before labor/financial constraint for a firm in sector 2
*/

RESULT( SUM( "_Q2f" ) )							// add up firms unconstr. prod.


EQUATION( "Q2u" )
/*
Average capacity utilization of sector 2
*/

RESULT( AVE( "_Q2u" ) )							// firm's average utilization


EQUATION( "A2preChg" )
/*
Average productivity of pre-change firms in sector 2
*/

v[0] = v[1] = 0;								// productivity/output accumulator
CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		v[2] = VS( cur, "_A2e" );
		v[3] = VS( cur, "_Q2" );
		if ( is_finite( v[2] ) && is_finite( v[3] ) )
		{
			v[0] += v[2] * v[3];
			v[1] += v[3];
		}
	}

RESULT( ( v[1] > 0 ) ? v[0] / v[1] : 0 )		// sum ( prod. * output ) / output


EQUATION( "A2posChg" )
/*
Average productivity of post-change firms in sector 2
*/

v[0] = v[1] = 0;								// productivity/output accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// pre-change?
	{
		v[2] = VS( cur, "_A2e" );
		v[3] = VS( cur, "_Q2" );
		if ( is_finite( v[2] ) && is_finite( v[3] ) )
		{
			v[0] += v[2] * v[3];
			v[1] += v[3];
		}
	}

RESULT( ( v[1] > 0 ) ? v[0] / v[1] : 0 )		// sum ( prod. * output ) / output


EQUATION( "A2sdPreChg" )
/*
Standard deviation of log productivity of pre-change firms in sector 2
*/

v[1] = V( "A2preChg" );							// average productivity
if ( v[1] <= 0 )
	END_EQUATION( 0 );							// probably no firm left

v[1] = log( v[1] );

i = 0;											// valid cases count
v[0] = 0;										// square difference accumulator
CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		v[2] = VS( cur, "_A2e" );
		if ( is_finite( v[2] ) && v[2] > 0 )
		{
			v[0] += pow( log( v[2] ) - v[1], 2 );
			++i;
		}
	}

RESULT( ( i > 0 ) ? sqrt( v[0] / i ) : 0 )


EQUATION( "A2sdPosChg" )
/*
Standard deviation of log productivity of post-change firms in sector 2
*/

v[1] = V( "A2posChg" );							// average productivity
if ( v[1] <= 0 )
	END_EQUATION( 0 );							// probably no firm left

v[1] = log( v[1] );

i = 0;											// valid cases count
v[0] = 0;										// square difference accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// post-change?
	{
		v[2] = VS( cur, "_A2e" );
		if ( is_finite( v[2] ) && v[2] > 0 )
		{
			v[0] += pow( log( v[2] ) - v[1], 2 );
			++i;
		}
	}

RESULT( ( i > 0 ) ? sqrt( v[0] / i ) : 0 )


EQUATION( "p2norm" )
/*
Average (weighted by effective production) price competitiveness of 
firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "p2min" );
v[2] = V( "p2max" );

RESULT( v[2] > v[1] ? ( V( "p2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "l2norm" )
/*
Average (weighted by effective production) unfilled demand
competitiveness of firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "l2min" );
v[2] = V( "l2max" );

RESULT( v[2] > v[1] ? ( V( "l2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "q2norm" )
/*
Average (weighted by effective production) product quality
competitiveness of firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "q2min" );
v[2] = V( "q2max" );

RESULT( v[2] > v[1] ? ( V( "q2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "q2preChg" )
/*
Average product quality in consumer-good sector (weighted by output) 
of pre-change firms
*/

v[0] = v[1] = 0;								// quality/production acumulators

CYCLE( cur, "Firm2" )							// scan all firms
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		v[1] += v[2] = VS( cur, "_Q2e" );
		v[0] += VS( cur, "_q2" ) * v[2];
	}

RESULT( v[1] <= 0 ? NAN : v[0] / v[1] )			


EQUATION( "q2posChg" )
/*
Average product quality in consumer-good sector (weighted by output) 
of post-change firms
*/

v[0] = v[1] = 0;								// quality/production acumulators

CYCLE( cur, "Firm2" )							// scan all firms
	if ( VS( cur, "_postChg" ) )				// post-change?
	{
		v[1] += v[2] = VS( cur, "_Q2e" );
		v[0] += VS( cur, "_q2" ) * v[2];
	}

RESULT( v[1] <= 0 ? NAN : v[0] / v[1] )			


EQUATION( "w2realPreChg" )
/*
Weighted average real wage paid by pre-change firms in sector 2
*/

i = v[0] = 0;									// worker counter/wage average

CYCLE( cur, "Firm2" )							// scan all firms
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		i += j = VS( cur, "_L2" );
		v[0] +=  VS( cur, "_w2avg" ) * j;
	}

if ( i <= 0 )									// no worker?
	v[0] = NAN;
else
	v[0] = v[0] / i / V( "CPI" );				// compute average

RESULT( v[0] )			


EQUATION( "w2realPosChg" )
/*
Weighted average real wage paid by post-change firms in sector 2
*/

i = v[0] = 0;									// worker counter/wage average

CYCLE( cur, "Firm2" )							// scan all firms
	if ( VS( cur, "_postChg" ) )				// post-change?
	{
		i += j = VS( cur, "_L2" );
		v[0] +=  VS( cur, "_w2avg" ) * j;
	}

if ( i <= 0 )									// no worker?
	v[0] = NAN;
else
	v[0] = v[0] / i / V( "CPI" );				// compute average

RESULT( v[0] )			


EQUATION( "w2oMin" )
/*
Lowest wage offered by a firm in sector 2.
*/

set *offers = & V_P_COUNTRYS( PARENT, firms2wo );	// wage offers list

v[0] = DBL_MAX;									// current maximum
for ( it = offers->begin(); it != offers->end(); ++it )
	if ( it->attr1 < v[0] )
		v[0] = it->attr1;

RESULT( v[0] )									// worse offer value


EQUATION( "L2uAvg" )
/*
Average labor utilization in firms in sector 2
Weighted by number of workers
*/

v[0] = 0;										// labor demand accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_L2u" ) * VS( cur, "_L2");

v[1] = V( "L2" );

RESULT( ( v[1] == 0 ) ? 0 : v[0] / v[1] )


EQUATION( "noWorker2" )
/*
Share of operating firms with no worker hired in sector 2
*/

v[0] = v[1] = 0;								// no worker firm accumulator
CYCLE( cur, "Firm2" )
	if ( ! VS( cur, "_ind2ee" ) && VS( cur, "_L2" ) == 0 )
	{
		v[0]++;
		v[1] += VS( cur, "_f2e" );
	}
	
v[0] /= V( "F2" );

if ( v[0] > 0.2 && v[1] > 0.1 )
	LOG( "\n Too many firms without workers (t=%d): noWorker2=%.2lf f2sum=%.2lf", 
		 t, v[0], v[1] );

RESULT( v[0] )


EQUATION( "age1avg" )
/*
Average age of firms in sector 1
*/

v[0] = 0;										// firm age accumulator
CYCLE( cur, "Firm1" )
	v[0] += t - VS( cur, "_t1ent" ) + 1;
	
RESULT( v[0] / V( "F1" ) )


EQUATION( "age2avg" )
/*
Average age of firms in sector 2
*/

v[0] = 0;										// firm age accumulator
CYCLE( cur, "Firm2" )
	v[0] += t - VS( cur, "_t2ent" ) + 1;
	
RESULT( v[0] / V( "F2" ) )


EQUATION( "Hb" )
/*
Herfindahl-Hirschman concentration index for the banking sector
*/

v[0] = 0;										// square of m.s. accumulator
CYCLE( cur, "Bank" )
	v[0] += pow( VS( cur, "_fB" ), 2 );
	
RESULT( v[0] )


EQUATION( "TC" )
/*
Total credit supply provided by banks to firms.
Negative value (-1) means unlimited credit.
*/

if ( VS( PARENT, "flagCreditRule" ) != 1 )
	END_EQUATION( -1 );

RESULT( SUM( "_TC" ) )							// sum-up banks credit supply


EQUATION( "Bda" )
/*
Firms financial fragility defined as the ratio between accumulated bad debt (loans
in default) and total bank assets (stock of loans)
*/

RESULT( SUM( "_Bda" ) )							// sum-up banks fragility


EQUATION( "PiB" )
/*
Total banking sector profits (losses)
*/

RESULT( SUM( "_PiB" ) )							// sum-up banks profits


EQUATION( "NWb" )
/*
Total banking sector net worth (liquid assets)
*/

RESULT( SUM( "_NWb" ) )							// sum-up banks net worth


EQUATION( "Depo" )
/*
Total banking sector reserves (deposits on Central Bank)
*/

V( "NWb" );										// make sure it is updated

RESULT( SUM( "_Depo" ) )						// sum-up banks deposits


EQUATION( "Loans" )
/*
Total banking sector loans (non-defaulted)
*/

V( "NWb" );										// make sure it is updated

RESULT( SUM( "_Loans" ) )						// sum-up banks loans


EQUATION( "BadDeb" )
/*
Total banking sector bad debt (defaults) on the period
*/

RESULT( SUM( "_BadDeb" ) )						// sum-up banks loans


EQUATION( "BadDebAcc" )
/*
Bank accumulated losses from bad debt
*/

RESULT( CURRENT + V( "BadDeb" ) )


EQUATION( "Bfail" )
/*
Number of failing banks
*/

V( "NWb" );										// make sure it is updated

// add-up failed banks
i = 0;											// bank fail counter
CYCLE( cur, "Bank" )
	if ( VS( cur, "_GbailB" ) > 0 )
		++i;

RESULT( i )


EQUATION( "DivB" )
/*
Total banking sector distributed dividends
*/

V( "NWb" );										// make sure it is updated

RESULT( SUM( "_DivB" ) )						// sum-up banks dividends	


EQUATION( "Cl" )
/*
Total number of firm clients (customers) of the banking sector
*/

V( "NWb" );										// make sure it is updated

RESULT( SUM( "_Cl" ) )							// sum-up banks clients


/*============================ FIRM-LEVEL STATS ==============================*/

EQUATION( "_sTavg2" )
/*
Weighted average workers tenure skills of a firm in sector 2
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 1 )							// no learning by tenure mode?
	END_EQUATION( 1 );							// skills = 1

v[0] = v[1] = 0;								// accumulators
CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
{
	v[1] += v[2] = VS( it->ptr, "_Q" );			// worker current production
	v[0] += VS( it->ptr, "_sT" ) * v[2] ;		// add worker potential
}
	
RESULT( v[1] == 0 ? 0 : v[0] / v[1] )			// handle the no production case


EQUATION( "_sVavg2" )
/*
Weighted average workers vintage skills of a firm in sector 2
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 2 )							// no learning by vintage mode?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = v[1] = 0;								// accumulators
CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
{
	v[1] += v[2] = VS( it->ptr, "_Q" );			// worker current production
	v[0] += VS( it->ptr, "_sV" ) * v[2] ;		// add worker potential
}

if ( v[0] == 0 || v[1] == 0 )					// no worker hired or no prod.?
{
	v[3] = VINTAGE( t, V( "_fornit" ) );		// current top vintage
	v[0] = V_2S_COUNTRYS( GRANDPARENT, vintProd, 
						  T0( v[3] ) - 1, FIRM1( v[3] ) - 1, sVp );
}												// assume public skills
else
	v[0] /= v[1];								// weighthed average

RESULT( v[0] )


EQUATION( "_fB" )
/*
Bank effective market share (in number of customers)
*/

RESULT( V( "_Cl" ) / VS( PARENT, "Cl" ) )				// market share
