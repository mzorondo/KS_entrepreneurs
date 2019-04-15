/******************************************************************************

	STATISTICS EQUATIONS
	--------------------

	Equations that are not required for the model to run but may produce
	useful country- or sector-level statistics for analysis.
 
 ******************************************************************************/

/*=========================== TO REMOVE STATS ================================*/

EQUATION( "Q2leg" )
/*
Total planned output before labor/financial constraints in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Q2fLeg" ) )			// add up firms unconstr. prod.


EQUATION( "Q2dLeg" )
/*
Total desired real output of consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Q2dLeg" ) )			// add up firms desired production

 
/*========================= COUNTRY-LEVEL STATS ==============================*/

EQUATION( "DebGDP" )
/*
Government debt on GDP ratio
*/
RESULT( VS( GRANDPARENT, "Deb" ) / VS( GRANDPARENT, "GDP" ) )


EQUATION( "DefGDP" )
/*
Government deficit on GDP ratio
*/
RESULT( VS( GRANDPARENT, "Def" ) / VS( GRANDPARENT, "GDP" ) )


EQUATION( "GDI" )
/*
Gross domestic income (real terms)
*/
RESULT( ( VS( CAPMKTL2, "W1" ) + VS( CONSMKTL2, "W2" ) +
		  VS( SECSTL2, "Pi1" ) + VS( SECSTL2, "Pi2" ) + 
		  VS( FINMKTL2, "PiB" ) + ( VS( GRANDPARENT, "G" ) - 
		  VS( GRANDPARENT, "Tax" ) ) ) / 
		  VS( CONSMKTL2, "CPI" ) + VS( SECSTL2, "SIr" ) )


/*========================= FINANCIAL SECTOR STATS ===========================*/

EQUATION( "BadDeb" )
/*
Total banking sector bad debt (defaults) on the period
*/
RESULT( SUMS( FINMKTL2, "_BadDeb" ) )			// sum-up banks loans


EQUATION( "BadDebAcc" )
/*
Bank accumulated losses from bad debt
*/
RESULT( CURRENT + VS( FINMKTL2, "BadDeb" ) )


EQUATION( "Bda" )
/*
Firms financial fragility defined as the ratio between accumulated bad debt (loans
in default) and total bank assets (stock of loans)
*/
RESULT( SUMS( FINMKTL2, "_Bda" ) )				// sum-up banks fragility


EQUATION( "Bfail" )
/*
Number of failing banks
*/

VS( FINMKTL2, "NWb" );							// make sure it is updated

// add-up failed banks
i = 0;											// bank fail counter
CYCLES( FINMKTL2, cur, "Bank" )
	if ( VS( cur, "_GbailB" ) > 0 )
		++i;

RESULT( i )


EQUATION( "Cl" )
/*
Total number of firm clients (customers) of the banking sector
*/

VS( FINMKTL2, "NWb" );							// make sure it is updated

RESULT( SUMS( FINMKTL2, "_Cl" ) )				// sum-up banks clients


EQUATION( "HHIb" )
/*
Normalized Herfindahl-Hirschman index for banking sector
*/

v[1] = i = 0;									// index accumulator & counter
CYCLES( FINMKTL2, cur, "Bank" )
{
	v[1] += pow( VS( cur, "_fB" ), 2 );
	++i;
}
	
RESULT( i > 1 ? ( v[1] - 1.0 / i ) / ( 1 - 1.0 / i ) : 1 )	// normalize HHI


EQUATION( "HPb" )
/*
Hymer-Pashigian index for banking sector
*/

v[0] = 0;										// index accumulator
CYCLES( FINMKTL2, cur, "Bank" )
	v[0] += fabs( VLS( cur, "_fB", 1 ) - VS( cur, "_fB" ) );// sum share changes

RESULT( v[0] )	


EQUATION( "Loans" )
/*
Total banking sector loans (non-defaulted)
*/

VS( FINMKTL2, "NWb" );							// make sure it is updated

RESULT( SUMS( FINMKTL2, "_Loans" ) )			// sum-up banks loans


EQUATION( "PiB" )
/*
Total banking sector profits (losses)
*/
RESULT( SUMS( FINMKTL2, "_PiB" ) )				// sum-up banks profits


EQUATION( "TC" )
/*
Total credit supply provided by banks to firms.
Negative value (-1) means unlimited credit.
*/

if ( VS( GRANDPARENT, "flagCreditRule" ) != 1 )
	END_EQUATION( -1 );

RESULT( SUMS( FINMKTL2, "_TC" ) )				// sum-up banks credit supply


/*======================= CAPITAL-GOOD SECTOR STATS ==========================*/

EQUATION( "D1" )
/*
Potential demand (orders) received by firms in capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_D1" ) )				// add up firms plan. production


EQUATION( "Deb1" )
/*
Total debt of capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_Deb1" ) )			// add up firms expectations


EQUATION( "HHI1" )
/*
Normalized Herfindahl-Hirschman index for capital-good sector
*/

v[1] = i = 0;									// index accumulator & counter
CYCLES( CAPMKTL2, cur, "Firm1" )
{
	v[1] += pow( VS( cur, "_f1" ), 2 );			// add the squared market shares
	++i;
}

RESULT( i > 1 ? ( v[1] - 1.0 / i ) / ( 1 - 1.0 / i ) : 1 )	// normalize HHI	


EQUATION( "HP1" )
/*
Hymer-Pashigian index for capital-good sector
*/

v[0] = 0;										// index accumulator
CYCLES( CAPMKTL2, cur, "Firm1" )
	v[0] += fabs( VLS( cur, "_f1", 1 ) - VS( cur, "_f1" ) );// sum share changes

RESULT( v[0] )	


EQUATION( "NW1" )
/*
Total net wealth (free cash) of firms in capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_NW1" ) )				// add up firms planned prod.


EQUATION( "Pi1" )
/*
Total profits of capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_Pi1" ) )				// add up firms profits


EQUATION( "Q1" )
/*
Total planned output of firms in capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_Q1" ) )				// add up firms plan. production


EQUATION( "Q1e" )
/*
Total effective real output (orders) of capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_Q1e" ) )				// add up firms eff. production


EQUATION( "S1" )
/*
Total sales of capital-good sector
*/
RESULT( SUMS( CAPMKTL2, "_S1" ) )				// add up firms revenues


EQUATION( "age1avg" )
/*
Average age of firms in capital-good sector
*/

v[0] = 0;										// firm age accumulator
CYCLES( CAPMKTL2, cur, "Firm1" )
	v[0] += t - VS( cur, "_t1ent" ) + 1;
	
RESULT( v[0] / VS( CAPMKTL2, "F1leg" ) )


/*======================= CONSUMER-GOOD SECTOR STATS =========================*/

EQUATION( "A2posChg" )
/*
Average productivity of post-change firms in consumption-good sector
*/

v[0] = v[1] = 0;								// productivity/output accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	if ( VS( cur, "_postChg" ) )				// pre-change?
	{
		v[2] = VS( cur, "_A2e" );
		v[3] = VS( cur, "_Q2leg" );
		if ( is_finite( v[2] ) && is_finite( v[3] ) )
		{
			v[0] += v[2] * v[3];
			v[1] += v[3];
		}
	}

RESULT( ( v[1] > 0 ) ? v[0] / v[1] : 0 )		// sum ( prod. * output ) / output


EQUATION( "A2preChg" )
/*
Average productivity of pre-change firms in consumption-good sector
*/

v[0] = v[1] = 0;								// productivity/output accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		v[2] = VS( cur, "_A2e" );
		v[3] = VS( cur, "_Q2leg" );
		if ( is_finite( v[2] ) && is_finite( v[3] ) )
		{
			v[0] += v[2] * v[3];
			v[1] += v[3];
		}
	}

RESULT( ( v[1] > 0 ) ? v[0] / v[1] : 0 )		// sum ( prod. * output ) / output


EQUATION( "A2sdPosChg" )
/*
Standard deviation of log productivity of post-change firms in consumption-good sector
*/

v[1] = VS( CONSMKTL2, "A2posChg" );				// average productivity
if ( v[1] <= 0 )
	END_EQUATION( 0 );							// probably no firm left

v[1] = log( v[1] );

i = 0;											// valid cases count
v[0] = 0;										// square difference accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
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


EQUATION( "A2sdPreChg" )
/*
Standard deviation of log productivity of pre-change firms in consumption-good sector
*/

v[1] = VS( CONSMKTL2, "A2preChg" );				// average productivity
if ( v[1] <= 0 )
	END_EQUATION( 0 );							// probably no firm left

v[1] = log( v[1] );

i = 0;											// valid cases count
v[0] = 0;										// square difference accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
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


EQUATION( "B2payers" )
/*
Number of bonus paying firms in consumption-good sector
*/

i = 0;											// firm counter
CYCLES( CONSMKTL2, cur, "Firm2" )
	if ( VS( cur, "_B2leg" ) > 0 )
		++i;

RESULT( i )


EQUATION( "CIr" )
/*
Total real canceled investment in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_CI" ) / VS( CONSMKTL2, "m2" ) )	


EQUATION( "D2e" )
/*
Demand expectation of firms in consumer-good sector
*/
RESULT( SUMS( CONSMKTL2, "_D2e" ) )				// add up firms expectations


EQUATION( "Deb2" )
/*
Total debt of consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Deb2" ) )			// add up firms expectations


EQUATION( "EIr" )
/*
Total real expansion investment in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_EI" ) / VS( CONSMKTL2, "m2" ) )	


EQUATION( "HHI2" )
/*
Normalized Herfindahl-Hirschman index for consumption-good sector
*/

v[1] = j = 0;									// index accumulator & counter
CYCLES( CONSMKTL2, cur, "Firm2" )
{
	v[1] += pow( VS( cur, "_f2" ), 2 );			// add the squared market shares
	++j;
}

RESULT( j > 1 ? ( v[1] - 1.0 / j ) / ( 1 - 1.0 / j ) : 1 )	// normalize HHI	


EQUATION( "HP2" )
/*
Hymer-Pashigian index for consumption-good sector
*/

v[0] = 0;										// index accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	v[0] += fabs( VLS( cur, "_f2", 1 ) - VS( cur, "_f2" ) );// sum share changes

RESULT( v[0] )	


EQUATION( "K" )
/*
Total capital employed by firms in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_K" ) )				// add up firms capital stock


EQUATION( "Kd" )
/*
Total desired capital stock of firms in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Kd" ) )			// add up firms desired capital


EQUATION( "L2uAvg" )
/*
Average labor utilization in firms in consumption-good sector
Weighted by number of workers
*/

v[0] = 0;										// labor demand accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	v[0] += VS( cur, "_L2u" ) * VS( cur, "_L2");

v[1] = VS( CONSMKTL2,  "L2" );

RESULT( ( v[1] == 0 ) ? 0 : v[0] / v[1] )


EQUATION( "NW2" )
/*
Total net wealth (free cash) of firms in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_NW2" ) )				// add up firms planned prod.


EQUATION( "Pi2" )
/*
Total profits of consumer-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Pi2" ) )				// add up firms profits


EQUATION( "Q2" )
/*
Total planned output before labor/financial constraints in consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Q2" ) )				// add up firms planned prod.


EQUATION( "Q2u" )
/*
Average capacity utilization of consumption-good sector
*/
RESULT( AVES( CONSMKTL2, "_Q2u" ) )				// firm's average utilization


EQUATION( "Q2d" )
/*
Total desired real output of consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_Q2d" ) )				// add up firms desired production


EQUATION( "S2" )
/*
Total sales of consumption-good sector
*/
RESULT( SUMS( CONSMKTL2, "_S2" ) )				// add up firms revenues


EQUATION( "age2avg" )
/*
Average age of firms in consumption-good sector
*/

v[0] = 0;										// firm age accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	v[0] += t - VS( cur, "_t2ent" ) + 1;
	
RESULT( v[0] / VS( CONSMKTL2, "F2leg" ) )


EQUATION( "cred2c" )
/*
Total credit constraint of firms in consumer-good sector
*/
RESULT( SUMS( CONSMKTL2, "_cred2c" ) )			// add up firms credit constraint


EQUATION( "l2norm" )
/*
Average (weighted by effective production) unfilled demand
competitiveness of firms in consumption-good sector rescaled to the [0,1] range
*/

v[1] = VS( CONSMKTL2, "l2min" );
v[2] = VS( CONSMKTL2, "l2max" );

RESULT( v[2] > v[1] ? ( VS( CONSMKTL2, "l2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "mu2avg" )
/*
Weighted average mark-up of consumption-good sector
*/
RESULT( WHTAVES( CONSMKTL2, "_mu2", "_f2" ) )	// add up firms credit constraint


EQUATION( "noWorker2" )
/*
Share of operating firms with no worker hired in consumption-good sector
*/

v[0] = v[1] = 0;								// no worker firm accumulator
CYCLES( CONSMKTL2, cur, "Firm2" )
	if ( ! VS( cur, "_entrant2leg" ) && VS( cur, "_L2" ) == 0 )
	{
		v[0]++;
		v[1] += VS( cur, "_f2" );
	}
	
v[0] /= VS( CONSMKTL2, "F2leg" );

if ( v[0] > 0.2 && v[1] > 0.1 )
	LOG( "\n Too many firms without workers (t=%d): noWorker2=%.2lf f2sum=%.2lf", 
		 t, v[0], v[1] );

RESULT( v[0] )


EQUATION( "p2norm" )
/*
Average (weighted by effective production) price competitiveness of 
firms in consumption-good sector rescaled to the [0,1] range
*/

v[1] = VS( CONSMKTL2, "p2min" );
v[2] = VS( CONSMKTL2, "p2max" );

RESULT( v[2] > v[1] ? ( VS( CONSMKTL2, "p2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "q2norm" )
/*
Average (weighted by effective production) product quality
competitiveness of firms in consumption-good sector rescaled to the [0,1] range
*/

v[1] = VS( CONSMKTL2, "q2min" );
v[2] = VS( CONSMKTL2, "q2max" );

RESULT( v[2] > v[1] ? ( VS( CONSMKTL2, "q2avg" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "q2posChg" )
/*
Average product quality in consumer-good sector (weighted by output) 
of post-change firms
*/

v[0] = v[1] = 0;								// quality/production acumulators

CYCLES( CONSMKTL2, cur, "Firm2" )				// scan all firms
	if ( VS( cur, "_postChg" ) )				// post-change?
	{
		v[1] += v[2] = VS( cur, "_Q2eLeg" );
		v[0] += VS( cur, "_q2" ) * v[2];
	}

RESULT( v[1] <= 0 ? NAN : v[0] / v[1] )			


EQUATION( "q2preChg" )
/*
Average product quality in consumer-good sector (weighted by output) 
of pre-change firms
*/

v[0] = v[1] = 0;								// quality/production acumulators

CYCLES( CONSMKTL2, cur, "Firm2" )				// scan all firms
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		v[1] += v[2] = VS( cur, "_Q2eLeg" );
		v[0] += VS( cur, "_q2" ) * v[2];
	}

RESULT( v[1] <= 0 ? NAN : v[0] / v[1] )			


EQUATION( "w2oMin" )
/*
Lowest wage offered by a firm in consumption-good sector
*/

setT *offers = & V_EXTS( GRANDPARENT, KScountry, firms2wo );// wage offers list

v[0] = DBL_MAX;									// current maximum
for ( it = offers->begin(); it != offers->end(); ++it )
	if ( it->attr1 < v[0] )
		v[0] = it->attr1;

RESULT( v[0] )									// worse offer value


EQUATION( "w2realPosChg" )
/*
Weighted average real wage paid by post-change firms in consumption-good sector
*/

i = v[0] = 0;									// worker counter/wage average

CYCLES( CONSMKTL2, cur, "Firm2" )				// scan all firms
	if ( VS( cur, "_postChg" ) )				// post-change?
	{
		i += j = VS( cur, "_L2" );
		v[0] +=  VS( cur, "_w2avg" ) * j;
	}

if ( i <= 0 )									// no worker?
	v[0] = NAN;
else
	v[0] = v[0] / i / VS( CONSMKTL2, "CPIleg" );// compute average

RESULT( v[0] )			


EQUATION( "w2realPreChg" )
/*
Weighted average real wage paid by pre-change firms in consumption-good sector
*/

i = v[0] = 0;									// worker counter/wage average

CYCLES( CONSMKTL2, cur, "Firm2" )				// scan all firms
	if ( ! VS( cur, "_postChg" ) )				// pre-change?
	{
		i += j = VS( cur, "_L2" );
		v[0] +=  VS( cur, "_w2avg" ) * j;
	}

if ( i <= 0 )									// no worker?
	v[0] = NAN;
else
	v[0] = v[0] / i / VS( CONSMKTL2, "CPIleg" );// compute average

RESULT( v[0] )			


/*============================= LABOR STATS ==================================*/

EQUATION( "Lent" )
/*
Entry rate of labor (hires over total labor)
*/
RESULT( ( VS( CAPMKTL2, "hires1" ) + VS( CONSMKTL2, "hires2" ) ) / 
		VS( LABMKTL2, "Le" ) )


EQUATION( "Lext" )
/*
Exit rate of labor (fires+quits+retires over labor employed)
*/

v[1] = VS( CAPMKTL2, "fires1" ) + VS( CAPMKTL2, "quits1" ) + 
	   VS( CAPMKTL2, "retires1" ) + VS( CONSMKTL2, "fires2" ) +
	   VS( CONSMKTL2, "quits2" ) + VS( CONSMKTL2, "retires2" );

RESULT( v[1] / VS( LABMKTL2, "Le" ) )


EQUATION( "TuAvg" )
/*
Average number of periods of unemployment for unemployed workers
*/

i = j = 0;										// counters

CYCLES( LABMKTL2, cur, "Worker" )				// consider all workers
	if ( ! VS( cur, "_employed" ) )				// but account only unemployed
	{
		++i;									// add unemployed
		j += VS( cur, "_Tu" );					// add unemployment periods
	}

RESULT( ( i > 0 ) ? j / ( double ) i : 0 )


EQUATION( "V" )
/*
Effective vacancy rate (unfilled positions over total labor supply)
*/

if ( t == 1 )
	v[0] = 0;									// ignore initial vacancy
else
	v[0] = ( VS( CAPMKTL2, "JO1" ) + VS( CONSMKTL2, "JO2" ) ) / 
		   VS( LABMKTL2, "Le" ) ;

RESULT( v[0] )


EQUATION( "part" )
/*
Participation rate of the work force (employed + looking for jobs)
*/

i = 0;											// counter

CYCLES( LABMKTL2, cur, "Worker" )				// consider all workers
	// but account only employed or searching workers
	if ( VS( cur, "_employed" ) || VS( cur, "_appl" ) > 0 )
		++i;

RESULT( i * VS( LABMKTL2, "Lscale" ) / VS( LABMKTL2, "Le" ) )


EQUATION( "wAvgReal" )
/*
Average real wages received by workers (including unemployment benefits)
Also updates several worker level wage/income statistics at once:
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

int scale = VS( LABMKTL2, "Lscale" );			// workers per object
h = i = j = k = 0;								// counters
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators
v[11] = v[12] = v[13] = v[14] = 0;
v[21] = v[22] = v[23] = v[24] = 0;
v[5] = v[15] = v[25] = DBL_MAX;					// minimum register

CYCLES( LABMKTL2, cur, "Worker" )				// count scaled workers
	++j;
CYCLES( CAPMKTL2, cur, "Firm1" )				// count firms (after entry-exit)
	++h;
CYCLES( CONSMKTL2, cur, "Firm2" )
	++h;
h += j * scale;									// number of worker+firm objects
	
double *rank1 = new double[ j ];				// allocate space for rank
double *rank2 = new double[ h ];				// allocate space for indiv. rank

CYCLES( LABMKTL2, cur, "Worker" )				// consider all workers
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

CYCLES( CAPMKTL2, cur, "Firm1" )				// consider sector 1 firm owners
	rank2[ k++ ] = max( VS( cur, "_NW1leg" ) - VLS( cur, "_NW1leg", 1 ), 0 );
												// Positive net wealth change

CYCLES( CONSMKTL2, cur, "Firm2" )				// consider sector 2 firm owners
	rank2[ k++ ] = max( VS( cur, "_NW2leg" ) - VLS( cur, "_NW2leg", 1 ), 0 );
												// Positive net wealth change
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

v[0] = ( t == 1 ) ? 1 : VS( CONSMKTL2, "CPIleg" );	// handle initial period

// write results into dummy vars
WRITES( LABSTL2, "wMax", v[4] );				// max wage
WRITES( LABSTL2, "wMin", v[5] );				// min wage
WRITES( LABSTL2, "wLogSD", v[7] );				// log wage SD
WRITES( LABSTL2, "wGini", v[10] );				// Gini index
WRITES( LABSTL2, "wsAvg", v[16] );				// average satisficing wage
WRITES( LABSTL2, "wsMax", v[14] );				// max satisficing wage
WRITES( LABSTL2, "wsMin", v[15] );				// min satisficing wage
WRITES( LABSTL2, "wsLogSD", v[17] );			// log satisficing wage SD
WRITES( LABSTL2, "wrAvg", v[26] );				// average requested wage
WRITES( LABSTL2, "wrMax", v[24] );				// max requested wage
WRITES( LABSTL2, "wrMin", v[25] );				// min requested wage
WRITES( LABSTL2, "wrLogSD", v[27] );			// log requested wage SD
WRITES( MACSTL2, "Gini", v[20] );				// overall Gini index

RESULT( v[6] / v[0] )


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

CYCLES( LABMKTL2, cur, "Worker" )				// consider all workers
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
v[7] = ( t == 1 ) ? 1 : VS( CONSMKTL2, "CPIleg" );	// handle initial period
v[0] = ( v[7] > 0 ) ? v[6] / v[7] : CURRENT;	// handle invalid CPI

RESULT( is_inf( v[0] ) ? CURRENT : v[0] )		// handle degenerate runs


/*============================ FIRM-LEVEL STATS ==============================*/

EQUATION( "_f1" )
/*
Market share of firm in capital-good sector
*/
RESULT( V( "_Q1" ) / VS( PARENT, "Q1" ) )		// market share


EQUATION( "_fB" )
/*
Bank effective market share (in number of customers)
*/
RESULT( V( "_Cl" ) / VS( PARENT, "Cl" ) )		// market share


EQUATION( "_sT2avg" )
/*
Weighted average workers tenure skills of a firm in consumption-good sector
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


EQUATION( "_sV2avg" )
/*
Weighted average workers vintage skills of a firm in consumption-good sector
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
	v[3] = VINT( t, V( "_supplierLeg" ) );		// current top vintage
	v[0] = V_2S_COUNTRYS( GRANDPARENT, vintProd, 
						  T0( v[3] ) - 1, SUP( v[3] ) - 1, sVp );
}												// assume public skills
else
	v[0] /= v[1];								// weighthed average

RESULT( v[0] )


EQUATION( "_w2realAvg" )
/*
Average real wage paid by firm in consumption-good sector
*/
RESULT( V( "_w2avg" ) / VS( PARENT, "CPIleg" ) )


EQUATION( "_wReal" )
/*
Real wage received by worker
*/
RESULT( V( "_w" ) / VS( CONSMKTL2, "CPIleg" ) )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "Gini", "" )
/*
Gini index including workers all income and firm owners net cash flows.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wAvgReal", "wAvg" )
/*
Real average wage (CPI adjusted).
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wGini", "wAvg" )
/*
Wage dispersion measured by the Gini index (Jasso-Deaton formula).
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wLogSD", "wAvg" )
/*
Wage dispersion measured by the standard deviation of wage log.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wMax", "wAvg" )
/*
Highest wage.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wMaxEmp", "wAvgRealEmp" )
/*
Highest wage of employed workers.
Updated in 'wAvgRealEmp'. 
*/

EQUATION_DUMMY( "wMin", "wAvg" )
/*
Lowest wage.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wMinEmp", "wAvgRealEmp" )
/*
Lowest wage of employed workers.
Updated in 'wAvgRealEmp'. 
*/

EQUATION_DUMMY( "wrAvg", "wAvg" )
/*
Average wage requested by workers.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wrLogSD", "wAvg" )
/*
Log wage requested standard deviation.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wrMax", "wAvg" )
/*
Highest wage requested by workers.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wrMin", "wAvg" )
/*
Lowest wage requested by workers
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wsAvg", "wAvg" )
/*
Average satisficing wage of workers.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wsLogSD", "wAvg" )
/*
Log satisficing wage standard deviation.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wsMax", "wAvg" )
/*
Highest satisficing wage of workers.
Updated in 'wAvg'. 
*/

EQUATION_DUMMY( "wsMin", "wAvg" )
/*
Lowest satisficing wage of workers.
Updated in 'wAvg'. 
*/
