/******************************************************************************

	COUNTRY OBJECT EQUATIONS
	------------------------

	Equations that are specific to the Country objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*------------------------------ Key equations -------------------------------*/

EQUATION( "regChg" )
/*
Produces a labor market regime change at the time step defined in TregChg
If TregChg is zero, there is no regime change
Changed parameters:
	Global:
		flagIndexMinWage -> flagIndexMinWageChg
		flagHireSeq -> flagHireSeqChg
		flagHireOrder1 -> flagHireOrder1Chg
		flagFireOrder1 -> flagFireOrder1Chg
		aliq -> aliqChg
		Ts -> TsChg
		wu -> wuChg
	Firm-specific:
		flagSearchMode -> flagSearchModeChg
		flagHireOrder2 -> flagHireOrder2Chg
		flagFireOrder2 -> flagFireOrder2Chg
		flagFireRule -> flagFireRuleChg
		flagWageOffer -> flagWageOfferChg
		flagIndexWage -> flagIndexWageChg
		nQemp -> nQempChg
*/

if ( t == ( int ) V( "TregChg" ) )				// in time, replace parameters
{
	WRITE( "flagIndexMinWage", V( "flagIndexMinWageChg" ) );
	WRITE( "flagHireSeq", V( "flagHireSeqChg" ) );
	WRITE( "flagHireOrder1", V( "flagHireOrder1Chg" ) );
	WRITE( "flagFireOrder1", V( "flagFireOrder1Chg" ) );
	WRITE( "aliq", V( "aliqChg" ) );
	WRITE( "Ts", V( "TsChg" ) );
	WRITE( "wu", V( "wuChg" ) );

	if ( ( int ) V( "flagAllFirmsChg" ) == 1 )
	{
		WRITE( "flagSearchMode", V( "flagSearchModeChg" ) );
		WRITE( "flagHireOrder2", V( "flagHireOrder2Chg" ) );
		WRITE( "flagFireOrder2", V( "flagFireOrder2Chg" ) );
		WRITE( "flagFireRule", V( "flagFireRuleChg" ) );
		WRITE( "flagWageOffer", V( "flagWageOfferChg" ) );
		WRITE( "flagIndexWage", V( "flagIndexWageChg" ) );
		WRITE( "nQemp", V( "nQempChg" ) );
	}
	plog( "\n Regime changed" );
	PARAMETER;									// no more evaluate this eq.
	v[0] = 1;
}
else
	v[0] = 0;									// no change

RESULT( v[0] )
	

EQUATION( "searchProb" )
/*
Probability of searching for job in period (global)
*/

if ( V( "flagSearchDisc" ) == 1 )				// global discouragement mode?
{
	v[1] = V( "kappa" );
	v[2] = VL( "Ue", 1 );						// unemployment rate
	v[0] = v[1] * exp( - v[1] * v[2] );			// compute global prob.
}
else
	v[0] = 1.0;									// no: always search 

RESULT( v[0] )


EQUATION( "fires1e" )
/*
Apply the appropriate firing rule and count fires in sector 1 firms
*/

h = V( "Tr" );									// retiring age
k = V( "laborScale" );							// labor scaling
v[1] = V( "Le" );								// available labor force
v[2] = V( "LD1rdtot" );							// R&D labor in sector 1
v[3] = V( "LD1dtot" );							// production labor in sector 1
v[4] = V( "LD2dtot" );							// production labor in sector 2
set *workers = & V_P_COUNTRY( firms1workers );	// pointer to workers pool (s.1)

// split possible labor shortage proportionally (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] *= ( v[1] - v[2] ) / ( v[3] + v[4] );	// scaling factor

// fires in sector 1, scaled and rounded up
j = floor( ( VL( "L1e", 1 ) - v[2] - v[3] ) / k );

// order firing list
update_workers( p, workers );					// update workers attributes
order_workers( ( int ) V( "flagFireOrder1" ), workers );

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
V( "fires2e" );									// in both sectors
V( "applAvg" );									// and applications are done
V( "woAvg2" );									// ensure firms have set offers

k = V( "laborScale" );							// labor scaling

WRITE( "quits1", 0 );							// reset worker quits counter
j = ceil( V( "JO1" ) / k );						// scaled open jobs in sector 1
set *candidates = & V_P_COUNTRY( firms1candidates );
												// pointer to candidates pool

// get current top wage offered (and also sort the offers list)
v[1] = V( "woMax2" );

// sort sector 1 candidate list according to the defined mode
order_workers( ( int ) V( "flagHireOrder1" ), candidates );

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
		V_OS_COUNTRY( firms1workers, push_back, candidate );
		++i;									// scaled count hire
		--j;									// adjust scaled labor demand
	}
	// remove worker from candidate queue
	candidates->pop_front();
}
candidates->clear();							// clear job application queue

RESULT( i * k )


EQUATION( "hires2e" )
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

V( "hires1e" );									// make sure sector 1 is done

k = V( "laborScale" );							// labor scaling
set *offers = & V_P_COUNTRY( firms2wo );		// wage offers list

// heterogeneous wages or random hiring sequence mode?
if ( V( "flagHeterWage" ) == 0 || V( "flagHireSeq" ) == 0 )
	// shuffle the firms list to force random hiring sequence every time step
	shuffle_array( V_P_COUNTRY( firms2ptr ), V( "N2" ), offers );

// firms hire employees according to the strategy order
for ( i = 0, it = offers->begin(); it != offers->end(); ++it )
{
	cur = it->ptr;								// pointer to current firm
	
	// sort firm's candidate list according to the defined strategy
	int hOrder = VS( cur, "_postChg2" ) ? V( "flagHireOrder2Chg" ) : 
										  V( "flagHireOrder2" );// hiring order
	order_workers( hOrder, & PS_EXT( cur, extFirm2 ) -> candidates );

	j = ceil( VS( cur, "_JO2" ) / k );			// firm's jobs open (scaled)
	v[1] = VS( cur, "_wo2" );					// current wage offer

	// hire the ordered candidates until queue is exhausted
	h = 0;										// firm hiring counter
	while ( j > 0 && EXECS_EXT( cur, extFirm2, candidates, size ) > 0 )
	{
		// get the candidate worker object element and a pointer to it
		setElem candidate = EXECS_EXT( cur, extFirm2, candidates, front );
		cur1 = candidate.ptr;					// pointer to current worker

		// candidate not yet hired in this period and offered wage ok?
		if ( ! VS( cur1, "_justHired" ) && VS( cur1, "_wr" ) <= v[1] )
		{
			// already employed? First quit current job
			if ( VS( cur1, "_employed" ) )
				quit_worker( cur1 );

			// set wage
			WRITES( cur1, "_w", v[1] );			// update worker object
			// flag hiring and set employer and vintage to be used by worker
			WRITES( cur1, "_justHired", 1 );
			WRITES( cur1, "_employed", 2 );		// job in sector 2
			WRITES_EXT( cur1, extWorker, employer2, it->ptr );
			WRITES( cur1, "_vintage", VINTAGE( t, VS( cur, "_fornit" ) ) );
			// add worker to the firm's worker list
			EXECS_EXT( cur, extFirm2, workers, push_back, candidate );
			++i;								// scaled count hire (total)
			++h;								// scaled count hire (firm)
			--j;								// adjust scaled labor demand
		}
		// remove worker from candidate queue
		EXECS_EXT( cur, extFirm2, candidates, pop_front );
	}
	WRITES( cur, "_hires2e", h * k );			// update hires count for firm
	EXECS_EXT( cur, extFirm2, candidates, clear );// clear job application queue
}
offers->clear();								// clear offers set

RESULT( i * k )


EQUATION( "sVavg2" )
/*
Average skills for all technologies/vintages in sector 2.
Also updates the table of vintages productivities and skills.
Number of workers is scaled according to the defined scale.
*/

k = V( "N1" );									// copy as integer
h = VL( "oldVint2", 1 );						// oldest vintage in last period
v[0] = VINTAGE( 1, 1 );							// initial top vintage
v[1] = V_O_COUNTRY( A, 1, 1 );		
vintageElem **vint = V_P_COUNTRY( vintProd );	// pointer to global vintage tb.

for ( i = h; i < t ; ++i )						// prepare for average calc.
	for ( j = 0; j < k; ++j )
	{
		vint[ i ][ j ].sVavgLag = vint[ i ][ j ].sVavg;
		vint[ i ][ j ].sVavg = 0.0;
		vint[ i ][ j ].workers = 0;

		// look fot top vintage
		if ( V_O_COUNTRY( A, i + 1, j + 1 ) > v[1] )
		{
			v[0] = VINTAGE( i + 1, j + 1 );		// save new top
			v[1] = V_O_COUNTRY( A, i + 1, j + 1 );
		}
	}

WRITE( "topVint2", v[0] );						// save top vintage

v[0] = v[1] = 0;								// global accumulators
v[2] = V( "laborScale" );						// workers to objects ratio

CYCLE( cur, "Worker" )							// scan all workers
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
								V( "sigma" ) * ( vint[ i ][ j ].sVavgLag -
												 vint[ i ][ j ].sVpLag );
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
			WRITE( "oldVint2", i );				// yes: save
}

RESULT( v[1] == 0 ? V( "sigmaA2" ) : v[0] / v[1] )


EQUATION( "wMinPolicy" )
/*
Minimum wage set by government policy
*/

v[4] = V( "flagIndexMinWage" );					// flag and weight for indexat.
v[8] = V( "w_min" );							// absolute minimum
v[0] = ( t == 1 ) ? v[8] : CURRENT;				// previous period min wage

if ( v[4] != 0 && t > 1 )						// if minimum wage is indexed
{												// and it is time
	v[1] = V( "psi1" );							// inflation adjust. parameter
	v[2] = V( "psi2" );							// general prod. adjust. param.
	v[3] = V( "psi3" );							// unemploym. adjust. parameter
	v[5] = V( "d_cpi" );						// inflation variation
	v[6] = V( "d_Am");							// general productivity variat.
	v[7] = VL( "d_Ue", 1 );						// unemployment variation

	v[0] *= 1 + ( v[1] * v[5] + v[2] * v[6] + v[3] * v[7] ) * v[4];
}

RESULT( v[0] < v[8] ? v[8] : v[0] )


EQUATION( "wUnemp" )
/*
Unemployment benefit ("wage") paid by government.
Any change in the formula has to be matched in PROFIT (G and Cons calculation).
*/

RESULT( VL( "wAvgEmp", 1 ) * V( "wu" ) )		// a fraction of last t avg wage


/*---------------------------- Support equations -----------------------------*/

EQUATION( "Le" )
/*
Effective work force (labor) size, increase workforce if full employment and
flagEXTRA is set to 1
Result is scaled according to the defined scale
*/

k = V( "laborScale" );							// labor scaling

i = 0;											// count the worker objects
CYCLE( cur, "Worker" )
	++i;

h = i * k;										// adjust for scale
	
v[0] = V( "eta" );								// population growth rate

// growing workforce and demand is higher than labor supply?
if ( V( "flagEXTRA" ) == 1 && 
	 ( V( "LD1rdtot" ) + V( "LD1dtot" ) + V( "LD2dtot" ) ) > h )
	v[0] += 0.02;								// lump grow in labor suppy
	
j = h * ( 1 + v[0] );							// grow population

v[1] = V( "wUnemp" );							// unemployed wage (benefit)
v[2] = V( "Tc" );								// contract term
	
for ( ; h < j ; h += k ) 						// add missing workers
{	
	cur = ADDOBJ( "Worker" );	
	WRITES( cur, "ID", ++i );					// new ID
	WRITES( cur, "_employed", 0 );				// unemployed
	if ( t > 4 )								// set wage lags
		WRITELS( cur, "_w", v[1], t - 4 );
	if ( t > 3 )
		WRITELS( cur, "_w", v[1], t - 3 );	
	if ( t > 2 )
		WRITELS( cur, "_w", v[1], t - 2 );	
	if ( t > 1 )
		WRITELS( cur, "_w", v[1], t - 1 );	
	WRITES( cur, "_wR", v[1] );					// reservation wage
	WRITES( cur, "_Tc", v[2] );					// set work contract term
	ADDS_EXT( cur, extWorker );					// allocate extended data
}

RESULT( h )


EQUATION( "L1e" )
/*
Work force (labor) size employed by sector 1
Result is scaled according to the defined scale
*/

V( "hires2e" );									// make sure hires are done

i = 0;											// count the worker objects
CYCLE( cur, "Worker" )
	if ( VS( cur, "_employed" ) == 1 )			// allocated in sector 1?
		++i;

RESULT( i * V( "laborScale" ) )					// adjust for scale


EQUATION( "Ld2e" )
/*
Desired work force (labor) size by sector 2
Result is scaled according to the defined scale
*/

v[0] = 0;										// labor demand accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_Ld2e" );

RESULT( v[0] )


EQUATION( "L2e" )
/*
Work force (labor) size employed by sector 2
Result is scaled according to the defined scale
*/

V( "L1e" );										// make sure sector 1 is done

v[0] = 0;										// labor demand accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_L2e" );

RESULT( v[0] )


EQUATION( "Ue" )
/*
Effective unemployment rate
*/

RESULT( 1 - ( V( "L1e" ) + V( "L2e" ) ) / V( "Le" ) )


EQUATION( "d_Ue" )
/*
Effective variation in the unemployment, SUBJECT TO LIMITS
*/

v[1] = VL( "Ue", 1 );							// t-1 period unemployment
v[2] = V( "mdw" );								// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Ue" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limit
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "Us" )
/*
Short term unemployment rate (workers unemployed for less than 1 period)
*/

i = 0;											// count the fresh unempl.
CYCLE( cur, "Worker" )
	if ( ! VS( cur, "_employed" ) && VS( cur, "_Tu" ) <= 1 )
		++i;

RESULT( i * V( "laborScale" ) / V( "Le" ) )


EQUATION( "JO1" )
/*
Open job positions in sector 1
*/

v[1] = V( "Le" );								// available labor force
v[2] = V( "LD1rdtot" );							// R&D labor in sector 1
v[3] = V( "LD1dtot" );							// production labor in sector 1
v[4] = V( "LD2dtot" );							// production labor in sector 2
v[5] = VL( "L1e", 1 );							// existing workers in sector 1

WRITE( "quits1", 0 );							// reset worker quits counter

// split possible labor shortage proportionally up to a limit (to avoid crashes)
if ( ( v[3] + v[4] ) > ( v[1] - v[2] ) )
	v[3] = v[3] * max( ( v[1] - v[2] ) / ( v[3] + v[4] ), 1 - V( "short1max" ) );

// hires in sector 1, scaled and rounded up
RESULT( max( 0, ceil( v[2] + v[3] - v[5] ) ) )


EQUATION( "JO2" )
/*
Open job positions in sector 2
*/

v[0] = 0;										// vacancies accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_JO2" );

RESULT( v[0] )


EQUATION( "V" )
/*
Effective vacancy rate (unfilled positions over total labor supply)
*/

RESULT( ( V( "JO1" ) + V( "JO2" ) ) / V( "Le" ) )


EQUATION( "Luavg2e" )
/*
Average labor utilization in firms in sector 2
Weighted by number of workers
*/

v[0] = 0;										// labor demand accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_Lu2e" ) * VS( cur, "_L2e");

v[1] = V( "L2e" );

RESULT( ( v[1] == 0 ) ? 0 : v[0] / v[1] )


EQUATION( "fires2e" )
/*
Workers fired in sector 2
Also starts the counter for quits in sector 2 (to be updated in 'hire1'/'hire2')
*/

i = 0;											// count the fires
CYCLE( cur, "Firm2" )
{
	WRITES( cur, "_quits2", 0 );				// reset quits
	i += VS( cur, "_fires2e" );
}

RESULT( i )										// sum ( fires )


EQUATION( "quits1" )
/*
Number of workers quitting jobs (not fired) in period in sector 1.
Should never be called by LSD, as the variable is calculated in equation
for variable "hires2e" (aggregated hires) above, return -1 indicates error.
*/

RESULT( -1 )


EQUATION( "quits2" )
/*
Workers quitting (not fired) in sector 2
*/

i = 0;											// count the quits
CYCLE( cur, "Firm2" )
	i += VS( cur, "_quits2" );

RESULT( i )										// sum ( quits )


EQUATION( "Lentry" )
/*
Entry rate of labor (hires over total labor)
*/

RESULT( ( V( "hires1e" ) + V( "hires2e" ) ) / V( "Le" ) )


EQUATION( "Lentry1e" )
/*
Entry rate of labor (hires over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1e" );

RESULT( ( v[1] > 0 ) ? V( "hires1e" ) / v[1] : 0 )


EQUATION( "Lentry2e" )
/*
Entry rate of labor (hires over labor employed) in sector 2 (effective)
*/

v[1] = V( "L2e" );

RESULT( ( v[1] > 0 ) ? V( "hires2e" ) / v[1] : 0 )


EQUATION( "Lexit" )
/*
Exit rate of labor (fires+quits over labor employed)
*/

v[1] = V( "fires1e" ) + V( "quits1" ) + V( "fires2e" ) + V( "quits2" );

RESULT( v[1] / V( "Le" ) )


EQUATION( "Lexit1e" )
/*
Exit rate of labor (fires+quits over labor employed) in sector 1 (effective)
*/

v[1] = V( "L1e" );

RESULT( ( v[1] > 0 ) ? ( V( "fires1e" ) + V( "quits1" ) ) / v[1] : 0 )


EQUATION( "Lexit2e" )
/*
Exit rate of labor (fires+quits over labor employed) in sector 2 (effective)
*/

v[1] = V( "L2e" );

RESULT( ( v[1] > 0 ) ? ( V( "fires2e" ) + V( "quits2" ) ) / v[1] : 0 )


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


EQUATION( "Lvacan2e" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 2
 (effective)
*/

v[1] = V( "L2e" );								// current number of workers
v[2] = V( "JO2" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


EQUATION( "applAvg" )
/*
Number of worker applications for firms in sector 2
Required to make sure all workers have applied for jobs (if applicable)
*/

j = V( "Le" );									// updated labor supply
i = 0;											// count the applications
CYCLE( cur, "Worker" )
	i += VS( cur, "_appl" );

RESULT( i * V( "laborScale" ) / j )				// sum ( wr ) * scale / Le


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


EQUATION( "woAvg2" )
/*
Average wage offered by firms in sector 2
*/

v[0] = 0;										// offers accumulator
CYCLE( cur, "Firm2" )							// scan all firms in sector 2
	v[0] += VS( cur, "_wo2" );

RESULT( v[0] / V( "N2" ) )						// compute average


EQUATION( "woMax2" )
/*
Highest wage offered by a firm in sector 2.
Also sorts the firms offer list in decreasing order.
*/

set *offers = & V_P_COUNTRY( firms2wo );		// wage offers list

offers->sort( descend1 );						// sort according to value

it = offers->end();								// end of list (no firm)
--it;											// pointer to last firm
WRITE( "woMin2", it->attr1 );					// update min here (timing)

it = offers->begin();							// pointer to first firm

RESULT( it->attr1 )								// best offer value


EQUATION( "woMin2" )
/*
Lowest wage offered by a firm in sector 2.
Never called, value is updated in woMax2 because of list management
because of the risk list being already destroyed when called.
*/

RESULT( -1 )									// signal error if called


EQUATION( "wAvg1" )
/*
Average wage paid by firms in sector 1
*/

k = V( "laborScale" );							// labor scaling
v[0] = 0;										// wage accumulator
v[1] = V( "L1e" );								// workers in sector 1

if ( v[1] == 0 )
	v[0] =  V( "wAvg2" );						// use sector 2 wage as proxy
else
{
	for ( it = V_OS_COUNTRY( firms1workers, begin ); 
		  it != V_OS_COUNTRY( firms1workers, end ); ++it )
		v[0] += VS( it->ptr, "_w" );
	
	v[0] *= k / v[1];							// compute average
}

RESULT( v[0] )


EQUATION( "wAvg2" )
/*
Weighted average wage paid by firms in sector 2
Also updates:
	Llarg2: number of workers of largest firm in sector 2
	wAvgLarg2: average wage paid by largest firm in sector 2
*/

v[0] = v[1] = v[2] = 0;							// wage average/max accumulator
v[3] = V( "L2e" );								// workers in sector 2

if ( v[3] <= 0 )								// no worker
	END_EQUATION( V( "wMinPolicy" ) );			// use minimum as proxy

CYCLE( cur, "Firm2" )							// scan all firms
{
	v[4] = VS( cur, "_wAvg2" );
	v[5] =  VS( cur, "_L2e" );
	v[0] += v[4] * v[5];
	
	if ( v[5] > v[1] )							// largest firm yet?
	{
		v[1] = v[5];
		v[2] = v[4];							// average wage of largest
	}
}

v[0] /= v[3];
WRITE( "Llarg2", v[1] );						// save largest worker number
WRITE( "wAvgLarg2", v[2] );						// save largest average wage

RESULT( v[0] )									// compute average


EQUATION( "wAvg" )
/*
Average wage received by workers (including unemployment benefits)
Also updates several worker level wage statistics at once:
	wAvgReal: real average wage (cpi adjusted)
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
	wsLogSD: satisficing log wage standard deviation
	wGini: wage dispersion measured by the Gini index (Jasso-Deaton formula)
*/

i = 0;											// counter
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators
v[11] = v[12] = v[13] = v[14] = 0;
v[21] = v[22] = v[23] = v[24] = 0;
v[5] = v[15] = v[25] = DBL_MAX;					// minimum register

j = trunc( V( "Le" ) / V( "laborScale" ) );		// real number of worker objects
double *rank = new double[ j ];					// allocate space for rank

CYCLE( cur, "Worker" )							// consider all workers
{
	v[0] = VS( cur, "_w" );						// current wage
	v[1] += v[0];								// sum of wages
	v[2] += log( v[0] );						// sum of log wages
	v[3] += pow( log( v[0] ), 2 );				// sum of squared log wages
	v[4] = max( v[0], v[4] );					// max wage
	v[5] = min( v[0], v[5] );					// min wage
	
	rank[ i++ ] = v[0];							// insert wage int rank array
	
	v[0] = VS( cur, "_ws" );					// current satisfacing wage
	v[11] += v[0];								// sum of satisfacing wages
	v[12] += log( v[0] );						// sum of log satisfacing wages
	v[13] += pow( log( v[0] ), 2 );				// sum of sq. log satisf. wages
	v[14] = max( v[0], v[14] );					// max satisfacing wage
	v[15] = min( v[0], v[15] );					// min satisfacing wage
	
	v[0] = VS( cur, "_wr" );					// current requested wage
	v[21] += v[0];								// sum of requested wages
	v[22] += log( v[0] );						// sum of log requested wages
	v[23] += pow( log( v[0] ), 2 );				// sum of sq. log req.  wages
	v[24] = max( v[0], v[24] );					// max requested wage
	v[25] = min( v[0], v[25] );					// min requested wage
}

// averages
v[6] = v[1] / i;								// average of wages
v[16] = v[11] / i;								// average of satisfacing wages
v[26] = v[21] / i;								// average of requested wages

// SDs
v[7] = sqrt( ( v[3] / i ) - pow( v[2] / i, 2 ) );	// SD of log wages
v[17] = sqrt( ( v[13] / i ) - pow( v[12] / i, 2 ) );// SD of log satisf. wages
v[27] = sqrt( ( v[23] / i ) - pow( v[22] / i, 2 ) );// SD of log req. wages

// sort rank in descending order
sort( rank, rank + j, greater< double >() );

for ( v[8] = v[9] = 0, k = 0; k < j; ++k )
{
	v[8] += ( k + 1 ) * rank[ k ];				// sum rank x wage
	v[9] += rank[ k ];							// sum wage
}

delete [] rank;

// apply the Jasso-Deaton formula
v[10] = ( double ) ( j + 1 ) / ( j - 1 ) - 2 * v[8] / ( ( j - 1 ) * v[9] );

v[0] = V( "cpi" );								// consumer price index
v[0] = t == 1 ? 1 : v[0];						// handle initial period

// write results into parameters
WRITE( "wAvgReal", v[6] / v[0] );				// real wage
WRITE( "wsAvg", v[16] );						// average satisficing wage
WRITE( "wrAvg", v[26] );						// average requested wage
WRITE( "wLogSD", v[7] );						// log wage SD
WRITE( "wsLogSD", v[17] );						// log satisficing wage SD
WRITE( "wrLogSD", v[27] );						// log requested wage SD
WRITE( "wMax", v[4] );							// max wage
WRITE( "wsMax", v[14] );						// max satisficing wage
WRITE( "wrMax", v[24] );						// max requested wage
WRITE( "wMin", v[5] );							// min wage
WRITE( "wsMin", v[15] );						// min satisficing wage
WRITE( "wrMin", v[25] );						// min requested wage
WRITE( "wGini", v[10] );						// Gini index

if ( j != i )
	plog ( "\n Error: wrong number of Worker objects!" );

RESULT( v[6] )


EQUATION( "wAvgEmp" )
/*
Average wage received by employed workers (excluding unemployment benefits)
Also updates other worker level wage statistics at once:
	wAvgRealEmp: real average wage (cpi adjusted) of employed workers
	wMaxEmp: highest wage of employed workers
	wMinEmp: lowest wage of employed workers
	wLogSDEmp: employed workers wage standard deviation of wage log
*/

i = 0;											// counter
v[1] = v[2] = v[3] = v[4] = 0;					// accumulators
v[5] = DBL_MAX;									// minimum register

CYCLE( cur, "Worker" )							// consider all workers
	if ( VS( cur, "_employed" ) )				// account only employed
	{
		v[0] = VS( cur, "_w" );					// current wage
		v[1] += v[0];							// sum of wages
		v[2] += log( v[0] );					// sum of log wages
		v[3] += pow( log( v[0] ), 2 );			// sum of squared log wages
		v[4] = max( v[0], v[4] );				// max wage
		v[5] = min( v[0], v[5] );				// min wage
		
		++i;
	}

if ( i > 0 )
{
	v[6] = v[1] / i;								// average of wages
	v[7] = sqrt( ( v[3] / i ) - pow( v[2] / i, 2 ) );	// SD of log wages
}
else
{
	v[6] = CURRENT;
	v[7] = 0;
}

v[0] = V( "cpi" );								// consumer price index
v[0] = t == 1 ? 1 : v[0];						// handle initial period

// write results into parameters
WRITE( "wAvgRealEmp", v[6] / v[0] );			// real wage
WRITE( "wLogSDEmp", v[7] );						// log wage SD
WRITE( "wMaxEmp", v[4] );						// max wage
WRITE( "wMinEmp", v[5] );						// min wage

RESULT( v[6] )


EQUATION( "firms2wgtd" )
/*
Updates the table of market share cumulative weights, used by workers
when choosing where to queue for jobs (bigger firms get more applicants)
*/

i = 0;											// firm index in array
v[1] = 0;										// cumulative market share
v[2] = 1 / V( "N2" );							// share in t=1 (same for all)
CYCLE( cur, "Firm2" )
{
	v[1] += ( t == 1 ) ? v[2] : VLS( cur, "_f2", 1 );
	WRITE_1A_COUNTRY( firms2wgtd, i++, v[1] );
}

if ( v[1] < 0.999 || v[1] > 1.001 )
	plog( "\n Error: sum of market shares is inconsistent!!!" );

RESULT( v[1] )


EQUATION( "Q2e" )
/*
Total production of sector 2 (effective)
*/

v[0] = 0;										// production accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_Q2e" );

RESULT( v[0] )


EQUATION( "Qd2e" )
/*
Total desired production of sector 2 (effective)
*/

v[0] = 0;										// production accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_Qd2" );

RESULT( v[0] )


EQUATION( "Qu2e" )
/*
Average capacity utilization of sector 2
*/

v[0] = 0;										// sum of utilizations
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_Qu2e" );

RESULT( v[0] / V( "N2" ) )


EQUATION( "Aavg2e" )
/*
Average productivity of firms in sector 2
*/

i = 0;											// valid cases count
v[0] = 0;										// productivity accumulator
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_A2e" );
	if ( ! NAMESPACE isnan( v[1] ) )
	{
		v[0] += v[1];
		++i;
	}
}

RESULT( v[0] / i )								// sum ( prod. ) / num. cases


EQUATION( "d_Aavg2e" )
/*
Effective variation in the average productivity in sector 2, SUBJECT TO LIMITS
*/

v[1] = VL( "Aavg2e", 1 );						// t-1 period productivity
v[2] = V( "mdw" );								// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Aavg2e" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limits
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "d_Am1" )
/*
Variation in the average productivity in sector 1, SUBJECT TO LIMITS
*/

v[1] = VL( "Am1", 1 );							// t-1 period productivity
v[2] = V( "mdw" );								// multiple to define limits

v[0] = ( v[1] > 0 ) ? V( "Am1" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limits
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "oldVint2" )
/*
Oldest vintage (time) in use by any firm in sector 2 in period
This is the time of vintage launch
It is calculated when variable sVavg2 is computed
*/

V( "sVavg2" );									// force updating

RESULT( CURRENT )								// never change value here


EQUATION( "sTmin1" )
/*
Minimum workers tenure skills in sector 1
*/

i = V( "flagWorkerLBU" );						// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// skills = 1

set *workers = & V_P_COUNTRY( firms1workers );	// pointer to workers pool (s.1)

v[0] = DBL_MAX;									// current minimum
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[1] = VS( it->ptr, "_sT" );				// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "sTmin" )
/*
Minimum workers tenure skills in all sectors
*/

i = V( "flagWorkerLBU" );						// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// min skills = 1

set *workers = & V_P_COUNTRY( firms1workers );	// pointer to workers pool (s.1)

v[0] = DBL_MAX;									// current minimum
CYCLE( cur, "Worker" )
{
	v[1] = VS( cur, "_sT" );					// worker current tenure skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// save minimum					
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "sTmax" )
/*
Maximum workers tenure skills in all sectors
*/

i = V( "flagWorkerLBU" );						// worker-level learning mode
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


EQUATION( "sTavg" )
/*
Average workers tenure skills in all sectors
*/

i = V( "flagWorkerLBU" );						// worker-level learning mode
if ( i == 0 || i == 1 )							// no tenure learning?
	END_EQUATION( 1 );							// avg skills = 1

v[0] = i = 0;									// accumulators
CYCLE( cur, "Worker" )
{
	v[0] += VS( cur, "_sT" );					// worker current tenure skills
	i++;
}

RESULT( v[0] / i )


EQUATION( "sAvg1" )
/*
Average workers compound skills in sector 1
*/

if ( V( "flagWorkerLBU" ) == 0 )				// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1

set *workers = & V_P_COUNTRY( firms1workers );	// pointer to workers pool (s.1)

v[0] = i = 0;									// accumulators
for ( it = workers->begin( ); it != workers->end( ); ++it )
{
	v[0] += VS( it->ptr, "_s" );				// worker current compound skills
	i++;				
}

RESULT( i > 0 ? v[0] / i : V( "sAvg" ) )


EQUATION( "sAvg" )
/*
Average workers compound skills in all sectors
*/

if ( V( "flagWorkerLBU" ) == 0 )				// no worker-level learning?
	END_EQUATION( 1 );							// skills = 1

v[0] = i = 0;									// accumulators
CYCLE( cur, "Worker" )
{
	v[0] += VS( cur, "_s" );					// worker current compound skills
	i++;				
}

RESULT( v[0] / i )


EQUATION( "f2postChg" )
/*
Joint market share hold by all firms of post-change type in sector 2
*/

v[0] = 0;										// market share accumulator
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_postChg2" ) > 0 )			// is a post-change firm?
		v[0] += VS( cur, "_f2" );

if ( v[0] >= V( "f2trdChg" ) )					// check if critical threshold
	WRITE( "f2critChg", 1 );					// was met and flag it

RESULT( v[0] )


EQUATION( "Eavg2" )
/*
Average (weighted by market share) competitiveness of firms in sector 2
*/

v[0] = 0;										// accumulator

CYCLE( cur, "Firm2" )
	if ( VS( cur, "_op2" ) )					// consider only operating firms
		v[0] += VS( cur, "_E2e" ) * VLS( cur, "_f2", 1 );
												// compute weighted average
RESULT( v[0] )


EQUATION( "pMax2" )
/*
Maximum price of a firm in sector 2
*/

v[0] = 1e-9;									// don't start from zero
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_p2" );
	if ( v[1] > v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "lMax2" )
/*
Maximum unfilled demand of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] > v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "qMax2" )
/*
Maximum product quality of a firm in sector 2
*/

v[0] = 1;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] > v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] )


EQUATION( "pMin2" )
/*
Minimum price of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_p2" );
	if ( v[1] < v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1e-9 : v[0] )


EQUATION( "lMin2" )
/*
Minimum unfilled demand of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_l2" );
	if ( v[1] < v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "qMin2" )
/*
Minimum product quality of a firm in sector 2
*/

v[0] = DBL_MAX;
CYCLE( cur, "Firm2" )
{
	v[1] = VS( cur, "_q2" );
	if ( v[1] < v[0] && VS( cur, "_op2" ) )		// consider only operating firms
		v[0] = v[1];
}

RESULT( v[0] == DBL_MAX ? 1 : v[0] )


EQUATION( "pAvg2" )
/*
Average (weighted by effective production) price charged by firms in sector 2
*/

v[1] = V( "Q2e" );								// total production of sector 2

v[0] = 0;										// accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_p2" ) * VS( cur, "_Q2e" );// compute weighted sum

v[0] = v[1] > 0 ? v[0] / v[1] : 0;				// calculate average

RESULT( v[0] > 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "lAvg2" )
/*
Average (weighted by effective production) unfilled demand of firms in sector 2
*/

v[1] = V( "Q2e" );								// total production of sector 2

v[0] = 0;										// accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_l2" ) * VS( cur, "_Q2e" );// compute weighted average

v[0] = v[1] > 0 ? v[0] / v[1] : 0;				// calculate average

RESULT( v[0] > 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "qAvg2" )
/*
Average (weighted by effective production) product quality offered by firms 
in sector 2
*/

v[1] = V( "Q2e" );								// total production of sector 2

v[0] = 0;										// accumulator
CYCLE( cur, "Firm2" )
	v[0] += VS( cur, "_q2" ) * VS( cur, "_Q2e" );// compute weighted average

v[0] = v[1] > 0 ? v[0] / v[1] : 0;				// calculate average

RESULT( v[0] > 0 ? v[0] : 1e-9 )				// prevent zero average


EQUATION( "pNavg2" )
/*
Average (weighted by effective production) price competitiveness of 
firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "pMin2" );
v[2] = V( "pMax2" );

RESULT( v[2] > v[1] ? ( V( "pAvg2" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "lNavg2" )
/*
Average (weighted by effective production) unfilled demand
competitiveness of firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "lMin2" );
v[2] = V( "lMax2" );

RESULT( v[2] > v[1] ? ( V( "lAvg2" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


EQUATION( "qNavg2" )
/*
Average (weighted by effective production) product quality
competitiveness of firms in sector 2 rescaled to the [0,1] range
*/

v[1] = V( "qMin2" );
v[2] = V( "qMax2" );

RESULT( v[2] > v[1] ? ( V( "qAvg2" ) - v[1] ) / ( v[2] - v[1] ) : 0 )


/*-------------------------- Support LSD functions ---------------------------*/

FUNCTION( "fAvg2" )
/*
Average market share of firms in sector 2.
Rescale market shares to ensure adding to 1.
*/

v[1] = V( "exit2" );							// market minimum threshold

v[0] = v[2] = v[3] = i = j = 0;					// accumulators
CYCLE( cur, "Firm2" )
	if ( VS( cur, "_op2" ) )					// consider only operating firms
		v[2] += VS( cur, "_f2e" );				// check if m.s. adds up to 1	

CYCLE( cur, "Firm2" )							// do first rescale round
	if ( VS( cur, "_op2" ) )					// consider only operating firms
	{
		v[4] =  VS( cur, "_f2e" ) / v[2];		// rescaled market share
		if ( v[4] < v[1] )						// should be out of market ?
			v[4] = 0;
		v[3] += v[4];							// check adding up to 1 again
		WRITES( cur, "_f2e", v[4] );			// save updated m.s.
		i++;
	}
	else
		WRITES( cur, "_f2e", 0 );				// make sure m.s. is zero)

if ( v[3] < 0.99999 || v[3] > 1.00001 )			// if scaling not precise enough
{
	CYCLE( cur, "Firm2" )						// do a final rescale round
	{
		v[4] =  VS( cur, "_f2e" ) / v[3];		// rescaled market share
		if ( v[4] < v[1] )						// should be out of market ?
			v[4] = 0;
		v[0] += v[4];							// check adding up to 1 again
		WRITES( cur, "_f2e", v[4] );			// save updated m.s.
		j++;
	}
}
else
{
	v[0] = v[3];
	j = i;
}
	
RESULT( j > 0 ? v[0] / j : -1 )					// indicate error if no op. firm


FUNCTION( "updFirms2ptr" )
/*
Updates the "static map" of firm ID to firm object pointers, to avoid
repeated searches. It has to be called only if firm objects in sector 
2 are created or destroyed
*/

i = 0;											// index to map (FirmID - 1)
CYCLE( cur, "Firm2" )							// do for all firms in sector 2
	WRITE_1A_COUNTRY( firms2ptr, i++, cur );	// save pointer to firm

RESULT( 1 )
