/******************************************************************************

	WORKER OBJECT EQUATIONS
	-----------------------

	Equations that are specific to the worker objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_Qp" )
/*
Potential production with current worker skills.
If not using any technology, assume public vintage skills in top technology.
Result is scaled according to the defined scale.
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
    END_EQUATION( 0 );							// no production

h = VS( GRANDPARENT, "flagWorkerSkProd" );		// how skills affect product.?
v[2] = V( "_vintage" );							// worker current vintage
v[3] = VS( GRANDPARENT, "flagFirmLBU" );		// firm-level learning-by-use

// identify worker-specific vintage
if ( v[2] > 0 )									// valid vintage?
{
	i = T0( v[2] ) - 1;							// vintage worker has experience
	j = FIRM1( v[2] ) - 1;
}
else											// no associated vintage
{
	v[4] = VS( CONSMKTL2, "topVint2" );			// top productivity vintage
	i = T0( v[4] ) - 1;
	j = FIRM1( v[4] ) - 1;
}

// select the right skills for the case
if ( v[2] > 0 )									// valid vintage?
{
	if ( v[3] )									// if firm level learning is on
	{	
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		k = VS( cur, "ID2" ) - 1;				// employer ID
		v[1] = V_3A_COUNTRYS( GRANDPARENT, s2A2, i, j, k );
		if ( h > 1 )							// use normalized tenure skills?
			v[1] *= V( "_sT" ) / VS( PARENT, "sTavg" );
	}
	else										// employer skills
		v[1] = V( "_s" ); 						// worker compound skills
}
else											// no vintage assigned
{
	if ( v[3] )									// if firm level learning is on
	{
		v[1] = V_O_COUNTRYS( GRANDPARENT, sp2A2, i + 1, j + 1 );
		if ( h > 1 )							// use normalized tenure skills?
			v[1] *= V( "_sT" ) / VS( PARENT, "sTavg" );
	}
	else										// public skills
	{
		if ( h == 1 || h == 3 )					// pub. skills at worker level?
			v[1] = V_2S_COUNTRYS( GRANDPARENT, vintProd, i, j, sVp );
		else
			v[1] = 1; 							// no vintage skills effect

		if ( h > 1 )							// use normalized tenure skills?
			v[1] *= V( "_sT" ) / VS( PARENT, "sTavg" );
	}
}

// worker effective productivity
v[0] = v[1] * V_O_COUNTRYS( GRANDPARENT, A, i + 1, j + 1 );

RESULT( v[0] * VS( PARENT, "laborScale" ) )		// Qp = Aeff * scale


EQUATION( "_vintage" )
/*
Current machine vintage being used by worker in the format tttt.ffff, where 
tttt is the time of vintage launch and ffff is the firm (in sector 1) that 
produced the machine. 
Initial vintage allocation is done on hiring and then updated here.
The match between workers and new machines is only approximate in this
version of the model (to keep the production engine independent).
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
	END_EQUATION( 0.0 );						// vintage = 0.0

cur = V_EXT( extWorker, employer2 );			// pointer to employer

if ( T0( CURRENT ) < VS( cur, "_oldVint2" ) )	// vint. no longer used in firm?
	v[0] = VINTAGE( t, VS( cur, "_fornit" ) );	// yes: adopt current vintage
else
	v[0] = CURRENT;								// no: keep current

RESULT( v[0] )


EQUATION( "_s" )
/*
Worker compounded skills in last period, due to the worker-level learning from
vintage learning-by-doing (50%) and/or tenure experience (50%), according to
how skills affect productivity (flagWorkerSkProd)
*/

// use correct skills affecting productivity
switch ( ( int ) VS( GRANDPARENT, "flagWorkerSkProd" ) )
{
	case 0:										// skills don't affect product.
	default:
		v[0] = 1;
		break;
		
	case 1:										// only vintage skills count
		v[0] = V( "_sV" );
		break;
		
	case 2:										// only tenure skills count
		v[0] = V( "_sT" ) / VS( PARENT, "sTavg" );	// normalized tenure skills
		break;
	
	case 3:										// both skills count
		v[0] = V( "_sV" ) * V( "_sT" ) / VS( PARENT, "sTavg" );
		break;
}

RESULT( v[0] )


EQUATION( "_sV" )
/*
Worker skills in last period, due to technology vintage learning-by-using.
Vintage skills are in the [0,1] range.
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 2 )							// no learning by vintage mode?
	END_EQUATION( 1 );							// skills = 1

v[1] = VL( "_vintage", 1 );						// vintage used by worker in t-1
if ( v[1] == 0 || V( "_age" ) == 1 )			// discard unempl./sect.1 in t-1
	END_EQUATION( VS( CONSMKTL2, "sigmaA2" ) );	// skills = public skills

v[2] = VL( "_CQ", 1 );

if ( v[2] == 0 )								// no production yet
	v[0] = V_2S_COUNTRYS( GRANDPARENT, vintProd, 
						  T0( v[1] ) - 1, FIRM1( v[1] ) - 1, sVp );
												// start with public skills
else
	v[0] = CURRENT + VS( PARENT, "sigma" ) * ( VL( "_Q", 1 ) / v[2] ) * 
					 CURRENT * ( 1 - CURRENT );
												// update skills
RESULT( v[0] )


EQUATION( "_sT" )
/*
Worker skills in last period, due to tenure learning-by-doing.
Tenure skills are >= 1 and unbounded.
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 1 )							// no learning by tenure mode?
	END_EQUATION( 1 );							// skills = 1
	
if ( V( "_age" ) == 1 )							// just "born"?
	END_EQUATION( VLS( PARENT, "sTmin", 1 ) );	// get minimum existing skills

v[1] = VS( PARENT, "tauT" );					// tenure learning rate
v[2] = VS( PARENT, "tauU" );					// unemployment de-learning rate
v[3] = VS( PARENT, "tauG" );					// gov-training learning rate

switch ( ( int ) V( "_employed" ) )				// employment status
{
	case 0:										// not employed
		if ( VS( PARENT, "Gamma" ) > RND )		// under training this period?
			v[0] = CURRENT * ( 1 + v[3] );		// training-increased skills
		else
			v[0] = CURRENT / ( 1 + v[2] );		// unemployment-decreased skills
		break;
	case 1:										// sector 1
		switch ( ( int ) VS( GRANDPARENT, "flagLearnSect1" ) )
		{
			case 0:
			default:
				v[0] = CURRENT;					// keep skills
				break;
			case 1:
				v[0] = CURRENT / ( 1 + v[2] );	// decrease skills as unemployed
				break;
			case 2:
				v[0] = CURRENT * ( 1 + v[1] );	// increase skills
				break;
			case 3:
				v[0] = VLS( CAPMKTL2, "sTmin1", 1 );// minimum skills in sector 1
				break;
		}
		break;
	case 2:										// sector 2
		if ( V( "_justHired" ) )				// just hired in firm?
		{		
				cur = V_EXT( extWorker, employer2 );// pointer to employer
				v[0] = VLS( cur, "_sTmin2", 1 );// firm minimum skills
		}
		else									// already working
			v[0] = CURRENT  * ( 1 + v[1] );		// increase skills
}

RESULT( max( v[0], VLS( PARENT, "sTmin", 1 ) ) )// minimum skills is current min


EQUATION( "_age" )
/*
Worker working age. Accumulates age and make worker to reborn after retirement.
New "born" worker goes immediately to the labor market under minimum skills.
*/

i = VS( PARENT, "Tr" );							// retirement age
if ( i == 0 || CURRENT < i )					// lives until retirement if any
	v[0] = CURRENT + 1;							// simply gets older
else
	v[0] = 1;									// new age is 1 ("reborn")

RESULT( v[0] )


EQUATION( "_searchProb" )
/*
Probability of searching for job in period (individual)
*/

// handle discouragement mode
switch ( ( int ) VS( GRANDPARENT, "flagSearchDisc" ) )
{
	case 0:										// always search
	default:
		v[0] = 1;
		break;

	case 1:										// global search
		v[0] = VS( PARENT, "searchProb" );
		break;

	case 2:										// individual search
		v[1] = VS( PARENT, "lambda" );
		v[2] = V( "_Tu" );						// periods unemployed
		v[0] = v[1] * exp( - v[1] * v[2] );		// compute individual prob.
		break;
}

RESULT( min( v[0], 1 ) )


EQUATION( "_appl" )
/*
Number of job applications for firms in the period.
Insert candidate in the corresponding sector 1 and 2 firms' queues.
If 0 < omega/omegaUn < 1, use the value to draw the probability to apply
at least for one firm.
*/

EXEC_EXT( extWorker, targetFirms, clear );		// clear existing targets list

k = V( "_employed" );							// employment status

// select the correct parameter values for post-change type of firms
i = 1;											// assume pre-change firm
if ( k == 2 )									// employed in sector 2?
{												// handle post-change
	cur = V_EXT( extWorker, employer2 );		// pointer to employer
	if ( VS( cur, "_postChg2" ) )				// employer of post-change type?
	{
		v[1] = VS( PARENT, "omega" );			// # firms to queue for employed
		i = 0;									// fix assumption
	}
}
if ( i )										// use special pre-change value
	v[1] = VS( PARENT, "omegaPreChg" );			// # firms to queue for employed

v[3] = k ? v[1] : VS( PARENT, "omegaUn" );		// max num. of queues to apply
if ( v[3] == 0 )								// no applications to do?
{
	WRITE( "_discouraged", 0 );					// not discouraged
	END_EQUATION( 0 );							// just quit
}

// process specific search mode
switch ( ( int ) VS( GRANDPARENT, "flagSearchMode" ) )
{
	case 0:										// always search
	default:
		v[4] = V( "_searchProb" ) * v[3];		// effective queues to apply
		break;
	case 1:										// search only if unemployed
		if ( ! k )
			v[4] = V( "_searchProb" ) * v[3];
		else
			v[4] = 0;
		break;
	case 2:										// search if wage below average
		if ( VL( "_w", 1 ) < VLS( CONSMKTL2, "woAvg2", 1 ) )
			v[4] = V( "_searchProb" ) * v[3];
		else
			v[4] = 0;
		break;
}

if ( v[4] > 0 && v[4] < 1 )						// handle "fractional" number
	h = ( RND < v[4] ) ? 1 : 0;					// by drawing its probability
else
	h = floor( v[4] );

if ( ! k && h <= 0 )							// unemployed and not searching?
	WRITE( "_discouraged", 1 );					// discouraged
else
	WRITE( "_discouraged", 0 );					// not discouraged

// apply to each queue, until all are done, skipping repeated firms
i = 0; 											// number of iterations limiter
j = VS( CONSMKTL2, "firms2wgtd" );				// number of operating firms and
double *weight = V_P_COUNTRYS( GRANDPARENT, firms2wgtd );// firms weights vector
h = min( h, k != 2 ? j : j - 1 );				// can't look for more than all
while ( EXEC_EXT( extWorker, targetFirms, size ) < ( unsigned int ) h )
{
	double acMS = RND;							// take a random number in [0,1]
	
	// see which firm is in that position for accumulated market share
	// in practice, it draws firms with probability proportional to m.s.
	double *f = upper_bound( weight, weight + j, acMS );

	// calculate position (index) in the array (same as firm ID - 1)
	int firm = f - weight + 1;
	if ( firm > j || firm < 1 )					// work-around for errors
		firm = j;
	
	// target firm pointer
	cur1 = V_1P_COUNTRYS( GRANDPARENT, firms2ptr, firm - 1 );
	
	if ( ( k != 2 || cur1 != cur ) && cur1 != NULL )// don't submit to employer
	{
		// add firm to targets list
		const setElem target = { .ID = firm, .ptr = cur1, .attr1 = 0 };
		EXEC_EXT( extWorker, targetFirms, push_back, target );
		
		// but remove previous instance if firm is repeated
		EXEC_EXT( extWorker, targetFirms, unique, sameID );
	}
	
	++i;										// count iterations
	if ( i > j || weight[ 0 ] >= 1 )			// probably too few firms?
		break;									// stop searching
}

// set application as a list item
v[5] = V( "_wr" );
v[6] = VL( "_s", 1 );
const setElem applic = { .ID = ( int ) V( "ID" ), .ptr = p, .attr1 = v[5], 
						 .attr2 = v[6], .attr3 = v[5] / v[6],
						 .attr4 = VL( "_Te", 1 ) };

// apply to setor 1 if not there			 
if ( h > 0 && k != 1 )							
	V_OS_COUNTRYS( GRANDPARENT, firms1candidates, push_back, applic );	
												// sector 1 queue pool

// insert worker application in the selected firms' queues (if any)
v[7] = EXEC_EXT( extWorker, targetFirms, size );// number of applications
if ( v[7] > 0 )
	CYCLE_EXT( it, extWorker, targetFirms )
		// add application to the job queue of corresponding firm in sector 2
		EXEC_EXTS( it->ptr, extFirm2, candidates, push_back, applic );

RESULT( v[7] )


EQUATION( "_w" )
/*
Effective wage received.
Adjust employed workers wages according to indexation rules.
*/

h = V( "_employed" );							// employment situation
v[14] = VS( GRANDPARENT, "flagHeterWage" );		// heterogeneous wage mode

// select the correct parameter values for post-change type of firms
i = 1;											// assume pre-change firm
if ( h == 2 )									// employed in sector 2?
{												// handle post-change
	cur = V_EXT( extWorker, employer2 );		// pointer to employer
	if ( VS( cur, "_postChg2" ) )				// employer of post-change type?
	{
		v[15] = VS( GRANDPARENT, "flagIndexWageChg" );	// wage indexation mode
		v[16] = VS( GRANDPARENT, "flagFireRuleChg" );	// firm firing rule
		i = 0;									// correct assumption
	}
}
if ( i )										// use pre-change values
{
	v[15] = VS( GRANDPARENT, "flagIndexWage" );	// wage indexation mode
	v[16] = VS( GRANDPARENT, "flagFireRule" );	// firm firing rule
}

if ( ! h )										// unemployed?
{	// unemployment wage available (flagC == 2, 3, 6 or 7?
	if ( ( int ) VS( GRANDPARENT, "flagC" ) % 4 > 1 )
		v[0] = VS( PARENT, "wUnemp" );			// use benefit
	else
		v[0] = VS( PARENT, "w0min" );			// minimum subsistence

	END_EQUATION( v[0] );
}
else
{
	if ( v[15] == 0 )							// no wage adjustment?
	{
		v[0] = CURRENT;
		goto end_wage;							// still check for minimum wage
	}

	if ( v[14] == 0 )							// homogeneous wages
		END_EQUATION( VS( PARENT, "w" ) );		// use K+S generated value

	if ( v[15] == 2 && h == 2 )					// homogeneous wages?
	{
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		END_EQUATION( VS( cur, "_wo2" ) );		// use current offered wage
	}
	
	v[1] = VS( PARENT, "psi1" );				// inflation adjust. parameter
	v[2] = VS( PARENT, "psi2" );				// general prod. adjust. param.
	v[3] = VS( PARENT, "psi3" );				// unemploym. adjust. parameter
	v[4] = VS( PARENT, "psi4" );				// firm prod. adjust. parameter
	v[5] = VS( CONSMKTL2, "d_cpi" );			// inflation variation
	v[6] = VS( GRANDPARENT, "d_Am");			// general productivity variat.
	v[7] = VLS( PARENT, "d_Ue", 1 );			// unemployment variation
	
	if ( h == 1 )								// worker in sector 1?
		v[8] = VS( CAPMKTL2, "d_Am1");			// sector 1 productivity variat.
	else										// sector 2 workers
	{
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		if ( VS( cur, "_ind_ee2" ) )			// handle entrants
			v[8] = 0;
		else
			if ( v[14] == 1 )					// how consider productivity?
				v[8] = VLS( cur, "_d_A2", 1 );	// product. variation (firm)
			else
				v[8] = max( VL( "_d_Qp", 1 ), 0);// delta pot. prod. (worker)
	}
	if ( VS( GRANDPARENT, "flagNegProdWage" ) == 1 ) // negative product. floor?
		v[8] = max( 0, v[8] );					// apply limit if enabled

	// make sure total productivity effect is bounded to 1
	if ( ( v[2] + v[4] ) > 1 )
		v[2] = max( 1 - v[4], 0 );				// adjust general prod. effect

	// adjust wage by composite index
	v[9] = 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] + v[4] * v[8];
	v[0] = CURRENT * v[9];
	
	// labor sharing mode? (applicable only in sector 2, for non-entrants)
	if ( h == 2 && v[16] == 1 && cur != NULL && ! VS( cur, "_ind_ee2" ) )
	{
		v[10] = V( "_wfull" ) * v[9];			// pre sharing wage ceiling
		WRITE( "_wfull", v[10] );				// keep wage ceiling updated
		// adjust wage as utilization changes but not over ceiling
		v[0] *= 1 + VS( PARENT, "rho" ) * VS( cur, "_d_Qd2e" ) / 
										  VLS( cur, "_Q2e", 1 );
		v[0] = max( v[0], v[10] );
	}
}

// check for abnormal change
v[11] = VS( PARENT, "wcapx" );					// wage cap multiplier
if ( v[11] > 0 )
{
	v[12] = v[0] / CURRENT;						// calculate multiple
	v[13] = v[12] < 1 ? 1 / v[12] : v[12];
	if ( v[13] > v[11] )						// explosive change?
	{
		v[14] = v[0];
		v[0] = v[12] < 1 ? CURRENT / v[11] : CURRENT * v[11];
		LOG( "\n Large wage change (t=%d/worker=%d): w=%.2lf->%.2lf (%.1lfx) cap=%.2lf",
			 t, ( int ) V( "ID" ), CURRENT, v[14], v[13], v[0] );
	}
}

end_wage:
// under minimum wage?
v[0] = max( v[0], VS( PARENT, "wMinPolicy" ) );	// adjust if necessary

RESULT( v[0] )


EQUATION( "_wR" )
/*
Reservation wage
*/

RESULT( VS( PARENT, "wUnemp" ) )				// unemployed wage (benefit)


EQUATION( "_ws" )
/*
Satisfacing wage
*/

j = VS( PARENT, "Ts" );							// wage memory

if ( j == 0 )									// no memory?
	END_EQUATION( V( "_wR" ) )

v[0] = 0;
for ( i = 1; i <= j; ++i )
	v[0] += VL( "_w", i );						// sum past wages

RESULT( v[0] / j )


EQUATION( "_wr" )
/*
Requested/required wage to accept job offer
*/

if ( VS( GRANDPARENT, "flagHeterWage" ) == 0 )	// centralized wage setting?
	END_EQUATION( VS( PARENT, "w" ) );

h = V( "_employed" );							// employment situation

if ( ! h )										// unemployed?
	v[0] = max( V( "_wR" ), V( "_ws" ) );		// yes: base on satisfacing wage
else
	v[0] = V( "_w" ) * ( 1 + VS( PARENT, "epsilon" ) );	// no: base on last wage

v[0] = max( v[0], VS( PARENT, "wMinPolicy" ) );	// adjust to minimum if needed

// check for abnormal change
v[1] = VS( PARENT, "wcapx" );					// wage cap multiplier
if ( CURRENT > 0 && v[1] > 0 )
{
	v[2] = v[0] / CURRENT;						// calculate multiple
	v[3] = v[2] < 1 ? 1 / v[2] : v[2];
	if ( v[3] > v[1] )							// explosive change?
	{
		v[4] = v[0];
		v[0] = v[2] < 1 ? CURRENT / v[1] : CURRENT * v[1];
		LOG( "\n Large wage change (t=%d/worker=%d): wr=%.2lf->%.2lf (%.1lfx) cap=%.2lf",
			 t, ( int ) V( "ID" ), CURRENT, v[4], v[3], v[0] );
	}
}

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_b" )
/*
Bonus received in the period by worker
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
	END_EQUATION( 0 );							// no bonus

cur = V_EXT( extWorker, employer2 );			// pointer to employer

v[1] = VS( cur, "_W2" );						// total wages paid by firm
v[2] = VS( cur, "_B2" );						// total bonuses paid by firm

RESULT( v[1] > 0 ? V( "_w" ) * v[2] / v[1] : 0 )// bonus share


EQUATION( "_Te" )
/*
Number of periods of employment in current firm (0 if just hired)
*/

if ( ! V( "_employed" ) )						// unemployed?
	v[0] = 0.0;									// yes: zero
else											// no: update periods
	if ( V( "_justHired" ) )					// just hired?
	{
		v[0] = 0.0;								// yes: reset counting
		WRITE( "_justHired", 0 );				// no longer just hired
	}
	else
		v[0] = CURRENT + 1;						// no: keep counting

RESULT( v[0] )


EQUATION( "_Tu" )
/*
Number of periods of unemployment (0 if employed)
*/

if ( ! V( "_employed" ) )						// unemployed?
	v[0] = CURRENT + 1;							// yes: one period more
else
	v[0] = 0.0;									// no: zero periods

RESULT( v[0] )


EQUATION( "_d_Qp" )
/*
Worker productivity change rate (%)
*/

v[1] = VL( "_Qp", 1 );
v[2] = VS( GRANDPARENT, "mdw" );				// multiple to define limits

v[0] = ( v[1] != 0 ) ? V( "_Qp" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limit
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "_Q" )
/*
Effective production in period (considering firm labor utilization).
Result is already scaled from Qp.
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
	END_EQUATION( 0 );							// no production

cur = V_EXT( extWorker, employer2 );			// pointer to employer

RESULT( V( "_Qp" ) * VS( cur, "_Lu2e" ) )		// Q = Qp * Lut


EQUATION( "_CQ" )
/*
Cumulated production with current technology
*/

// check if worker changed machine vintage operated and reset the accumulator
if ( V( "_vintage" ) != VL( "_vintage", 1 ) )
	v[0] = 0;
else
	v[0] = CURRENT + V( "_Q" );

RESULT( v[0] )


/*======================== STATISTICS-ONLY EQUATIONS =========================*/

EQUATION( "_rw" )
/*
Real wage (excluding unemployment benefit) received by worker
*/

if ( V( "_employed" ) )
	v[0] = V( "_w" ) / VS( CONSMKTL2, "cpi" );
else
	v[0] = 0;

RESULT( v[0] )
