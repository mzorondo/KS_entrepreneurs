/******************************************************************************

	FIRM2 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm2 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_postChg2" )
/*
Evaluate the type of the firm in terms of the reform implemented in t=TregChg.
If type is 0, firm is of pre-change type (all firms before t=TregChg).
If type is 1, firm is of post-change type.
After t=TregChg, all entrant firms are of post-change type until the joint
market share of post-change firms reach sCritChg, after that the probability
of a entrant be of the post-change type in time t is equal to the joint share
of post-change firms in time t-1.
If TregChg is 0, there is no change.
*/

if ( CURRENT == 1 )								// already of changed type?
	END_EQUATION( 1 );							// keep
	
i = VS( GRANDPARENT, "TregChg" );				// time for regime change
if ( i == 0 || t < i )							// before regime change?
{
	END_EQUATION( 0 );							// it's pre-change type
}
else
{
	if ( VS( GRANDPARENT, "flagAllFirmsChg" ) )	// all firms change at once?
	{
		END_EQUATION( 1 );						// it's post-change type
	}
	else
	{
		if ( ! V( "_ind_ee2" ) )				// not an entrant?
			END_EQUATION( CURRENT );			// keep
	}
}

if ( ! VLS( PARENT, "f2critChg", 1 ) )			// critical threshold not met?
	// use fixed proportion of types
	v[0] = RND < VS( PARENT, "ent2HldShr" ) ? 1 : 0;
else
{
	// draw probability floor
	v[1] = max( VLS( PARENT, "f2postChg", 1 ), VS( PARENT, "f2minPostChg" ) );
	v[0] = RND < v[1] ? 1 : 0;					// draw type according distrib.
}

RESULT( v[0] )


EQUATION( "_f2e" )
/*
Effective market share of firm in sector 2. It is computed using a replicator 
equation over the relative competitiveness of the firm.
*/

if ( V( "_ind_ee2" ) )
	END_EQUATION( 0 );							// non-producing entrant

// handle negative and positive competitiveness scales
v[1] = ( VS( GRANDPARENT, "flagCompetEq" ) == 2 ) ? VS( PARENT, "chi" ) : 
													- VS( PARENT, "chi" );
// replicator equation					
v[0] = VL( "_f2", 1 ) * ( 1 + v[1] * 
						  ( V( "_E2e" ) / VS( PARENT, "Eavg2" ) - 1 ) );

// limit to 1 (upper) and slightly below (multi-period) exit threshold
// to ensure firm sells production before leaving the market
RESULT( max( min( v[0], 1 ), 0.99 * V( "exit2" ) / V( "nexit2" ) ) )


EQUATION( "_E2e" )
/*
Effective competitiveness of a firm in sector 2, considering the price, 
unfilled demand and the quality of the product for the consumer
*/

if ( V( "_ind_ee2" ) )
	END_EQUATION( VLS( PARENT, "Eavg2", 1 ) );	// non-producing entrant

v[10] = VS( PARENT, "omega1" );					// competitiveness weights
v[11] = VS( PARENT, "omega2" );
v[12] = VS( PARENT, "omega3" );

if ( VS( GRANDPARENT, "flagCompetEq") == 2 )	// use rescaled weights?
{
	v[1] = VS( PARENT, "pMin2" );
	v[2] = VS( PARENT, "pMax2" );
	v[3] = VS( PARENT, "lMin2" );
	v[4] = VS( PARENT, "lMax2" );
	v[5] = VS( PARENT, "qMin2" );
	v[6] = VS( PARENT, "qMax2" );

	// rescaled to [0,1] price
	v[7] = v[2] > v[1] ? ( V( "_p2" ) - v[1] ) / ( v[2] - v[1] ) : 0;
	// rescaled to [0,1] unfilled demand
	v[8] = v[4] > v[3] ? ( V( "_l2" ) - v[3] ) / ( v[4] - v[3] ) : 0;
	// rescaled to [0,1] quality
	v[9] = v[6] > v[5] ? ( V( "_q2" ) - v[5] ) / ( v[6] - v[5] ) : 0;

	// competitivity rescaled to [0,1]
	v[0] = ( v[10] + v[11] - v[10] * v[7] - v[11] * v[8] + v[12] * v[9] ) / 
		   ( v[10] + v[11] + v[12] );
}
else											// no: just so simple normaliz.
{
	v[0] = - v[10] * V( "_p2" ) / VS( PARENT, "pAvg2" )
		   - v[11] * V( "_l2" ) / VS( PARENT, "lAvg2" )
		   + v[12] * V( "_q2" ) / VS( PARENT, "qAvg2" );
}

RESULT( v[0] )


EQUATION( "_q2" )
/*
Product quality of a firm in sector 2.
Equal to the average of the log tenure skills of workers.
*/

v[0] = i = 0;									// accumulators
CYCLE_EXT( it, extFirm2, workers )				// run through all employees
{
	v[0] += VS( it->ptr, "_sT" );
	i++;
}

RESULT( i > 0 ? v[0] / i : VS( LABMKTL2, "sTmin" ) )


EQUATION( "_d_Qd2e" )
/*
Desired production change (absolute) for a firm in sector 2, 
considering its previous potential as base
*/

v[1] = V( "_Qd2" );								// desired production

if ( V( "_Q2" ) < 1 )							// is firm exiting ?
	v[0] = 0;
else
	if ( V( "_ind_ee2" ) )						// is firm entering?
		v[0] = v[1];							// start from zero
	else
		v[0] = v[1] - V( "_Qp2p" );				// estimate change

RESULT( v[0] )


EQUATION( "_Q2e" )
/*
Effective production for a firm in sector 2
*/

v[1] = V( "_Qd2" );								// desired production
v[2] = V( "_Qp2e" );							// effective potential production

if ( V( "_Q2" ) < 1 )							// is firm exiting?
	v[0] = 0;
else
	if ( V( "_ind_ee2" ) )						// is firm entering?
		v[0] = v[1];							// start from zero
	else
		if ( v[1] > v[2] ) 
			v[0] = v[2];						// production labor constrained
		else
			v[0] = v[1];						// ok to produce desired quant.

RESULT( v[0] )


EQUATION( "_d_Ld2e" )
/*
Expected incremental labor demand of firm in sector 2 for the period.
Consider current technology productivity and public skills for expansion
and current productivity for contractions.
May be different from the effective change in employed labor due to the 
detailed firing and hiring processes that consider individual skills of workers.
*/

i = V( "_ind_ee2" );							// entrant firm state
v[1] = V( "_d_Qd2e" );							// incremental production

if ( i || v[1] > 0 )							// entrant or growing/hiring?
	v[0] = v[1] / V( "_A2p" );					// yes:use expected productivity
else
	v[0] = v[1] / VL( "_A2e", 1 );				// no: use past productivity

// fire all but not more
v[0] = floor( max( v[0], i ? 0 : - VL( "_L2e", 1 ) ) );

RESULT( v[0] )


EQUATION( "_fires2e" )
/*
Apply the appropriate firing rule and count fires in sector 2 firms.
Firing is done using the information of the potential productivity of
each worker.
*/

// firing rule algorithm: fires workers according to the mode and capacity needs

if ( V( "_ind_ee2" ) )							// firm just entered?
	v[0] = fire_workers( p, MODE_EXIT, 0, &v[2] );// fire all old workers
else
{
	v[0] = 0;									// workers to fire
	v[1] = max( V( "_Qp2p" ) - V( "_Qd2" ), 0 );// expected extra capacity

	// check if would fire too many workers because of scaling (# of "modules")
	v[2] = VS( LABMKTL2, "laborScale" ) * VL( "_A2e", 1 );
												// prod.-adjusted module size
	v[1] /= v[2];		 						// # of modules to fire
	v[1] = floor( v[1] ) * v[2];				// rounded down capacity shrink
	
	// pick the appropriate firing rule
	int fRule = V( "_postChg2" ) ? VS( GRANDPARENT, "flagFireRuleChg" ) : 
								   VS( GRANDPARENT, "flagFireRule" );
	switch ( fRule )
	{
		case 0:									// never fire (exc. retirement)
		case 1:									// never fire with sharing
		default:
			v[0] = 0;
			break;
		case 2:									// only fire if firm downsizing
			// production being reduced and extra capacity is expected?
			if ( V( "_d_Qd2e" ) < 0 && v[1] > 0 )// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
			else
				v[0] = 0;
			break;
		case 3:									// only fire if firm at losses
			// production being reduced and extra capacity is expected?
			if ( VL( "_Pi2", 1 ) < 0 && v[1] > 0 )	// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
			else
				v[0] = 0;
			break;
		case 4:									// fire if payback is achieved
			// fire negative payback workers
			v[0] = fire_workers( p, MODE_PBACK, v[1], &v[2] );
			break;
		case 5:									// fire when contract ends
			// fire all workers with finished contracts
			v[0] = fire_workers( p, MODE_ALL, v[1], &v[2] );
			break;
		case 6:									// reg. 5 until t=T, then reg. Y
			// fire non needed, non stable workers
			v[0] = fire_workers( p, MODE_IPROT, v[1], &v[2] );
			break;
	}
}

RESULT( v[0] )


EQUATION( "_wo2" )
/*
Wage offer to workers in queue of firm in sector 2
*/

if ( V( "_d_Ld2e" ) <= 0 )						// nobody to hire?
{
	EXEC_EXT( extFirm2, candidates, clear );	// clear existing applic. queue
	END_EQUATION( VLS( PARENT, "woAvg2", 1 ) );	// minimum pro-forma offer
}
	
h = V( "_ind_ee2" );							// entrant in period flag

if ( VS( GRANDPARENT, "flagHeterWage" ) == 0 )	// centralized wage setting?
	v[0] = VS( LABMKTL2, "w" );					// use K+S set wage
else
{
	// handle different wage offer strategies
	int wOffer = V( "_postChg2" ) ? VS( GRANDPARENT, "flagWageOfferChg" ) : 
									VS( GRANDPARENT, "flagWageOffer" );
	if ( wOffer == 0 )							// wage premium mode?
	{
		if ( h )								// if entrant
			v[0] = VLS( PARENT, "woAvg2", 1 );	// use market average as base
		else
			v[0] = CURRENT;
		
		switch ( ( int ) VS( GRANDPARENT, "flagWagePremium" ) )
		{										// define wage premium type
			case 0:								// no premium
			default:
				break;
			
			case 1:								// indexed premium (WP1)
				v[1] = VS( LABMKTL2, "psi1" );	// inflation adjust. parameter
				v[2] = VS( LABMKTL2, "psi2" );	// general prod. adjust. param.
				v[3] = VS( LABMKTL2, "psi3" );	// unemploym. adjust. parameter
				v[4] = VS( LABMKTL2, "psi4" );	// firm prod. adjust. parameter
				v[11] = VS( LABMKTL2, "psi5" );	// firm vacancy booster param.
				v[5] = VS( PARENT, "d_cpi" );	// inflation variation
				v[6] = VS( GRANDPARENT, "d_Am");// general productivity variat.
				v[7] = VLS( LABMKTL2, "d_Ue", 1 );	// unemployment variation
				// notional productivity variation (firm), consider entrants
				v[8] = h ? 0 : VL( "_d_A2", 1 );
				// negative product. floor?
				if ( VS( GRANDPARENT, "flagNegProdWage" ) == 1 )
					v[8] = max( 0, v[8] );		// apply limit if enabled
				v[12] = VL( "_Lvacan2e", 1 );	// previous vacancy rate
				
				// make sure total productivity effect is bounded to 1
				if ( ( v[2] + v[4] ) > 1 )
					v[2] = max( 1 - v[4], 0 );	// adjust general prod. effect

				v[0] *= 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] + 
						v[4] * v[8] + v[11] * v[12];
				break;

			case 2:								// endogenous mechanism (WP2)
				// introduce noise it the firm reading of the average offers
				v[9] = VLS( PARENT, "woAvg2", 1 );
				v[9] = norm( v[9], VS( PARENT, "woErrSD" ) * v[9] );
				if ( v[0] != 0 )				// valid  offer last period?
					v[0] *= 1 + max( v[9] / v[0] - 1, 0 );
				else							// no: use market average
					v[0] = VLS( PARENT, "woAvg2", 1 );
				break;
		}
	}
	else		
	{											// lowest wage mode
		VS( LABMKTL2, "applAvg" );				// ensure applications are done
		k = VS( LABMKTL2, "laborScale" );		// labor scaling
		j = ceil( V( "_d_Ld2e" ) * ( 1 + VS( LABMKTL2, "theta" ) ) / k );
												// number of workers (scaled)
		// sort firm's candidate list according to the defined strategy
		int hOrder = V( "_postChg2" ) ? VS( GRANDPARENT, "flagHireOrder2Chg" ) : 
										VS( GRANDPARENT, "flagHireOrder2" );
		order_workers( hOrder, & P_EXT( extFirm2 ) -> candidates );

		// search candidates set (increasing wage requests) for enough workers
		i = 0;									// workers counter
		v[0] = 0;								// highest wage found
		CYCLE_EXT( it, extFirm2, candidates )	// run over enough candidates
		{
			if ( it->attr1 > v[0] )				// new high wage request?
				v[0] = it->attr1;				// i-th worker wage
				
			if ( ++i >= j )
				break;							// stop when enough workers
		}
		
		if ( v[0] == 0 )						// no worker in queue
			v[0] = CURRENT;						// keep current offer
	}
}

// check for abnormal change
v[13] = VS( LABMKTL2, "wcapx" );				// wage cap multiplier
if ( ! h && v[13] > 0 )
{
	v[14] = v[0] / CURRENT;						// calculate multiple
	v[15] = v[14] < 1 ? 1 / v[14] : v[14];
	if ( v[15] > v[13] )						// explosive change?
	{
		v[16] = v[0];
		v[0] = v[14] < 1 ? CURRENT / v[13] : CURRENT * v[13];
		LOG( "\n Large wage change (t=%d/firm2=%d): wo2=%.2lf->%.2lf (%.1lfx) cap=%.2lf",
			 t, ( int ) V( "ID2" ), CURRENT, v[16], v[15], v[0] );
	}
}

// check if non-entrant firm is able to pay wage
if ( ! h )
{
	v[10] = VL( "_p2", 1 ) * VL( "_A2e", 1 ) / ( 1 + VS( PARENT, "mu2Min" ) );	
												// max wage for minimum markup
	if ( v[10] > 0 && v[0] > v[10] )			// over max?
		v[0] = v[10];
	else
		if ( v[10] <= 0 )						// max can't be calculated?
			v[0] = min( v[0], CURRENT );		// limit to current
}

// under unemployment benefit or minimum wage? Adjust if necessary
v[0] = max( v[0], max( VS( LABMKTL2, "wUnemp" ), VS( LABMKTL2, "wMinPolicy" ) ) );

// save offer in global offers set
setElem offer = { .ID = ( int ) V( "ID2" ), .ptr = p, 
				  .attr1 = v[0], .attr2 = VL( "_L2e", 1 ) };
V_OS_COUNTRYS( GRANDPARENT, firms2wo, push_back, offer );

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_Pi2rate" )
/*
Profit rate of firm in sector 2 calculated as profits over capital
*/

v[1] = VL( "_K2", 1 );							// use contemporaneous version

RESULT( v[1] > 0 ? V( "_Pi2" ) / v[1] : 0 )


EQUATION( "_hires2e" )
/*
Effective number of workers hired in period for firm in sector 2.
The variable is usually calculated in equation for variable "hires2e" 
(aggregated hires)
*/

RESULT( 0 )


EQUATION( "_quits2" )
/*
Number of workers quitting jobs (not fired) in period for firm in sector 2.
The variable is usually calculated in equation for variable "quits" 
(aggregated quits) or "hires2e".
*/

RESULT( 0 )


EQUATION( "_retires2" )
/*
Number of workers retiring from jobs (not fired) in period for firm in sector 2.
The variable is usually calculated in equation for variable "retires" 
(aggregated retires)
*/

RESULT( 0 )


EQUATION( "_Ld2e" )
/*
Desired labor supply of firm in sector 2
*/

RESULT( ( V( "_ind_ee2" ) ? 0 : VL( "_L2e", 1 ) ) + V( "_d_Ld2e" ) )


EQUATION( "_L2e" )
/*
Effective number of workers for firm in sector 2 (absolute)
Result is scaled according to the defined scale
*/

VS( PARENT, "hires2e" );						// make sure hiring done

RESULT( EXEC_EXT( extFirm2, workers, size ) * VS( LABMKTL2, "laborScale" ) )


EQUATION( "_Lu2e" )
/*
Labor utilization (demanded/employed) for firm in sector 2
*/

v[1] = V( "_Ld2e" );							// employer total labor demand
v[2] = V( "_L2e" );								// effective number of workers

if ( v[2] > v[1] && v[2] != 0 )					// adjust for excess workers?
	v[0] = v[1] / v[2];
else
	v[0] = 1.0;

RESULT( v[0] )


EQUATION( "_JO2" )
/*
Open job positions for a firm in sector 2
It doesn't consider quits (to be replaced) in current period
*/

v[1] = V( "_d_Ld2e" );							// labor demand change
v[2] = VS( LABMKTL2, "theta" );					// extra workers factor

// firm current net demand for workers plus slack (s) scaled and rounded up
RESULT( max( 0, ceil( v[1] * ( 1 + v[2] ) ) ) )


EQUATION( "_Lvacan2e" )
/*
Net vacancy rate of labor (unfilled positions over labor employed) for firm
in sector 2 (effective)
*/

v[1] = V( "_L2e" );								// current number of workers
v[2] = V( "_JO2" );								// current open positions

if( v[1] == 0 )									// firm has no worker?
	v[0] = ( v[2] == 0 ) ? 0 : 1;				// handle limit case
else
	v[0] = min( v[2] / v[1], 1 );				// or calculate the regular way

RESULT( v[0] )


EQUATION( "_W2" )
/*
Total wages paid by firm in sector 2
*/

if ( EXEC_EXT( extFirm2, workers, size ) <= 0 )	// no worker in firm?
	END_EQUATION( 0 );

v[0] = 0;										// wage accumulator
CYCLE_EXT( it, extFirm2, workers )				// run through all employees
	v[0] += VS( it->ptr, "_w" );				// adding wages

RESULT( v[0] * VS( LABMKTL2, "laborScale" ) )	// consider labor scaling


EQUATION( "_wAvg2" )
/*
Average wage paid by firm in sector 2
*/

j = EXEC_EXT( extFirm2, workers, size );		// workers in firm

if ( j == 0 ) 									// if no worker in firm
	v[0] = VLS( PARENT, "wAvg2", 1 );			// use sector average
else
{
	v[0] = 0;									// wage accumulator
	CYCLE_EXT( it, extFirm2, workers )			// run through all employees
		v[0] += VS( it->ptr, "_w" );			// adding wages
	v[0] /= j;
}

RESULT( v[0] )


EQUATION( "_Qp2p" )
/*
Expected potential production with existing workers for a firm in sector 2
*/

v[0] = 0;										// accumulator

CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
	v[0] += VLS( it->ptr, "_Qp", 1 );			// add worker existing potential

RESULT( v[0] )


EQUATION( "_Qp2e" )
/*
Effective potential production with the current workers for a firm in sector 2
*/

v[0] = 0;										// accumulator

CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
	v[0] += VS( it->ptr, "_Qp" );				// add worker current potential

RESULT( v[0] )


EQUATION( "_Qu2e" )
/*
Capacity (capital+labor) utilization for a firm in sector 2
*/

v[1] = V( "_Qp2e" );							// effective production

RESULT( v[1] == 0 ? 0 : V( "_Q2e" ) / v[1] )	// util = real / potential


EQUATION( "_A2p" )
/*
New workers potential productivity for firm in sector 2
*/

VS( PARENT, "sVavg2" );							// make sure vintage table updt.

j = V( "_fornit" );								// current machine supplier
v[1] = V_O_COUNTRYS( GRANDPARENT, A, t, j );	// vintage max. productivity

if ( VS( GRANDPARENT, "flagFirmLBU" ) )			// firm level learning-by-use?
	v[0] = V_O_COUNTRYS( GRANDPARENT, sp2A2, t, j ) * v[1];
else
	v[0] = V_2S_COUNTRYS( GRANDPARENT, vintProd, t - 1, j - 1, sVp ) * v[1];	
												// expected prod. of new workers
RESULT( v[0] )


EQUATION( "_A2e" )
/*
Labor effective productivity for firm in sector 2
*/

if ( t == 1 )									// handle initial condition
	END_EQUATION( VS( GRANDPARENT, "A0" ) );

v[1] = V( "_L2e" );								// effective number of workers
v[2] = V( "_Qp2e" );							// effective capacity

if ( v[1] == 0 || v[2] == 0 )					// invalid data?
	v[0] = V( "_A2p" );							// new workers productivity
else
	v[0] = v[2] / v[1];							// calculate new

RESULT( v[0] )


EQUATION( "_d_A2" )
/*
Firm notional productivity rate of change (%)
Used for wages adjustment only
*/

if ( V( "_ind_ee2" ) )							// entrants have change = 0
	END_EQUATION( 0 );

v[1] = V( "_A2" );								// current potential productiv.
v[2] = VL( "_A2", 1 );							// past productivity
v[3] = VS( GRANDPARENT, "mdw" );				// multiple to define limits

v[0] = v[2] > 0 ? v[1] / v[2] - 1 : 0;			// handle initial periods

v[0] = min( v[0], v[1] * v[3] );				// apply limit
v[0] = max( v[0], - v[1] * v[3] );

RESULT( v[0] )


EQUATION( "_sTmin2" )
/*
Minimum workers tenure skills of a firm in sector 2
*/

i = VS( GRANDPARENT, "flagWorkerLBU" );			// worker-level learning mode
if ( i == 0 || i == 1 )							// no learning by tenure mode?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = DBL_MAX;									// current minimum
CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
{
	v[1] = VS( it->ptr, "_sT" );				// worker current skills
	if ( v[1] < v[0] )
		v[0] = v[1];							// keep minimum					
}

RESULT( v[0] == DBL_MAX ? CURRENT : v[0] )		// handle the no worker case


EQUATION( "_sAvg2" )
/*
Weighted average workers compound skills of a firm in sector 2
*/

if ( VS( GRANDPARENT, "flagWorkerLBU" ) == 0 )	// no learning ?
	END_EQUATION( 1 );							// skills = 1
	
v[0] = i = 0;									// accumulators
CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
{
	v[0] += VS( it->ptr, "_s" );				// add worker compound skills
	i++;
}

RESULT( ( i > 0 ) ? v[0] / i : 1 )				// handle the no worker case


EQUATION( "_oldVint2" )
/*
Oldest vintage (time) in use by firm in period
This is the time of vintage launch
*/

k = V( "ID2" );									// firm ID
h = VS( CAPMKTL2, "F1max" );					// number of suppliers

for ( i = VLS( PARENT, "oldVint2", 1 ); i <= t; ++i )	// run across periods
{
	int totMach = 0;							// machine counter in period
	for ( j = 1; j < h; ++j )					// run across suppliers
		totMach += V_3A_COUNTRYS( GRANDPARENT, g, i - 1, j - 1, k - 1 );
	// stop when old machines in operation are found
	if ( totMach > 0 )
		break;
}

RESULT( i )


EQUATION( "_lifeCycle2" )
/*
Firm stage in life cycle:
0 = pre-operational entrant firm
1 = operating entrant firm (first period producing)
2 = incumbent firm
3 = exiting firm
*/

if ( CURRENT < 2 )								// don't touch 2 and 3 status
	switch( ( int ) CURRENT )
	{
		case 0:									// pre-operational entrant
		default:
			if ( V( "_Q2e" ) > 0 )				// is firm producing?
				v[0] = 1;						// turn into operational entrant
			else
				v[0] = 0;						// keep as pre-op. entrant
			break;
			
		case 1:									// operating entrant
			v[0] = 2;							// turn into incumbent
			break;
	}
else
	v[0] = CURRENT;

RESULT( v[0] )


/*======================== STATISTICS-ONLY EQUATIONS =========================*/

EQUATION( "_NW2chg" )
/*
Change in net wealth for firm in sector 2
*/

RESULT( V( "_NW2" ) - VL( "_NW2", 1 ) )


EQUATION( "_Ld2gap" )
/*
Gap between the desired number of workers and the effective one
*/

if ( V( "_ind_ee2" ) && VS( GRANDPARENT, "flagENTRY" ) >= 2 )
	v[0] = 0;									// non-producing entrant
else
	v[0] = V( "_Ld2e") - V( "_L2e" );

RESULT( v[0] )


EQUATION( "_rwAvg2" )
/*
Average real wage paid by firm in sector 2
*/

RESULT( V( "_wAvg2" ) / VS( PARENT, "cpi" ) )
