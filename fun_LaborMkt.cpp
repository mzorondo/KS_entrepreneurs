/*======================== ADDITIONAL CODE TO INCLUDE ========================*/

// LSD and K+S macros and objects definition
#include "fun_head.h"							// LSD definitions
#include "investment_country.h"					// K+S definitions

// C++ additional standard libraries
#include <algorithm>							// sort library
#include <vector>								// vector container library

// workaround for gcc bug when using LSD 6.4 in linux
#ifndef _LSD_MAJOR_								// check for LSD lower than 7.0
#define NAMESPACE std::
#endif

using namespace std;							// libraries name space default

/*============================ ADDITIONAL CLASSES ============================*/

// set comparison predicates for searching and ordering set elements
bool sameID( setElem el1, setElem el2 ) { return el1.ID == el2.ID; };
bool ascend( setElem el1, setElem el2 ) { return el1.attr < el2.attr; };
bool descend( setElem el1, setElem el2 ) { return el1.attr > el2.attr; };

// define list finder function
set::iterator find_elem( set *blist, int tID )
{
	set::iterator it;
	for ( it = blist->begin(); it != blist->end() && it->ID != tID; ++it );
	return it;
};

// define global list iterators
set::iterator it, it1, it2;						// iterators to list sets

/*============================ ADDITIONAL MACROS =============================*/

// macros to pack/unpack vintage (machine technological generation) data
#define VINTAGE( X, Y ) \
	( trunc( X ) + ( double ) trunc( Y ) / 10000 )
#define T0( X ) \
	( ( int ) trunc( X ) )
#define FIRM1( Y ) \
	( ( int ) round( 10000 * ( ( Y ) - trunc( Y ) ) ) )

MODELBEGIN

fast = true;									// disable full logging (=true)

//DEBUG_AT( 1 )									// enable debug mode (SLOW!!!)

/******************************************************************************

	LABOR MARKET ADDITIONAL EQUATIONS
	---------------------------------

	Equations that are specific to the labor market model are coded below.
 
 ******************************************************************************/

/*========================= WORKER OBJECT EQUATIONS ==========================*/

/*------------------------------ Key equations -------------------------------*/

EQUATION( "_searchProb" )
/*
Probability of searching for job in period (individual)
*/

switch ( ( int ) V( "flagSearchDisc" ) )		// handle discouragement mode
{
	case 0:										// always search
		v[0] = 1;
		break;

	case 1:										// global search
		v[0] = V( "searchProb" );
		break;

	case 2:										// individual search
		v[1] = V( "lambda" );
		v[2] = V( "_Tu" );						// periods unemployed
		v[0] = v[1] * exp( - v[1] * v[2] );		// compute individual prob.
		break;
}

RESULT( min( v[0], 1 ) )


EQUATION( "_appl" )
/*
Number of job applications for firms in the period.
Insert candidate in the corresponding sector 1 and 2 firms' queues.
If 0 < nQemp/nWunemp < 1, use the value to draw the probability to apply
at least fot one firm.
*/

EXEC_EXT( extWorker, targetFirms, clear );		// clear existing targets list

k = V( "_employed" );							// employment status to define
v[1] = k ? V( "nQemp" ) : V( "nQunemp");		// max num. of queues to apply
if ( v[1] == 0 )								// no applications to do?
	END_EQUATION( 0 );							// just quit

switch ( ( int ) V( "flagSearchMode") )
{
	case 0:										// always search
		v[2] = V( "_searchProb" ) * v[1];		// effective queues to apply
		break;
	case 1:										// search only if unemployed
		if ( ! k )
			v[2] = V( "_searchProb" ) * v[1];
		else
			v[2] = 0;
		break;
	case 2:										// search if wage below average
		if ( VL( "_w", 1 ) < VL( "woAvg2", 1 ) )
			v[2] = V( "_searchProb" ) * v[1];
		else
			v[2] = 0;
		break;
}

if ( v[2] > 0 && v[2] < 1 )						// handle "fractional" number
	h = ( RND < v[2] ) ? 1 : 0;					// by drawing its probability
else
	h = floor( v[2] );

// apply to each queue, until all are done, skipping repeated firms
V( "firms2wgtd" );								// make sure weights are updat. 
double *weight = VS_P_COUNTRY( PARENT, firms2wgtd );	// firms weights vector
i = 0; 											// number of iterations limiter
k = V( "N2" );									// number of firms
while ( EXEC_EXT( extWorker, targetFirms, size ) < h )
{
	double acMS = RND;							// take a random number in [0,1]
	
	// see which firm is in that position for accumulated market share
	// in practice, it draws firms with probability proportional to m.s.
	double *f = upper_bound( weight, weight + k, acMS );

	// calculate position (index) in the array (same as firm ID - 1)
	int firm = f - weight + 1;
	if ( firm > k )								// work-around for errors
		firm = k;

	// add firm to targets list
	const setElem target = 
		{ .ID = firm, .ptr = VS_1P_COUNTRY( PARENT, firms2ptr, firm - 1 ), .attr = 0 };
	EXEC_EXT( extWorker, targetFirms, push_back, target );

	// but remove previous instance if firm is repeated
	EXEC_EXT( extWorker, targetFirms, unique, sameID );

	if ( ++i > ( 2 * v[1] ) )					// probably too few firms?
		break;									// stop searching
}

j = V( "ID" );
if ( V( "flagUseReqWageInfo" ) == 0 )			// firms consider wage requests?
	v[3] = VL( "_s", 1 );						// no: inform current skills
else											// yes: workers present req. w.
	v[3] = V( "_wr" );							// inform current wage requested

// set application as a list item
const setElem applic = { .ID = j, .ptr = p, .attr = v[3] };

// insert worker application in the selected firms' queues
CYCLE_EXT( it, extWorker, targetFirms )
	// add application to the job queue of corresponding firm in sector 2
	EXECS_EXT( it->ptr, extFirm2, candidates, push_back, applic );

if ( h > 0 && k != 1 )							// apply to setor 1 if not there
	VS_OS_COUNTRY( PARENT, firms1candidates, push_back, applic );	
												// sector 1 queue pool

RESULT( EXEC_EXT( extWorker, targetFirms, size ) )


EQUATION( "_wR" )
/*
Reservation wage
*/

RESULT( V( "wUnemp" ) )							// unemployed wage (benefit)


EQUATION( "_ws" )
/*
Satisfacing wage
*/

v[1] = V( "Ts" );								// wage memory

if ( v[1] == 0 )								// no memory?
	END_EQUATION( V( "_wR" ) )

v[0] = 0;
for ( i = 1; i <= v[1]; ++i )
	v[0] += VL( "_w", i );						// sum past wages

RESULT( v[0] / v[1] )


EQUATION( "_wr" )
/*
Requested/required wage to accept job offer
*/

if ( V( "flagHeterWage" ) == 0 )				// centralized wage setting?
	END_EQUATION( V( "w" ) );

if ( ! V( "_employed" ) )						// unemployed?
	v[0] = max( V( "_wR" ), V( "_ws" ) );		// yes: base on satisfacing wage
else
	v[0] = V( "_w" ) * ( 1 + V( "epsilon" ) );	// no: base on last wage

v[0] = max( v[0], V( "wMinPolicy" ) );			// adjust to minimum if needed

// check for abnormal change
v[1] = V( "wcapx" );							// wage cap multiplier
if ( CURRENT > 0 && v[1] > 0 )
{
	v[2] = v[0] / CURRENT;						// calculate multiple
	v[3] = v[2] < 1 ? 1 / v[2] : v[2];
	if ( v[3] > v[1] )							// explosive change?
	{
		v[0] = v[2] < 1 ? CURRENT / v[1] : CURRENT * v[1];
		if ( ! fast  )
			plog( "\n Warning: too big wage request! (capped)" );
	}
}

RESULT( v[0] )


EQUATION( "_w" )
/*
Effective wage received.
Adjust employed workers wages according to indexation rules.
*/

h = V( "_employed" );							// employment situation

if ( ! h )										// unemployed?
	if ( V( "flagC" ) == 2 )					// unemployment wage available?
		v[0] = V( "wUnemp" );					// use benefit
	else
		v[0] = 0;
else
{
	if ( V ( "flagIndexWage" ) == 0 )			// no wage adjustment?
		END_EQUATION( CURRENT );

	if ( V( "flagHeterWage" ) == 0 )			// homogeneous wages
		END_EQUATION( V( "w" ) );				// use K+S generated value

	if ( V ( "flagIndexWage" ) == 2 && h == 2 )	// homogeneous wages?
	{
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		END_EQUATION( VS( cur, "_wo2" ) );		// use current offered wage
	}
	
	v[1] = V( "psi1" );							// inflation adjust. parameter
	v[2] = V( "psi2" );							// general prod. adjust. param.
	v[3] = V( "psi3" );							// unemploym. adjust. parameter
	v[4] = V( "psi4" );							// firm prod. adjust. parameter
	v[5] = V( "d_cpi" );						// inflation variation
	v[6] = V( "d_Am");							// general productivity variat.
	v[7] = VL( "d_Ue", 1 );						// unemployment variation
	
	if ( h == 1 )								// worker in sector 1?
		v[8] = v[6];							// average productivity variation
	else										// sector 2 workers
	{
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		switch ( ( int ) V( "flagHeterWage" ) )	// how consider productivity?
		{	
			case 0:								// all homogeneous (K+S std.)
				END_EQUATION( V( "w" ) );		// use K+S generated value
				break;	
			case 1:								// firm-level heterogeneity
				if ( VS( cur, "_ind_ee2" ) )	// handle entrants
					v[8] = 0;
				else
					v[8] = VLS( cur, "_d_A2", 1 );	// product. variation (firm)
				if ( V( "flagNegProdWage" ) == 1 )	// negative product. floor?
					v[8] = max( 0, v[8] );		// apply limit if enabled
				break;	
			case 2:								// worker-level heterogeneity
				v[8] = VL( "_d_s", 1 );			// delta skills (worker)
				break;
		}
	}

	// make sure total productivity effect is bounded to 1
	if ( ( v[2] + v[4] ) > 1 )
		v[2] = max( 1 - v[4], 0 );				// adjust general prod. effect

	// adjust wage by composite index
	v[9] = 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] + v[4] * v[8];
	v[0] = CURRENT * v[9];
	
	// labor sharing mode? (applicable only in sector 2, for non-entrants)
	if ( h == 2 && V( "flagFireRule" ) == 1 && 
		 cur != NULL && ! VS( cur, "_ind_ee2" ) )
	{
		v[10] = V( "_wfull" ) * v[9];			// pre sharing wage ceiling
		WRITE( "_wfull", v[10] );				// keep wage ceiling updated
		// adjust wage as utilization changes but not over ceiling
		v[0] *= 1 + V( "rho" ) * VS( cur, "_d_Qd2e" ) / VLS( cur, "_Q2e", 1 );
		v[0] = max( v[0], v[10] );
	}
	
	// under minimum wage?
	v[0] = max( v[0], V( "wMinPolicy" ) );		// adjust if necessary
}

// check for abnormal change
v[11] = V( "wcapx" );							// wage cap multiplier
if ( v[11] > 0 )
{
	v[12] = v[0] / CURRENT;						// calculate multiple
	v[13] = v[12] < 1 ? 1 / v[12] : v[12];
	if ( v[13] > v[11] )						// explosive change?
	{
		v[0] = v[12] < 1 ? CURRENT / v[11] : CURRENT * v[11];
		if ( ! fast  )
			plog( "\n Warning: too big wage adjustment! (capped)" );
	}
}

RESULT( v[0] )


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
Worker skills in last period technology vintage
*/

if ( V( "flagLearnByUsing" ) == 0 )				// no learning by using
	END_EQUATION( 1.0 );						// skills = 1
	
v[1] = VL( "_vintage", 1 );						// vintage used by worker in t-1
if ( v[1] == 0.0 )								// discard unempl./sect.1 in t-1
	END_EQUATION( V( "sigmaA2" ) );				// skills = public skills

v[2] = VL( "_CQ", 1 );

if ( v[2] == 0.0 )								// no production yet
	v[0] = VS_2S_COUNTRY( PARENT, vintProd, 
						  T0( v[1] ) - 1, FIRM1( v[1] ) - 1, sp );
												// start with public skills
else
	v[0] = CURRENT + V( "sigma" ) * ( VL( "_Q", 1 ) / v[2] ) * 
					 CURRENT * ( 1 - CURRENT );
												// update skills
RESULT( v[0] )


EQUATION( "_pBack" )
/*
Worker current payback for the employing firm.
Result is scaled according to the defined scale.
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
	END_EQUATION( 0 );							// payback = 0

cur = V_EXT( extWorker, employer2 );			// pointer to employer

v[1] = VL( "_vintage", 1 );						// worker last vintage
if ( v[1] == 0.0 )								// new worker (no experience)?
	v[2] = 0.0;
else
{
	i = T0( v[1] );								// get current vintage coords.
	j = FIRM1( v[1] );
	v[2] = VS_O_COUNTRY( PARENT, A, i, j );		// vintage max. productivity
	v[3] = VS_2S_COUNTRY( PARENT, vintProd, i - 1, j - 1, sAvg );
												// average vintage skills
}

// wage gap ( w - wo ), zero for entrants
v[4] = VS( cur, "_ind_ee2" ) ? 0 : VL( "_w", 1 ) - VLS( cur, "_wo2", 1 );
v[5] = v[2] * ( VL( "_s", 1 ) - v[3] );			// prod. gap ( A( s - sAvg ) )

v[0] = V( "m" ) * v[5] - v[4];					// m A( s - sAvg ) - ( w - wo )

RESULT( v[0] * V( "laborScale" ) )				// scale the payback


/*---------------------------- Support equations -----------------------------*/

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


EQUATION( "_d_s" )
/*
Worker skills change rate (%)
*/

v[1] = VL( "_s", 1 );
v[2] = V( "mdw" );								// multiple to define limits

v[0] = ( v[1] != 0 ) ? V( "_s" ) / v[1] - 1 : 0;

v[0] = min( v[0], v[1] * v[2] );				// apply limit
v[0] = max( v[0], - v[1] * v[2] );

RESULT( v[0] )


EQUATION( "_Qp" )
/*
Potential production with current worker skills in current technology.
If not using any technology, assume public skills in top technology.
Result is scaled according to the defined scale.
*/

if ( V( "_employed" ) != 2 )					// unemployed or sector 1?
    END_EQUATION( 0 );							// no production

v[2] = V( "_vintage" );							// worker current vintage
v[3] = V( "flagLBU" );							// firm level learning-by-use

// select the right skills for the case
if ( v[2] > 0 )									// valid vintage?
{
	i = T0( v[2] ) - 1;							// vintage worker has experience
	j = FIRM1( v[2] ) - 1;

	if ( v[3] )									// if firm level learning is on
	{	
		cur = V_EXT( extWorker, employer2 );	// pointer to employer
		k = VS( cur, "ID2" ) - 1;				// employer ID
		v[1] = VS_3A_COUNTRY( PARENT, s2A2, i, j, k );	// employer skills
	}
	else
		v[1] = V( "_s" ); 						// worker skills
}
else
{												// no vintage assigned, use
	v[4] = V( "topVint2" );						// top productivity vintage
	i = T0( v[4] ) - 1;
	j = FIRM1( v[4] ) - 1;

	if ( v[3] )									// if firm level learning is on
		v[1] = VS_O_COUNTRY( PARENT, sp2A2, i + 1, j + 1 );// public skills
	else
		v[1] = VS_2S_COUNTRY( PARENT, vintProd, i, j, sp );
												// public skills (worker level)
}

// worker effective productivity
v[0] = v[1] * VS_O_COUNTRY( PARENT, A, i + 1, j + 1 );

RESULT( v[0] * V( "laborScale" ) )				// Qp = Aeff * scale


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


/*========================= FIRM2 OBJECT EQUATIONS ===========================*/

/*------------------------------ Key equations -------------------------------*/

EQUATION( "_d_Ld2e" )
/*
Expected incremental labor demand of firm in sector 2 for the period.
Consider current technology productivity and public skills for expansion
and current productivity for contractions.
May be different from the effective change in employed labor due to the 
detailed firing and hiring processes that consider individual skills of workers.
*/

V( "sAvg2" );									// make sure vintage table updt.

j = V( "_fornit" );								// current machine supplier
v[1] = VS_O_COUNTRY( PARENT, A, t, j );			// vintage max. productivity

if ( V( "flagLBU" ) )							// firm level learning-by-use?
	v[2] = VS_O_COUNTRY( PARENT, sp2A2, t, j ) * v[1];
else
	v[2] = VS_2S_COUNTRY( PARENT, vintProd, t - 1, j - 1, sp ) * v[1];	
												// expected prod. of new workers

v[3] = V( "_ind_ee2" ) ? v[2] : VL( "_A2e", 1 );// prod. of existing workers
v[4] = V( "_d_Qd2e" );							// incremental production

if ( v[4] > 0 || v[3] == 0 )					// growing or invalid prod?
	v[0] = v[4] / v[2];							// yes:use expected productivity
else
	v[0] = v[4] / v[3];							// no: use past productivity

// fire all but not more
v[0] = floor( max( v[0], V( "_ind_ee2" ) ? 0 : - VL( "_L2e", 1 ) ) );

RESULT( v[0] )


EQUATION( "_fires2e" )
/*
Apply the appropriate firing rule and count fires in sector 2 firms.
Firing is done using the information of the potential productivity of
each worker.
*/

// firing rule algorithm: fires workers according to the mode and capacity needs
#define MODE_RETIR 0							// fire retiring workers
#define MODE_ALL 1								// fire all workers
#define MODE_ADJ 2								// fire only for adjustment
#define MODE_PBACK 3							// fire negative paybacks
#define MODE_IPROT 4							// fire non protected workers
#define MODE_EXIT 5								// fire all when firm exiting

// support function declaration
double fire_workers( object *firm, int mode, double xsCap, double *redCap );

if ( V( "_ind_ee2" ) )							// firm just entered?
	v[0] = fire_workers( p, MODE_EXIT, 0, &v[2] );// fire all old workers
else
{
	v[0] = 0;									// workers to fire
	v[1] = max( VL( "_Qp2e", 1 ) - V( "_Qd2" ), 0 );// expected extra capacity

	// Check if would fire too many workers because of scaling (# of "modules")
	v[2] = V( "laborScale" ) * VL( "_A2e", 1 );	// prod.-adjusted module size
	v[1] /= v[2];		 						// # of modules to fire
	v[1] = floor( v[1] ) * v[2];				// rounded down capacity shrink
	
	switch ( ( int ) V( "flagFireRule" ) )
	{
		case 0:									// never fire (exc. retirement)
		case 1:									// never fire with sharing
			// always fire retiring guys
			v[0] = fire_workers( p, MODE_RETIR, 0, &v[2] );
			break;

		case 2:									// only fire if firm downsizing
			// production being reduced and extra capacity is expected?
			if ( V( "_d_Qd2e" ) < 0 && v[1] > 0 )// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
			break;

		case 3:									// only fire if firm at losses
			// production being reduced and extra capacity is expected?
			if ( VL( "_Pi2", 1 ) < 0 && v[1] > 0 )	// workers have to be fired?
				v[0] = fire_workers( p, MODE_ADJ, v[1], &v[2] );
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
	END_EQUATION( CURRENT );					// keep current offer
}
	
h = V( "_ind_ee2" );							// entrant in period flag

if ( V( "flagHeterWage" ) == 0 )				// centralized wage setting?
	v[0] = V( "w" );							// use K+S set wage
else
	if ( V( "flagUseReqWageInfo" ) == 0 )		// firms consider wage request?
	{											// no: set premium wage
		if ( h )								// if entrant
			v[0] = VL( "woAvg2", 1 );			// use market average as base
		else
			v[0] = CURRENT;
		
		switch ( ( int ) V( "flagWagePremium" ) )// define wage premium type
		{
			case 0:								// no premium
				break;
			
			case 1:								// indexed premium (WP1)
				v[1] = V( "psi1" );				// inflation adjust. parameter
				v[2] = V( "psi2" );				// general prod. adjust. param.
				v[3] = V( "psi3" );				// unemploym. adjust. parameter
				v[4] = V( "psi4" );				// firm prod. adjust. parameter
				v[11] = V( "psi5" );			// firm vacancy booster param.
				v[5] = V( "d_cpi" );			// inflation variation
				v[6] = V( "d_Am");				// general productivity variat.
				v[7] = VL( "d_Ue", 1 );			// unemployment variation
				// notional productivity variation (firm), consider entrants
				v[8] = h ? 0 : VL( "_d_A2", 1 );
				if ( V( "flagNegProdWage" ) == 1 )	// negative product. floor?
					v[8] = max( 0, v[8] );		// apply limit if enabled
				v[12] = VL( "_Lvacan2e", 1 );	// previous vacancy rate
				
				// make sure total productivity effect is bounded to 1
				if ( ( v[2] + v[4] ) > 1 )
					v[2] = max( 1 - v[4], 0 );	// adjust general prod. effect

				v[0] *= 1 + v[1] * v[5] + v[2] * v[6] + v[3] * v[7] + 
						v[4] * v[8] + v[11] * v[12];
				break;

			case 2:
				// introduce some noise it the firm reading of the average offers
				v[9] = VL( "woAvg2", 1 );
				v[9] = norm( v[9], V( "woErrSD" ) * v[9] );
				if ( v[0] != 0 )				// valid  offer last period?
					v[0] *= 1 + max( v[9] / v[0] - 1, 0 );
				else							// no: use market average
					v[0] = VL( "woAvg2", 1 );
				break;
		}
	}
	else										// yes: pick the cheapest workers
	{
		V( "applAvg" );							// ensure applications are done
		k = V( "laborScale" );					// labor scaling
		j = ceil( V( "_d_Ld2e" ) * ( 1 + V( "zeta" ) ) / k );
												// number of workers (scaled)
		// sort firm's candidate list in increasing wages order
		EXEC_EXT( extFirm2, candidates, sort, ascend );

		// search candidates set (increasing wage requests) for enough workers
		i = 0;									// workers counter
		CYCLE_EXT( it, extFirm2, candidates )	// run over all firm's workers
			if ( ++i >= j )
				break;							// stop when enough workers

		v[0] = it->attr;						// i-th worker wage
	}

// check if non-entrant firm is able to pay wage
if ( ! h )
{
	v[10] = VL( "_p2", 1 ) * VL( "_A2e", 1 ) / ( 1 + V( "muMin" ) );	
												// max wage for minimum markup
	if ( v[10] > 0 && v[0] > v[10] )			// over max?
		v[0] = v[10];
	else
		if ( v[10] <= 0 )						// max can't be calculated?
			v[0] = min( v[0], CURRENT );		// limit to current
}

// under unemployment benefit or minimum wage? Adjust if necessary
v[0] = max( v[0], max( V( "wUnemp" ), V( "wMinPolicy" ) ) );

// check for abnormal change
v[13] = V( "wcapx" );							// wage cap multiplier
if ( ! h && v[13] > 0 )
{
	v[14] = v[0] / CURRENT;						// calculate multiple
	v[15] = v[14] < 1 ? 1 / v[14] : v[14];
	if ( v[15] > v[13] )						// explosive change?
	{
		v[0] = v[14] < 1 ? CURRENT / v[13] : CURRENT * v[13];
		if ( ! fast  )
			plog( "\n Warning: too big wage offer! (capped)" );
	}
}

// save offer in global offers set
setElem offer = { .ID = ( int ) V( "ID2" ), .ptr = p, .attr = v[0] };
VS_OS_COUNTRY( PARENT, firms2wo, push_back, offer );

RESULT( v[0] )


/*---------------------------- Support equations -----------------------------*/

EQUATION( "_hires2e" )
/*
Effective number of workers hired in period for firm in sector 2.
Should never be called by LSD, as the variable is calculated in equation
for variable "hires2e" (aggregated hires) above, return -1 indicates error.
*/

RESULT( -1 )


EQUATION( "_quits2" )
/*
Number of workers quitting jobs (not fired) in period for firm in sector 2.
Should never be called by LSD, as the variable is calculated in equation
for variable "hires2e" (aggregated hires) above, return -1 indicates error.
*/

RESULT( -1 )


EQUATION( "_Lc2" )
/*
Final number of candidades for firm in sector 2 (absolute)
Result is scaled according to the defined scale
*/

V( "applAvg" );									// make sure applications done

RESULT( EXEC_EXT( extFirm2, candidates, size ) * V( "laborScale" ) )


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

V( "hires2e" );									// make sure hiring done

RESULT( EXEC_EXT( extFirm2, workers, size ) * V( "laborScale" ) )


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
v[2] = V( "zeta" );								// extra workers factor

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


EQUATION( "_wAvg2" )
/*
Average wage paid by firm in sector 2
*/

j = EXEC_EXT( extFirm2, workers, size );		// workers in firm

v[0] = 0;										// wage accumulator

if ( j == 0 ) 									// if no worker in firm
	v[0] = VL( "wAvg2", 1 );					// use sector average
else
{
	CYCLE_EXT( it, extFirm2, workers )			// run through all employees
		v[0] += VS( it->ptr, "_w" );			// adding wages
	v[0] /= j;
}

RESULT( v[0] )


EQUATION( "_d_Qd2e" )
/*
Desired production change (absolute) for a firm in sector 2, 
considering its previous potential as base
*/

v[1] = V( "_Qd2" );								// desired production

if ( V("_Q2") < 1 )								// is firm exiting ?
	v[0] = 0;
else
	if ( V( "_ind_ee2" ) == 1 )					// is firm entering?
		v[0] = v[1];							// start from zero
	else
		v[0] = v[1] - VL( "_Qp2e", 1 );			// estimate change

RESULT( v[0] )


EQUATION( "_Q2e" )
/*
Effective production for a firm in sector 2
*/

v[1] = V( "_Qd2" );								// desired production
v[2] = V( "_Qp2e" );							// potential production

if ( V("_Q2") < 1 )								// is firm exiting?
	v[0] = 0;
else
	if ( V( "_ind_ee2" ) == 1 )					// is firm entering?
		v[0] = v[1];							// start from zero
	else
		if ( v[1] > v[2] ) 
			v[0] = v[2];						// production labor constrained
		else
			v[0] = v[1];						// ok to produce desired quant.

RESULT( v[0] )


EQUATION( "_Qp2e" )
/*
Potential production with existing workers for a firm in sector 2
*/

v[0] = 0;										// accumulator

CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
	v[0] += VS( it->ptr, "_Qp" );				// add worker potential

RESULT( v[0] )


EQUATION( "_Qu2e" )
/*
Capacity (capital+labor) utilization for a firm in sector 2
*/

v[1] = V( "_Qp2e" );							// effective production

RESULT( v[1] == 0 ? 0 : V( "_Q2e" ) / v[1] )	// util = real / potential


EQUATION( "_A2e" )
/*
Labor potential productivity for firm in sector 2
*/

if ( t == 1 )									// handle initial condition
	END_EQUATION( V( "A0" ) );

v[1] = V( "_L2e" );								// effective number of workers
v[2] = V( "_Qp2e" );							// potential capacity

if ( v[1] == 0 || v[2] == 0 )					// invalid data?
	v[0] = CURRENT;								// keep current productivity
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
v[3] = V( "mdw" );								// multiple to define limits

v[0] = v[2] > 0 ? v[1] / v[2] - 1 : 0;			// handle initial periods

v[0] = min( v[0], v[1] * v[3] );				// apply limit
v[0] = max( v[0], - v[1] * v[3] );

RESULT( v[0] )


EQUATION( "_sAvg2" )
/*
Weighted average workers skills of a firm in sector 2
*/

if ( V( "flagLearnByUsing" ) == 0 )				// no learning by using
	END_EQUATION( 1.0 );						// skills = 1
	
v[0] = v[1] = 0;								// accumulators

CYCLE_EXT( it, extFirm2, workers )				// run over all firm's workers
{
	v[1] += v[2] = VS( it->ptr, "_Q" );			// worker current production
	v[0] += VS( it->ptr, "_s" ) * v[2] ;		// add worker potential
}

if ( v[0] == 0 || v[1] == 0 )					// no worker hired or no prod.?
{
	v[3] = VINTAGE( t, V( "_fornit" ) );		// current top vintage
	v[0] = VS_2S_COUNTRY( PARENT, vintProd, 
						  T0( v[3] ) - 1, FIRM1( v[3] ) - 1, sp );
}												// assume public skills
else
	v[0] /= v[1];								// weighthed average

RESULT( v[0] )


EQUATION( "_oldVint2" )
/*
Oldest vintage (time) in use by firm in period
This is the time of vintage launch
*/

k = V( "ID2" );										// firm ID
h = V( "N1" );										// number of suppliers

for ( i = V( "oldVint2" ); i <= t; ++i )			// run across periods
{
	int totMach = 0;								// machine counter in period
	for ( j = 1; j < h; ++j )						// run across suppliers
		totMach += VS_3A_COUNTRY( PARENT, g, i - 1, j - 1, k - 1 );
	// stop when old machines in operation are found
	if ( totMach > 0 )
		break;
}

RESULT( i )


/*======================== COUNTRY OBJECT EQUATIONS ==========================*/

/*------------------------------ Key equations -------------------------------*/

EQUATION( "regimeChange" )
/*
Produces a labor market regime change at the time step defined in TregChg
If TregChg is zero, there is no regime change
Changed parameters:
	flagSearchMode -> flagSearchModeChg
	flagUseReqWageInfo -> flagUseReqWageInfoChg
	flagFireRule -> flagFireRuleChg
	flagIndexWage -> flagIndexWageChg
	flagIndexMinWage -> flagIndexMinWageChg
	wu -> wuChg
	aliq -> aliqChg
	nQemp -> nQempChg
	Ts -> TsChg
*/

if ( t == ( int ) V( "TregChg" ) )				// in time, replace parameters
{
	WRITE( "flagSearchMode", V( "flagSearchModeChg" ) );
	WRITE( "flagUseReqWageInfo", V( "flagUseReqWageInfoChg" ) );
	WRITE( "flagFireRule", V( "flagFireRuleChg" ) );
	WRITE( "flagIndexWage", V( "flagIndexWageChg" ) );
	WRITE( "flagIndexMinWage", V( "flagIndexMinWageChg" ) );
	WRITE( "wu", V( "wuChg" ) );
	WRITE( "aliq", V( "aliqChg" ) );
	WRITE( "nQemp", V( "nQempChg" ) );
	WRITE( "Ts", V( "TsChg" ) );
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
Apply the appropriate firing rule and count fires in sector 1 firms.
Workers are fired according to their employment age (older workers first),
so retiring age is not controlled in sector 1.
*/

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

// check firing worker by worker in sector 1 pool, older workers fired first
for ( i = 0, it = workers->begin(); i < j && it != workers->end(); )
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

// support function: shuffling a list & leaving current jobs
void shuffle_list( set *list );
void quit_worker( object *worker );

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

if ( V( "flagSearchSect1" ) == 0 )				// prefer most skilled/expens.?
	// sort sector 1 candidate list in decreasing skills/wages order
	candidates->sort( descend );
else
	shuffle_list( candidates );					// shuffle sector candidate list

// hire the most skilled or expensive candidates until queue is exhausted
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
		candidate.attr = v[1];					// save initial wage in list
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

If firms move first: the firm with the highest offered wage picks all workers it
can from its queue, hired workers are removed from other queues, then second 
highest paying firm picks workers from its queue and so on until the lowest
paying firm tries to pick the remaining workers (if any) from its queue.

If workers move first: each firm hire as many workers they can (until its demand 
for labor), the order firms hire is draw each time period.

As result, the variable contains the total number of hires.
*/

// support functions: shuffling an objects array into a list & leaving jobs
void shuffle_array( object **ptr, int size, set *list );
void quit_worker( object *worker );

V( "hires1e" );									// make sure sector 1 is done

k = V( "laborScale" );							// labor scaling
int hStrat = V( "flagUseReqWageInfo" );			// hiring strategy
set *offers = & V_P_COUNTRY( firms2wo );		// wage offers list

if ( hStrat == 1 || V( "flagHeterWage" ) == 0 )	// workers presented req. wages
	// shuffle the firms list to force random pickup every time step
	shuffle_array( V_P_COUNTRY( firms2ptr ), V( "N2" ), offers );

// firms hire employees according to the strategy order
for ( i = 0, it = offers->begin(); it != offers->end(); ++it )
{
	cur = it->ptr;								// pointer to current firm
	
	if ( hStrat == 0 )							// workers submitted skills?
		// sort firm's candidate list in decreasing skills order
		EXECS_EXT( cur, extFirm2, candidates, sort, descend );
	else
		// sort firm's candidate list in increasing wages order
		EXECS_EXT( cur, extFirm2, candidates, sort, ascend );

	j = ceil( VS( cur, "_JO2" ) / k );			// firm's jobs open (scaled)
	v[1] = VS( cur, "_wo2" );					// current wage offer

	// hire the most skilled or cheaper candidates until queue is exhausted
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
			candidate.attr = v[1];				// save initial wage in list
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


EQUATION( "sAvg2" )
/*
Average skills for all technologies/vintages.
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
		vint[ i ][ j ].sAvgLag = vint[ i ][ j ].sAvg;
		vint[ i ][ j ].sAvg = 0.0;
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
	if ( v[3] != 0.0 )							// discard unemployed
	{
		i = T0( v[3] ) - 1;						// get last vintage coords.
		j = FIRM1( v[3] ) - 1;
		v[4] = VLS( cur, "_s", 1 ) * v[2];		// last skills (weighted)
		vint[ i ][ j ].sAvg += v[4];			// accumulate values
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
		vint[ i ][ j ].spLag = vint[ i ][ j ].sp;
		vint[ i ][ j ].sp = vint[ i ][ j ].spLag + 
								V( "sigma" ) * ( vint[ i ][ j ].sAvgLag -
												 vint[ i ][ j ].spLag );
		if ( vint[ i ][ j ].workers != 0 )
			vint[ i ][ j ].sAvg /= vint[ i ][ j ].workers;
		else
			vint[ i ][ j ].sAvg = vint[ i ][ j ].sp;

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

offers->sort( descend );						// sort according to value

it = offers->end();								// end of list (no firm)
--it;											// pointer to last firm
WRITE( "woMin2", it->attr );					// update min here (timing)

it = offers->begin();							// pointer to first firm

RESULT( it->attr )								// best offer value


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


EQUATION( "oldVint2" )
/*
Oldest vintage (time) in use by any firm in sector 2 in period
This is the time of vintage launch
It is calculated when variable sAvg2 is computed
*/

V( "sAvg2" );									// force updating

RESULT( CURRENT )								// never change value here


/*==================== BRIDGE FROM K+S TO LSD EQUATIONS ======================*/

#include "investment_lsd_bridge.h"				// update LSD variables with K+S


/*================= BACK BRIDGE FROM LSD EQUATIONS TO K+S  ===================*/

EQUATION( "feedLaborMkt" )
/*
Feed labor market results back into main K+S country object
*/

if ( V( "flagFeedLaborMkt" ) == 1 )				// feed back flag
{
	// first make sure labor market is closed for the period
	WRITE_COUNTRY( hires1tot, V( "hires1e" ) );	// hires in sector 1
	WRITE_COUNTRY( hires2tot, V( "hires2e" ) );	// hires in sector 2
	WRITE_COUNTRY( fires1tot, V( "fires1e" ) );	// fires in sector 1
	WRITE_COUNTRY( fires2tot, V( "fires2e" ) );	// fires in sector 2

	v[1] = V( "LD1tot" ) + V( "LD1rdtot" );		// total workers in sector 1
	v[2] = V( "L2e" );
	
	WRITE_COUNTRY( LS, V( "Le" ) );				// total labor supply
	WRITE_COUNTRY( LD, v[1] + v[2] );			// total labor demand
	WRITE_COUNTRY( LD2, v[1] + v[2] - V( "LD1rdtot" ) );	// demand except R&D
	WRITE_COUNTRY( LD2tot, v[2] );				// labor demand in sector 2
	WRITE_COUNTRY( LD2dtot, V( "Ld2e" ) );		// desired labor demand sector 2
	WRITE_COUNTRY( Lentry1, V( "Lentry1e" ) );	// labor entry rate in sector 1
	WRITE_COUNTRY( Lentry2, V( "Lentry2e" ) );	// labor entry rate in sector 2
	WRITE_COUNTRY( Lexit1, V( "Lexit1e" ) );	// labor exit rate in sector 1
	WRITE_COUNTRY( Lexit2, V( "Lexit2e" ) );	// labor exit rate in sector 2
	WRITE_COUNTRY( Lvacan1, V( "Lvacan1e" ) );	// labor vacan rate in sector 1
	WRITE_COUNTRY( Lvacan2, V( "Lvacan2e" ) );	// labor vacan rate in sector 2
	WRITE_COUNTRY( tenure, V( "TeAvg" ) );		// average tenure in job
	WRITE_COUNTRY( Ushort, V( "Us" ) );			// Short term (1 per.) unempl.
	WRITE_COUNTRY( wSD, V( "wLogSDEmp" ) );		// Std. Dev. of log wages empl.
	WRITE_O_COUNTRY( w, V( "wAvgEmp" ), 1 );	// average wage for employed

	v[2] = V( "wAvg1");							// average wage in sector 1

	// inject firm level data
	CYCLE( cur, "Firm1" )						// sector 1 firms
	{
		i = VS( cur, "ID1" );					// firm ID
		WRITE_O_COUNTRY( w1, v[2], i );
	}

	CYCLE( cur, "Firm2" )						// sector 2 firms
	{
		j = VS( cur, "ID2" );					// firm ID
		WRITE_O_COUNTRY( A2p, VS( cur, "_A2e" ), j );	// avg. firm prod.
		WRITE_O_COUNTRY( Q2, VS( cur, "_Q2e" ), 1, j ); // firm eff. prod.
		WRITE_O_COUNTRY( Ld2, VS( cur, "_L2e" ), 1, j );// firm eff. labor
		WRITE_O_COUNTRY( s2, VS( cur, "_sAvg2" ), j );	// avg. firm skills
		WRITE_O_COUNTRY( w2, VS( cur, "_wAvg2" ), j ); 	// firm avg. wage
	}
}

RESULT( V( "flagFeedLaborMkt" ) )


/******************************************************************************

	START AND END OF SIMULATION AND SUPPORT FUNCTIONS
	-------------------------------------------------

	Initialize and update variables and special data structures.
	Release of all dynamically allocated memory.
	Execute the firing rule.

 ******************************************************************************/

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


/*============== LABOR MARKET ADDITIONAL INITIALIZATION TASKS ================*/

EQUATION( "initLaborMkt" )
/*
Extend the firm (sector 2) and worker objects in this object to allow for 
the more sophisticated labor market (it is run only once).
*/

if ( ! fast && V( "flagFeedLaborMkt" ) == 0 )
	plog( "\n Warning: labor market feedback into K+S turned off!" );

// round some labor market parameters to integer values
WRITE( "nQemp", round( V( "nQemp" ) ) );
WRITE( "nQunemp", round( V( "nQunemp" ) ) );
WRITE( "Tr", round( V( "Tr" ) ) );
WRITE( "Ts", round( V( "Ts" ) ) );

// count objects for workers
i = 0;
CYCLE( cur, "Worker" )
	++i;

WRITE( "laborScale", 1.0 );						// assume no scaling needed

v[0] = V( "LS0" );
if ( v[0] == 0 )								// setting from existing objects
	WRITE( "LS0", i );
else
	if ( v[0] != i )							// is scaling needed?
	{
		if ( ! fast )
			plog( "\n Warning: Labor being scaled!");
		if( ( int ) v[0] % i != 0 ) 			// scale has to be integer
		{
			if ( ! fast )
				plog( " (LS0 adjusted downwards)" );
			WRITE( "LS0", v[0] - ( int ) v[0] % i );
		}
		WRITE( "laborScale", V( "LS0" ) / i );	// set scaling
	}

// give unique sequential number to worker objects, synchronize initial values
// and allocate memory for additional worker attributes (queues)
v[0] = 1;
v[1] = V( "w0" );								// initial wage
v[2] = v[1] * V( "wu" );						// unemployed wage (benefit)
v[3] = V( "Tc" );								// contract term
CYCLE( cur, "Worker" )
{
	WRITES( cur, "ID", v[0]++ );
	WRITELS( cur, "_w", v[1], -1 );				// set wage t = 0
	WRITELS( cur, "_w", v[1], -2 );				// set wage t = -1
	WRITELS( cur, "_w", v[1], -3 );				// set wage t = -2
	WRITELS( cur, "_w", v[1], -4 );				// set wage t = -3
	WRITELS( cur, "_s", 1, -1 );				// set skills at t = 0
	WRITES( cur, "_wR", v[2] );					// set reservation wage
	WRITES( cur, "_Tc", v[3] );					// set work contract term
	ADDS_EXT( cur, extWorker );					// add extended data
}

// synchronize lagged aggregated variables initial values
WRITEL( "wAvgEmp", v[1], -1 );					// set initial wages
WRITEL( "wAvg2", v[1], -1 );
WRITEL( "woAvg2", v[1], -1 );

// allocate memory for additional firm attributes (queues)
// and synchronize initial values
CYCLE( cur, "Firm2" )
{
	WRITELS( cur, "_A2e", 0, -1 );				// set eff. firm prod.,
	WRITELS( cur, "_L2e", 0, -1 );				// firm eff. labor,
	WRITELS( cur, "_Lvacan2e", 0, -1 );			// firm eff. vacancy,
	WRITELS( cur, "_Q2e", 0, -1 );				// firm eff. prod.,
	WRITELS( cur, "_Qp2e", 0, -1 );				// firm eff. prod.,
	WRITES( cur, "_sAvg2", v[1] );				// average skills,
	WRITES( cur, "_wAvg2", v[1] );				// average wage,
	WRITELS( cur, "_wo2", v[1], -1 );			// and last offered wage
	WRITELS( cur, "_p2", ( 1 + V( "mi2" ) ) * v[1] / V( "A0" ), -1 );// price
	ADDS_EXT( cur, extFirm2 );					// allocate extended data
}

// initialize the table of vintages productivities and skills
if ( V( "flagLearnByUsing" ) == 0 )				// no learning by using
	v[4] = 1;									// start with maximum skills
else
	v[4] = V( "sigmaA2" );

k = V( "N1" );
for ( i = 0; i < max_step; ++i )
	for ( j = 0; j < k; ++j )
	{
		WRITE_2S_COUNTRY( vintProd, i, j, sp, v[4] );
		WRITE_2S_COUNTRY( vintProd, i, j, sAvg, v[4] );
	}

// clear sector 1 worker pool and candidates queue
V_OS_COUNTRY( firms1workers, clear );
V_OS_COUNTRY( firms1candidates, clear );
	
// update the firm ID to pointer map table
V( "updFirms2ptr" );

PARAMETER;										// execute only once

RESULT( 1 )


MODELEND


/*=========================== GARBAGE COLLECTION =============================*/

void close_sim( void )
{
	object *cur, *cur1;
	
	CYCLES( root, cur, "Country" )				// scan all country objects
	{
		CYCLES( cur, cur1, "Firm2" )			// free Firm2 extensions
			DELETES_EXT( cur1, extFirm2 );

		CYCLES( cur, cur1, "Worker" )			// free Worker extensions
			DELETES_EXT( cur1, extWorker );

		DELETE_COUNTRY( cur );					// reclaim allocated memory
	}
}


// support function for equation "_fires2e"
double fire_workers( object *firm, int mode, double xsCap, double *redCap )
{
	// attribute paybacks and order workers set if required
	if ( mode == MODE_ADJ || mode == MODE_PBACK )
	{
		CYCLES_EXT( firm, it, extFirm2, workers )	// run over all workers
			it->attr = VLS( it->ptr, "_pBack", 1 );	// and save payback to list

		EXECS_EXT( firm, extFirm2, workers, sort, ascend );
	}

	int i = 0, j = 0;							// fired/quit workers counter
	int k = VS( root, "laborScale" );			// labor scaling
	*redCap = 0;								// reduced capacity accumulator
	xsCap *= 1 - VS( root, "zeta" );			// create slack (extra workers)
	int Tp = VS( root, "Tp" );					// time for protected workers
	int Tr = VS( root, "Tr" );					// retiring age
	double unBenef = VS( root, "wUnemp" );		// unemployment benefit in t
	
	// check firing worker by worker
	for ( it = ( reinterpret_cast< extFirm2 * >( firm->hook ) ) -> workers.begin();
		  it != ( reinterpret_cast< extFirm2 * >( firm->hook ) ) -> workers.end(); )
	{
		bool fire = false;
		object *worker = it->ptr;
		it1 = it++;								// save current, points next
		int Te = VLS( worker, "_Te", 1 ) + 1;

		// wage under unemployment benefit? Worker quits
		if ( VS( worker, "_w" ) < unBenef )
		{
			fire = true;
			++j; 								// one more quit
			INCRS( firm, "_quits2", k );		// account quitting
		}
			
		
		// contract not finished and firm not exiting market?
		if ( Te < VS( worker, "_Tc" ) && mode != MODE_EXIT )
			continue;							// go to next worker

		// check retirement
		if ( Tr > 0 && Te >= Tr )				// retiring?
			fire = true;						// yes: mark for firing
			
		switch ( mode )							// handle different modes
		{
			case MODE_ALL:						// fire all workers
			case MODE_EXIT:						// firm exiting market
				fire = true;					// simply fire
				break;

			case MODE_IPROT:					// fire only unprotected
				if ( *redCap < xsCap )			// not enough fires?
					if ( Te <= Tp )				// is worker yet unprotected
						fire = true;
				break;

			case MODE_PBACK:					// fire negative paybacks
				// negative payback (attrib.) or required labor reduction
				if ( it->attr < 0 )
					fire = true;
				// no 'break' here, even if payback is positive, fire if excess
			case MODE_ADJ:						// fire only for adjustment
				if ( *redCap < xsCap )			// not enough fires?
					fire = true;
				break;

			default:							// all other cases: do nothing
				break;
		}

		if ( fire )								// if marked, process firing
		{
			WRITES( worker, "_employed", 0 );	// register fire
			*redCap += VLS( worker, "_Qp", 1 );	// potential fired capacity
			EXECS_EXT( firm, extFirm2, workers, erase, it1 );
			++i;								// scaled equivalent fires
		}
	}
	return ( i - j ) * k;
}


// support function for equation "hires1e"
void shuffle_list( set *list )
{
	if ( list->size() == 0 )					// prevent empty lists
		return;
	// make a copy of the workers list into a vector 
	vector< setElem > temp( list->size() );
	copy( list->begin(), list->end(), temp.begin() );
	// shuffle firms to choose hiring order
	random_shuffle( temp.begin(), temp.end() );
	// and copy it back to a list
	copy( temp.begin(), temp.end(), list->begin() );
}


// support function for equation "hires2e"
void shuffle_array( object **array, int size, set *list )
{
	if ( size == 0 )							// prevent empty arrays
		return;
	// make a copy of the firms pointer array 
	object **temp = new object *[ size ];
	object **tempOrig = temp;					// save original pointer
	copy( array, array + size, temp );
	// shuffle firms to choose hiring order
	random_shuffle( temp, temp + size );
	// and copy it back to a list
	list->clear();								// clear existing list
	for ( int i = 0; i < size; ++i )			// and copy random list
	{
		setElem item = { .ID = 0, .ptr = temp[ i ], .attr = 0 };
		list->push_back( item );
	}
	delete [] tempOrig;							// free temp copy
}


// support function for equation "hires1e" and "hires2e"
void quit_worker( object *worker )
{
	set::iterator it;
	object *cur;
	set *workers = & VS_P_COUNTRY( worker->up, firms1workers );	
												// pointer to worker pool
	
	int k = VS( root, "laborScale" );			// labor scaling
	
	if ( VS( worker, "_employed" ) == 1 )		// sector 1?
	{
		// get pointer in existing workers pool
		it = find_elem( workers, ( int ) VS( worker, "ID" ) );
		// remove from sector 1 workers pool, if found
		if ( it != workers->end( ) )
		{
			INCRS( worker->up, "quits1", k );
			workers->erase( it );
		}
	}
	else										// no: assume sector 2
	{
		// get pointer to current employer
		object *firm = VS_EXT( worker, extWorker, employer2 );
		// get pointer in current employer workers list
		it = find_elem( &( PS_EXT( firm, extFirm2 )->workers ), 
						( int ) VS( worker, "ID" ) );
		// remove from previous employer's workers list, if found
		if ( it != EXECS_EXT( firm, extFirm2, workers, end ) )
		{
			cur = VS_EXT( worker, extWorker, employer2 );
			INCRS( cur, "_quits2", k );
			EXECS_EXT( firm, extFirm2, workers, erase, it );
		}
	}
}
