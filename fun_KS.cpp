/******************************************************************************

	MAIN K+S LSD MODEL
	------------------
	
	VERSION: 3.0 - Product differentiation

	This is the topmost code file for the K+S coded in LSD. 
	All remaining code files are loaded below.
 
 ******************************************************************************/

// disable/enable full logging (FAST=true/false)
#define FAST false								

/*======================== ADDITIONAL CODE TO INCLUDE ========================*/

// C++ additional standard libraries
#include <algorithm>							// sort library
#include <vector>								// vector container library

// workaround for gcc bug in older versions in Linux
// #define STLBUG

// LSD and K+S macros and objects definition
#include "fun_head.h"							// LSD definitions
#include "JEDC2010/KS_country.h"				// K+S definitions
#include "fun_KS_support.h"						// K+S support functions

using namespace std;							// libraries name space default

// define global list iterators
set::iterator it, it1;							// iterators to list sets


MODELBEGIN

//DEBUG_AT( 1 )									// enable debug mode (SLOW!!!)

/*========================= WORKER OBJECT EQUATIONS ==========================*/

#include "fun_KS_worker.h"

/*========================= FIRM2 OBJECT EQUATIONS ===========================*/

#include "fun_KS_firm2.h"

/*======================== COUNTRY OBJECT EQUATIONS ==========================*/

#include "fun_KS_country.h"

/*==================== BRIDGE FROM K+S TO LSD EQUATIONS ======================*/

#include "JEDC2010/KS_lsd_bridge.h"				// update LSD variables with K+S

/*======================= STATISTICS ONLY EQUATIONS ==========================*/

#include "fun_KS_stats.h"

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

	v[1] = V( "L1e" ) + V( "L2e" );				// total workers
	v[2] = V( "LD1dtot" ) + V( "LD1rdtot" );	// labor demand in sector 1
	
	WRITE_COUNTRY( LS, V( "Le" ) );				// total labor supply
	WRITE_COUNTRY( LD, v[1] );					// total labor demand
	WRITE_COUNTRY( LDprod, v[1] - V( "LD1rdtot" ) );// demand except R&D
	WRITE_COUNTRY( LD1tot, V( "L1e" ) );		// labor demand in sector 1
	WRITE_COUNTRY( LD2tot, V( "L2e" ) );		// labor demand in sector 2
	WRITE_COUNTRY( LD1dtot, v[2] );				// desired labor demand sector 2
	WRITE_COUNTRY( LD2dtot, V( "Ld2e" ) );		// desired labor demand sector 2
	WRITE_COUNTRY( Lentry1, V( "Lentry1e" ) );	// labor entry rate in sector 1
	WRITE_COUNTRY( Lentry2, V( "Lentry2e" ) );	// labor entry rate in sector 2
	WRITE_COUNTRY( Lexit1, V( "Lexit1e" ) );	// labor exit rate in sector 1
	WRITE_COUNTRY( Lexit2, V( "Lexit2e" ) );	// labor exit rate in sector 2
	WRITE_COUNTRY( Lvacan1, V( "Lvacan1e" ) );	// labor vacan. rate in sector 1
	WRITE_COUNTRY( Lvacan2, V( "Lvacan2e" ) );	// labor vacan. rate in sector 2
	WRITE_COUNTRY( tenure, V( "TeAvg" ) );		// average tenure in job
	WRITE_COUNTRY( Ushort, V( "Us" ) );			// Short term (1 per.) unempl.
	WRITE_COUNTRY( wSD, V( "wLogSDEmp" ) );		// Std. Dev. of log wages empl.
	WRITE_O_COUNTRY( w, V( "wAvgEmp" ), 1 );	// average wage for employed
	WRITE_O_COUNTRY( Em2, V( "Eavg2" ), 1 );	// average competitiveness

	v[3] = V( "wAvg1" );						// average wage in sector 1

	// inject firm level data
	CYCLE( cur, "Firm1" )						// sector 1 firms
	{
		i = VS( cur, "ID1" );					// firm ID
		WRITE_O_COUNTRY( w1, v[3], i );
	}

	V( "fAvg2" );								// make sure m.s. are rescaled
	
	CYCLE( cur, "Firm2" )						// sector 2 firms
	{
		j = VS( cur, "ID2" );					// firm ID
		WRITE_O_COUNTRY( A2p, VS( cur, "_A2e" ), j );	// avg. firm prod.
		WRITE_O_COUNTRY( E2, VS( cur, "_E2e" ), 1, j );	// firm competitiveness
		WRITE_O_COUNTRY( Ld2, VS( cur, "_L2e" ), 1, j );// firm eff. labor
		WRITE_O_COUNTRY( Q2, VS( cur, "_Q2e" ), 1, j ); // firm eff. prod.
		WRITE_O_COUNTRY( f2, VS( cur, "_f2e" ), 1, j );	// firm market share
		WRITE_O_COUNTRY( s2, VS( cur, "_sAvg2" ), j );	// avg. firm skills
		WRITE_O_COUNTRY( w2, VS( cur, "_wAvg2" ), j ); 	// firm avg. wage
	}
	
	V( "f2rescale" );							// rescale all m.s. legacy lags
}

RESULT( V( "flagFeedLaborMkt" ) )


/******************************************************************************

	START AND END OF SIMULATION & SUPPORT FUNCTIONS
	-----------------------------------------------

	Initialize and update variables and special data structures.
	Release of all dynamically allocated memory.
	Other pure C support functions used in equations.

 ******************************************************************************/

/*============== LABOR MARKET ADDITIONAL INITIALIZATION TASKS ================*/

EQUATION( "initLaborMkt" )
/*
Extend the firm (sector 2) and worker objects in this object to allow for 
the more sophisticated labor market (it is run only once).
*/

if ( V( "flagFeedLaborMkt" ) == 0 )
	LOG( "\n Warning: labor market feedback into K+S turned off!" );

// round some labor market parameters to integer values
WRITE( "nQemp", round( V( "nQemp" ) ) );
WRITE( "nQempChg", round( V( "nQempChg" ) ) );
WRITE( "nQunemp", round( V( "nQunemp" ) ) );
WRITE( "Tr", round( V( "Tr" ) ) );
WRITE( "Ts", round( V( "Ts" ) ) );

// fix invalid parameters for labor market K+S
if ( V( "flagENTRY" ) < 2 )
{
	WRITE( "flagENTRY", V( "flagENTRY" ) + 2 );
	LOG( "\n Invalid flagENTRY value, changing to %d", ( int ) V( "flagENTRY" ) );
}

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
		LOG( "\n Warning: Labor being scaled!");
		if( ( int ) v[0] % i != 0 ) 			// scale has to be integer
		{
			LOG( " (LS0 adjusted downwards)" );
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

switch ( ( int ) V( "flagWorkerLBU" ) )			// worker-level learning mode
{
	case 0:										// no learning
		v[4] = v[5] = 1;						// full skills
		v[6] = 0;								// no learning rate
		break;
	case 1:										// vintage learning by using
		v[4] = V( "sigmaA2" );					// public vintage skills
		v[5] = 1;								// full tenure skills
		v[6] = 0;								// no learning rate
		break;
	case 2:										// tenure learning by doing
		v[4] = 1;								// full vintage skills
		v[5] = V( "sigmaT0" );					// initial tenure skills
		v[6] = V( "delta" );					// learning rate
		break;
	case 3:										// vintage & tenure learning
		v[4] = V( "sigmaA2" );					// public vintage skills
		v[5] = V( "sigmaT0" );					// initial tenure skills
		v[6] = V( "delta" );					// learning rate
		break;
}

// average and maximum tenure skills
v[7] = v[5] * pow( 1 + v[6], V( "Tr" ) / 2 );
v[8] = v[5] * pow( 1 + v[6], V( "Tr" ) );

CYCLE( cur, "Worker" )
{
	
	v[9] = rnd_integer( 1, V( "Tr" ) - 1 );		// worker age in [1, Tr-1]
	v[10] = v[5] * pow( 1 + v[6], v[9] );		// worker maximum tenure skills
	
	WRITES( cur, "ID", v[0]++ );
	WRITES( cur, "_age", v[9] );
	WRITELS( cur, "_w", v[1], -1 );				// set wage t = 0
	WRITELS( cur, "_w", v[1], -2 );				// set wage t = -1
	WRITELS( cur, "_w", v[1], -3 );				// set wage t = -2
	WRITELS( cur, "_w", v[1], -4 );				// set wage t = -3
	WRITES( cur, "_wR", v[2] );					// set reservation wage
	WRITES( cur, "_Tc", v[3] );					// set work contract term
	WRITELS( cur, "_sV", v[4], -1 );			// set vintage skills at t = 0
	WRITELS( cur, "_sT", v[10], -1 );			// set tenure skills at t = 0
	WRITELS( cur, "_s", ( v[4] + v[10] / v[8] ) / 2, -1 );// set compound skills
	ADDS_EXT( cur, extWorker );					// add extended data
}

// synchronize lagged aggregated variables initial values
WRITEL( "wAvgEmp", v[1], -1 );					// set initial wages
WRITEL( "wAvg2", v[1], -1 );
WRITEL( "woAvg2", v[1], -1 );
WRITEL( "sTavg", v[9], -1 );					// initial tenure skills
WRITEL( "sTmin", 1, -1 );
WRITEL( "sTmin1", 1, -1 );
WRITEL( "sAvg", ( v[4] + v[7] / v[8] ) / 2, -1 );// initial compound skills
WRITEL( "sAvg1", ( v[4] + v[7] / v[8] ) / 2, -1 );
WRITEL( "Eavg2", 0, -1 );						// initial average compet.

// allocate memory for additional firm attributes (queues)
// and synchronize initial values, conform the firm type (pre or post change)
i = 0;											// firm counter
j = V( "N2" );									// all firms number
WRITE( "f2critChg", 0 );						// critical threshold not met
if ( ( int ) V( "TregChg" ) == 0 )				// only if change at t=0
{
	j *= 1 - V( "sCritChg" );					// number of old type firms
	WRITE( "f2critChg", 1 );					// flag critical threshold met
}

CYCLE( cur, "Firm2" )
{
	WRITELS( cur, "_A2e", 0, -1 );				// set eff. firm prod.,
	WRITELS( cur, "_L2e", 0, -1 );				// firm eff. labor,
	WRITELS( cur, "_Lvacan2e", 0, -1 );			// firm eff. vacancy,
	WRITELS( cur, "_Q2e", 0, -1 );				// firm eff. prod.,
	WRITELS( cur, "_Qp2e", 0, -1 );				// firm eff. prod.,
	WRITELS( cur, "_sAvg2", ( v[4] + v[7] / v[8] ) / 2, -1 );// avg. comp. sk.,
	WRITELS( cur, "_sTmin2", 1, -1 );			// minimum tenure skills,
	WRITES( cur, "_sVavg2", v[4] );				// average vintage skills,
	WRITES( cur, "_wAvg2", v[1] );				// average wage,
	WRITELS( cur, "_wo2", v[1], -1 );			// and last offered wage
	WRITELS( cur, "_p2", ( 1 + V( "mi2" ) ) * v[1] / V( "A0" ), -1 );// price
	ADDS_EXT( cur, extFirm2 );					// allocate extended data
	
	if ( ++i <= j )
		WRITES( cur, "_postChg2", 0 );			// pre change type firm
	else
		WRITES( cur, "_postChg2", 1 );			// post change type firm
}

// initialize the table of vintages productivities and skills
h = V( "flagWorkerLBU" );						// learning mode
if ( h == 0 || h == 2 )							// no learning by using
	v[4] = 1;									// start with maximum skills
else
	v[4] = V( "sigmaA2" );

k = V( "N1" );
for ( i = 0; i < max_step; ++i )
	for ( j = 0; j < k; ++j )
	{
		WRITE_2S_COUNTRY( vintProd, i, j, sVp, v[4] );
		WRITE_2S_COUNTRY( vintProd, i, j, sVavg, v[4] );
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
