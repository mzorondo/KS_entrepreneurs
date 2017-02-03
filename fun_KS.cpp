/******************************************************************************

	MAIN K+S LSD MODEL
	------------------
	
	VERSION: 3.0 - Product differentiation

	This is the topmost code file for the K+S coded in LSD. 
	All remaining code files are loaded below.
 
 ******************************************************************************/

// disable/enable full logging (FASTMODE=true/false)
#define FASTMODE false								


/*======================== ADDITIONAL CODE TO INCLUDE ========================*/

// C++ additional standard libraries
#include <algorithm>							// sort library
#include <vector>								// vector container library

// workaround for gcc bug in older versions in Linux
// #define STLBUG

// LSD and K+S macros and objects definition and support code
#include "fun_head.h"							// LSD definitions
#include "JEDC2010/KS_country.h"				// K+S class definitions
#include "fun_KS_support.h"						// K+S support C++ functions

using namespace std;							// libraries name space default

// define global variables to use in equations
set::iterator it, it1;							// iterators to list sets


/*============================== LSD EQUATIONS ===============================*/

MODELBEGIN

//DEBUG_AT( 1 )									// enable debug mode (SLOW!!!)

// The equation files below contains all LSD equations, organized by the 
// container object. Objects with larger number of copies should be listed 
// first to speed-up execution time.

#include "fun_KS_worker.h"						// Worker objects equations
#include "fun_KS_firm2.h"						// Firm2 objects equations
#include "fun_KS_firm1.h"						// Firm1 objects equations
#include "fun_KS_labor.h"						// LaborMkt object equations
#include "fun_KS_consumer.h"					// ConsumerMkt object equations
#include "fun_KS_capital.h"						// CapitalMkt object equations
#include "fun_KS_country.h"						// Country object equations
#include "fun_KS_stats.h"						// statistics only equations
#include "JEDC2010/KS_lsd_bridge.h"				// sync LSD variables with K+S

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
