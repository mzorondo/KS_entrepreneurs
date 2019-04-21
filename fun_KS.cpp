/******************************************************************************

	MAIN K+S LSD MODEL (including labor and finance extensions)
	------------------
	
	VERSION: 5.1 - Full LSD version

	This is the topmost code file for the K+S coded in LSD. 
	It contains only the scheduling equations 'runCountry' and 'timeStep',
	and the main initialization equation 'init'.
	All remaining equations are loaded from '.h' include files.
 
 ******************************************************************************/

// disable/enable full logging (FASTMODE=0/1/2)
#define FASTMODE 0

// do not initialize LSD pointers
//#define NOT_INIT_POINTERS


/*======================== ADDITIONAL CODE TO INCLUDE ========================*/

// LSD and K+S macros and objects definition and support code
#include <fun_head_fast.h>						// LSD definitions
#include "fun_KS_class.h"						// K+S class/macro definitions
#include "fun_KS_support.h"						// K+S support C++ functions

// define variables to use in equations
#undef EQ_USER_VARS
#define EQ_USER_VARS dblVecT::iterator itd, itd1; \
					 objVecT::iterator ito, ito1; \
					 setT::iterator its, its1; 	// general purpose iterators

/*============================ GENERAL EQUATIONS =============================*/

MODELBEGIN

// The equation files below contains all LSD equations, organized by the
// container object.

#include "fun_KS_country.h"						// Country object equations
#include "fun_KS_financial.h"					// FinancialMkt object equations
#include "fun_KS_bank.h"						// Bank objects equations
#include "fun_KS_capital.h"						// CapitalMkt object equations
#include "fun_KS_firm1.h"						// Firm1 objects equations
#include "fun_KS_consumer.h"					// ConsumerMkt object equations
#include "fun_KS_firm2.h"						// Firm2 objects equations
#include "fun_KS_labor.h"						// LaborMkt object equations
#include "fun_KS_worker.h"						// Worker objects equations
#include "fun_KS_stats.h"						// statistics only equations
#include "fun_KS_test.h"						// test only equations


/*========================= INITIALIZATION EQUATIONS =========================*/

EQUATION( "init" )
/*
Initialize the model, setting up K+S objects for each "Country" object.
Also configures LSD main flags.
*/

PARAMETER;										// execute only once

USE_NAN;										// allow "Not a Number" values
DEFAULT_RESULT( NAN );							// default equation result
USE_ZERO_INSTANCE;								// allow zero-instance objects

if ( cur_sim == 1 )								// first run only
{
#ifdef FASTMODE
	if ( FASTMODE == 1 )						// set user selected log mode
		FAST;
	else
		if ( FASTMODE == 2 )
			FAST_FULL;
		else
			OBSERVE;
#else
	FAST;										// or disable verbose logging
#endif
}

CYCLES( root, cur, "Country" )					// scan all country objects
	VS( cur, "initCountry" );					// initialize country

RESULT( 1 )


/*===================== SCHEDULING EQUATIONS (TIME LINE) =====================*/

EQUATION( "runCountry" )
/*
Execute the current time-step for all existing countries
*/

CYCLE( cur, "Country" )
	VS( cur, "timeStep" );

RESULT( t )


EQUATION( "timeStep" )
/*
Execute one time-step of one country in the K+S model
Ensure the high-level scheduling of the model equation by forcing the 
computation of key variables in the correct order
In principle, the sequence defined here is embedded in the equations, so
this equation is likely unnecessary
*/

// sector 2 firms define market expectations, define new capital desired, and 
// incorporate new and scrap old machines

v[1] = VS( CONSMKTL0, "D2e" );					// expected demand for goods
v[2] = VS( CONSMKTL0, "Kavb" );					// available capital to produce

// sector 1 firms do R&D, set prices and send machine brochures, and sector 2  
// firms choose suppliers

v[3] = VS( CAPMKTL0, "D1" );					// total demand for new machines

// define expected demand, desired and planned production and capital, labor 
// demand, investment and credit required for sector 2 firms

v[4] = VS( CONSMKTL0, "SIr" );					// planned investment sector 2

// sector 1 define machine production, total unbounded labor demand and
// required credit


v[5] = VS( CAPMKTL0, "Q1" );					// planned production sector 1

// adjust labor demand, investment and production in all sectors according to 
// the effective labor available to firms

v[6] = VS( LABMKTL0, "L" );						// employed labor force

// adjust investment, capital and number of employed machines in sector 2 
// according to the finance and labor available and update productivity and 
// cost structures

v[7] = VS( CAPMKTL0, "Q1e" );					// effective production sector 1
v[8] = VS( CONSMKTL0, "Q2e" );					// effective production sector 2

// sector 2 set prices, consumers choose suppliers and existing demand is
// matched to available supply of goods, producing inventories or forced savings

v[9] = VS( CONSMKTL0, "D2" );					// fulfilled demand in sector 2

// firms determine profits, cash flows, taxes and net wealths, using credit
// if possible and required

v[10] = VS( CAPMKTL0, "Tax1" );					// tax paid by sector 1
v[11] = VS( CONSMKTL0, "Tax2" );				// tax paid by sector 2

// government collects taxes and decide about expenditure, public deficit or
// superavit form and its financed by public debt

v[12] = V( "Def" );								// public deficit

// macro variables are computed by simple aggregation of micro-level data

v[13] = V( "GDP" );								// gross domestic product
v[14] = VS( LABMKTL0, "Ue" );					// effective unemployment

// entry and exit happens in both sectors, entries are not related to exits,
// and banks adjust credit scores of firms and define the credit pecking order

v[15] = V( "entryExit" );						// net entry of firms

// banks compute bad debt, profits, credit available and

v[16] = VS( FINMKTL0, "PiB" );					// profits of banking sector

// central bank updates prime rate and the interest rate structure is adjusted
// accordingly

v[18] = VS( FINMKTL0, "rDeb" );					// interest rate on debt

RESULT( t )


MODELEND


/*=========================== GARBAGE COLLECTION =============================*/

void close_sim( void )
{
	object *cur, *cur1;
	CYCLES( root, cur, "Country" )				// scan all country objects
	{
		CYCLES( cur, cur1, "Firm2" )			// free Firm2 extensions
			DELETE_EXTS( cur1, extFirm2 );
		CYCLES( cur, cur1, "Worker" )			// free Worker extensions
			DELETE_EXTS( cur1, extWorker );
		DELETE_EXTS( cur, country );			// reclaim allocated memory
	}
}
