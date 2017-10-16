/******************************************************************************

	BANK OBJECTS EQUATIONS
	----------------------

	Equations that are specific to the bank objects in the K+S LSD model
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_TCfree1" )
/*
Minimum bank total credit supply to firms in sector 1
*/

k = V( "IDb" );											// bank ID

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	h = VS( PARENT, "B" );								// number of banks
	v[1] = VS( PARENT, "TC" );							// total credit supply
	v[2] = VS( CAPMKTL2, "F1" );						// # firms in sector 1
	v[3] = VS( CONSMKTL2, "F2" );						// # firms in sector 2
	v[4] = V( "_Loans" );								// current bank loans

	v[6] = v[1] / h;									// credit supply per bank
	v[7] = v[2] / ( v[2] + v[3] );						// credit allocation for sector 1
	v[0] = v[7] * max( 0, v[6] - v[4] );				// free cash supply to lend
}
else
	v[0] = -1;											// no limit
	
WRITE_1A_COUNTRYS( GRANDPARENT, TCfree1, k, v[0] );

RESULT( v[0] )


EQUATION( "_TCfree2" )
/*
Maximum bank total credit supply to firms in sector 2
*/

k = V( "IDb" );										// bank ID

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	h = VS( PARENT, "B" );								// number of banks
	v[1] = VS( PARENT, "TC" );							// total credit supply
	v[2] = VS( CAPMKTL2, "F1" );						// # firms in sector 1
	v[3] = VS( CONSMKTL2, "F2" );						// # firms in sector 2
	v[4] = V( "_Loans" );								// current bank loans

	v[6] = v[1] / h;									// credit supply per bank
	v[7] = v[3] / ( v[2] + v[3] );						// credit allocation for sector 2
	v[0] = v[7] * max( 0, v[6] - v[4] );				// free cash supply to lend
}
else
	v[0] = -1;											// no limit
	
WRITE_1A_COUNTRYS( GRANDPARENT, TCfree2, k, v[0] );

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_Loans" )
/*
Bank total loans (non-defaulted)
*/

k = V( "IDb" );											// current bank ID

v[0] = 0;												// accumulator

CYCLES( CAPMKTL2, cur, "Firm1" )						// look for firms in sector 1
	if ( VS( cur, "_bank1" ) == k )						// customer of bank?
		v[0] += VS( cur, "_Deb1" );						// account debt
		
CYCLES( CONSMKTL2, cur, "Firm2" )						// look for firms in sector 2
	if ( VS( cur, "_bank2" ) == k )						// customer of bank?
		v[0] += VS( cur, "_Deb2" );						// account debt
		
RESULT( v[0] )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
