/******************************************************************************

	BANK OBJECTS EQUATIONS
	----------------------

	Equations that are specific to the bank objects in the K+S LSD model
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_Bda" )
/*
Customer firms financial fragility defined as the ratio between accumulated 
bad debt (loans in default) and total bank assets (stock of loans)
*/

v[1] = max( VL( "_BadDeb", 1 ), 0 );			// losses with bad debt, discarding
												// negative losses (proceedings)
v[2] = VL( "_Loans", 1 );						// stock of non-defaulted loans

RESULT( ( v[1] + v[2] ) > 0 ? v[1] / ( v[1] + v[2] ) : 0 )


EQUATION( "_TC" )
/*
Total credit supply provided by bank to firms.
Negative value (-1) means unlimited credit.
*/

v[1] = VS( PARENT, "tauB" );					// capital adequacy rate
v[2] = VS( PARENT, "betaB" );					// banks sensitivity to fragility	
v[3] = V( "_NWb" );								// banks net equity
v[4] = V( "_Bda" );								// banks financial fragility

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
	v[0] = v[3] / ( v[1] * ( 1 + v[2] * v[4] ) );// Basel-like credit rule
else
	v[0] = -1;									// no-limit rule	

RESULT( v[0] )	


EQUATION( "_TC1free" )
/*
Minimum bank total credit supply to firms in sector 1
Updated in 'update_debt1' support function
*/

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	v[1] = V( "_TC" );							// bank credit supply
	v[2] = VL( "_Loans", 1 );					// current bank loans
	v[3] = VS( CAPSECL2, "F1" );				// # firms in sector 1
	v[4] = VS( CONSECL2, "F2" );				// # firms in sector 2

	v[5] = v[3] / ( v[3] + v[4] );				// credit allocation for sector 1
	v[0] = v[5] * max( 0, v[1] - v[2] );		// free cash supply to lend
}
else
	v[0] = -1;									// no limit

RESULT( v[0] )


EQUATION( "_TC2free" )
/*
Maximum bank total credit supply to firms in sector 2
*/

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	v[1] = V( "_TC" );							// bank credit supply
	v[2] = VL( "_Loans", 1 );					// current bank loans
	v[3] = VS( CAPSECL2, "F1" );				// # firms in sector 1
	v[4] = VS( CONSECL2, "F2" );				// # firms in sector 2

	v[5] = v[4] / ( v[3] + v[4] );				// credit allocation for sector 2
	v[0] = v[5] * max( 0, v[1] - v[2] );		// free cash supply to lend
}
else
	v[0] = -1;									// no limit
	
RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_BadDeb" )
/*
Bank bad debt (defaults) on the period
Just reset once per period, updated in 'entry1exit', 'entry2exit'
*/
RESULT( 0 )


EQUATION( "_NWb" )
/*
Bank net worth (liquid assets)
*/

v[1] = V( "_PiB" );								// net profit (loss)

v[0] = CURRENT + v[1];							// update net worth

// government rescue bank when equity is below minimum
if ( v[0] < 0 )
{
	v[2] = V( "_fd" );							// desired market share
	v[3] = V( "_Loans" );						// bank loans
	v[4] = VS( PARENT, "NWb0" );				// initial banks capital
	v[5] = VS( PARENT, "tauB" );				// capital adequacy rate
	v[6] = VLS( CAPSECL2, "PPI", 1 );			// producer price index
	
	v[7] = v[2] * v[4] * v[6] + v[5] * v[3];	// capital requirements
	v[8] = - v[0] + v[7];						// government bailout
	v[0] = v[7];								// assets after bailout
	
	WRITE( "_Gbail", v[8] );					// register bailout
}
else
	WRITE( "_Gbail", 0 );						// no bailout	

RESULT( v[0] )	


EQUATION( "_PiB" )
/*
Bank profits (losses)
*/

k = V( "_IDb" );								// bank ID
v[1] = V( "_fd" );								// desired market share
v[2] = VL( "_BadDeb", 1 );						// bad debt in period
v[3] = VS( PARENT, "rD" );						// interest on deposits
v[4] = VLS( PARENT, "rRes", 1 );				// interest on reserves
v[5] = VLS( PARENT, "rDeb", 1 );				// interest on debt
v[6] = VS( PARENT, "dB" );						// dividend rate
v[7] = VS( PARENT, "kB" );						// interest scaling
v[8] = VS( GRANDPARENT, "tr" );					// tax rate
v[9] = VLS( GRANDPARENT, "SavAcc", 1 );			// acc. worker savings

v[10] = v[1] * v[9];							// workers deposits

v[11] = v[13] = 0;								// loans/interest accum.
i = 0;											// clients accumulator

// results with capital-good firms
CYCLES( CAPSECL2, cur, "Firm1" )
	if ( VS( cur, "_bank1" ) == k )				// just this bank clients
	{
		++i;									// +1 client
		v[10] += VLS( cur, "_NW1", 1 );			// firm net worth (cash)
		
		// compute the firm-specific interest expense
		j = VLS( cur, "_qc1", 1 );				// firm credit class
		v[11] += v[12] = VLS( cur, "_Deb1", 1 );// firm debt
		v[13] += v[12] * v[5] * ( 1 + ( j - 1 ) * v[7] );// interest paid
	}

// results with consumer-good firms
CYCLES( CONSECL2, cur, "Firm2" )
	if ( VS( cur, "_bank2" ) == k )				// just this bank clients
	{
		++i;									// +1 client
		v[10] += VLS( cur, "_NW2", 1 );			// firm net worth (cash)
		
		// compute the firm-specific interest expense
		j = VLS( cur, "_qc2", 1 );					// firm credit class
		v[11] += v[12] = VLS( cur, "_Deb2", 1 );// firm debt
		v[13] += v[12] * v[5] * ( 1 + ( j - 1 ) * v[7] );	// interest paid
	}

v[14] = ( v[4] - v[3] ) * v[10] + v[13] - v[2];	// gross profit (loss)

if ( v[14] > 0 )
{
	v[15] = v[6] * v[14] * ( 1 - v[8] );		// paid dividends
	v[16] = v[8] * v[14];						// paid taxes
}
else
	v[15] = v[16] = 0;							// no dividends/taxes

WRITE( "_Depo", v[10] );						// update deposits
WRITE( "_Loans", v[11] );						// update loans
WRITE( "_Cl", i );								// update clients #
WRITE( "_DivB", v[15] );						// update dividends
WRITE( "_TaxB", v[16] );						// update taxes

RESULT( v[14] - v[15] - v[16] )					// net profit (loss)


EQUATION( "_fB" )
/*
Bank effective market share (in number of customers)
*/
RESULT( V( "_Cl" ) / VS( PARENT, "Cl" ) )


/*============================= DUMMY EQUATIONS ==============================*/

EQUATION_DUMMY( "_Cl", "_PiB" )
/*
Number of bank clients
Updated in '_PiB'
*/

EQUATION_DUMMY( "_Depo", "_PiB" )
/*
Bank reserves (deposits on Central Bank)
Updated in '_PiB'
*/

EQUATION_DUMMY( "_DivB", "_PiB" )
/*
Bank distributed dividends
Updated in '_PiB'
*/

EQUATION_DUMMY( "_Gbail", "_NWb" )
/*
Government bailout funds to bank
When there is a bailout, it is updated in '_NWb'
*/

EQUATION_DUMMY( "_Loans", "_PiB" )
/*
Bank loans (non-defaulted)
Updated in '_PiB'
*/

EQUATION_DUMMY( "_TaxB", "_PiB" )
/*
Bank tax paid.
Updated in '_PiB'.
*/
