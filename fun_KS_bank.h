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

v[1] = max( V( "_BadDeb" ), 0 );			// losses with bad debt, discarding
											// negative losses (proceedings)
v[2] = V( "_Loans" );						// stock of non-defaulted loans

RESULT( ( v[1] + v[2] ) > 0 ? v[1] / ( v[1] + v[2] ) : 0 )


EQUATION( "_TC" )
/*
Total credit supply provided by bank to firms.
Negative value (-1) means unlimited credit.
*/

v[1] = VS( PARENT, "tauB" );							// capital adequacy rate
v[2] = VS( PARENT, "betaB" );							// banks sensitivity to fragility	
v[3] = VL( "_NWb", 1 );									// banks net equity in t-1
v[4] = VL( "_Bda", 1 );									// banks financial fragility

if ( VS( PARENT, "flagCreditRule" ) == 1 )
	v[0] = v[3] / ( v[1] * ( 1 + v[2] * v[4] ) );		// Basel-like credit rule
else
	v[0] = -1;											// no-limit rule	

RESULT( v[0] )	


EQUATION( "_TCfree1" )
/*
Minimum bank total credit supply to firms in sector 1
*/

k = V( "IDb" );											// bank ID

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	v[1] = V( "_TC" );									// bank credit supply
	v[2] = VL( "_Loans", 1 );							// current bank loans
	v[3] = VS( CAPMKTL2, "F1" );						// # firms in sector 1
	v[4] = VS( CONSMKTL2, "F2" );						// # firms in sector 2

	v[5] = v[3] / ( v[3] + v[4] );						// credit allocation for sector 1
	v[0] = v[5] * max( 0, v[1] - v[2] );				// free cash supply to lend
}
else
	v[0] = -1;											// no limit
	
WRITE_1A_COUNTRYS( GRANDPARENT, TCfree1, k, v[0] );

RESULT( v[0] )


EQUATION( "_TCfree2" )
/*
Maximum bank total credit supply to firms in sector 2
*/

k = V( "IDb" );											// bank ID

if ( VS( GRANDPARENT, "flagCreditRule" ) == 1 )
{
	v[1] = V( "_TC" );									// bank credit supply
	v[2] = VL( "_Loans", 1 );							// current bank loans
	v[3] = VS( CAPMKTL2, "F1" );						// # firms in sector 1
	v[4] = VS( CONSMKTL2, "F2" );						// # firms in sector 2

	v[5] = v[4] / ( v[3] + v[4] );						// credit allocation for sector 2
	v[0] = v[5] * max( 0, v[1] - v[2] );				// free cash supply to lend
}
else
	v[0] = -1;											// no limit
	
WRITE_1A_COUNTRYS( GRANDPARENT, TCfree2, k, v[0] );

RESULT( v[0] )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_PiB" )
/*
Bank profits (losses)
*/

k = V( "IDb" );											// bank ID
v[1] = V( "_fd" );										// desired market share
v[2] = VL( "_BadDeb", 1 );								// bad debt in period
v[3] = VS( PARENT, "rD" );								// interest on deposits
v[4] = VS( PARENT, "rRes" );							// interest on reserves
v[5] = VS( PARENT, "rDeb" );							// interest on debt
v[6] = VS( PARENT, "dB" );								// dividend rate
v[7] = VS( PARENT, "kB" );							// interest scaling
v[8] = VS( GRANDPARENT, "tr" );							// tax rate
v[9] = VLS( GRANDPARENT, "SavAcc", 1 );					// acc. worker savings

v[10] = v[1] * v[9];									// workers deposits

v[11] = v[13] = 0;										// loans/interest accum.
i = 0;													// clients accumulator

// results with capital-good firms
CYCLES( CAPMKTL2, cur, "Firm1" )
	if ( VS( cur, "_bank1" ) == k )						// just this bank clients
	{
		++i;											// +1 client
		v[10] += VLS( cur, "_NW1", 1 );					// firm net worth (cash)
		
		// compute the firm-specific interest expense
		j = VS( cur, "_qc1" );							// firm credit class
		v[11] += v[12] = VLS( cur, "_Deb1", 1 );		// firm debt
		v[13] += v[12] * v[5] * ( 1 + ( j - 1 ) * v[7] );	// interest paid
	}

// results with consumer-good firms
CYCLES( CONSMKTL2, cur, "Firm2" )
	if ( VS( cur, "_bank2" ) == k )						// just this bank clients
	{
		++i;											// +1 client
		v[10] += VLS( cur, "_NW2", 1 );					// firm net worth (cash)
		
		// compute the firm-specific interest expense
		j = VS( cur, "_qc2" );							// firm credit class
		v[11] += v[12] = VLS( cur, "_Deb2", 1 );		// firm debt
		v[13] += v[12] * v[5] * ( 1 + ( j - 1 ) * v[7] );	// interest paid
	}

v[14] = ( v[4] - v[3] ) * v[10] + v[13] - v[2];			// gross profit (loss)

if ( v[14] > 0 )
{
	v[15] = v[6] * v[14] * ( 1 - v[8] );				// paid dividends
	v[16] = v[8] * v[14];								// paid taxes
}
else
	v[15] = v[16] = 0;									// no dividends/taxes

WRITE( "_Depo", v[10] );								// update deposits
WRITE( "_Loans", v[11] );								// update loans
WRITE( "_Cl", i );										// update clients #
WRITE( "_DivB", v[15] );								// update dividends
WRITE( "_TaxB", v[16] );								// update taxes

RESULT( v[14] - v[15] - v[16] )							// net profit (loss)


EQUATION( "_BadDeb" )
/*
Bank bad debt (defaults) on the period
*/

RESULT( V_1A_COUNTRYS( GRANDPARENT, BadDeb, ( int ) V( "IDb" ) ) )	


EQUATION( "_NWb" )
/*
Bank net worth (liquid assets)
*/

v[1] = V( "_PiB" );										// net profit (loss)

v[0] = CURRENT + v[1];									// update net worth

// government rescue bank when equity is below minimum
if ( v[0] < 0 && VS( GRANDPARENT, "flagC" ) >= 4 )
{
	v[2] = V( "_fd" );									// desired market share
	v[3] = V( "_Loans" );								// bank loans
	v[4] = VS( PARENT, "NWb0" );						// initial banks capital
	v[5] = VS( PARENT, "tauB" );						// capital adequacy rate
	v[6] = VLS( CAPMKTL2, "ppi", 1 );					// inflation index
	
	v[7] = v[2] * v[4] * v[6] + v[5] * v[3];			// capital requirements
	v[8] = - v[0] + v[7];								// government bailout
	v[0] = v[7];										// assets after bailout
	
	WRITE( "_GbailB", v[8] );							// register bailout
}

RESULT( v[0] )	


EQUATION( "_GbailB" )
/*
Government bailout funds to bank.
When there is a bailout, the value is updated in "_NWb" above.
*/

RESULT( 0 )	


EQUATION( "_Depo" )
/*
Bank reserves (deposits on Central Bank).
SHOULD BE NEVER CALCULATED, the value is updated in "_PiB" above.
*/

RESULT( -1 )	


EQUATION( "_Loans" )
/*
Bank loans (non-defaulted).
SHOULD BE NEVER CALCULATED, the value is updated in "_PiB" above.
*/

RESULT( -1 )


EQUATION( "_DivB" )
/*
Bank distributed dividends.
SHOULD BE NEVER CALCULATED, the value is updated in "_PiB" above.
*/

RESULT( -1 )	


EQUATION( "_TaxB" )
/*
Bank tax paid.
SHOULD BE NEVER CALCULATED, the value is updated in "_PiB" above.
*/

RESULT( -1 )	


EQUATION( "_Cl" )
/*
Number of bank clients.
SHOULD BE NEVER CALCULATED, the value is updated in "_PiB" above.
*/

RESULT( -1 )	


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
