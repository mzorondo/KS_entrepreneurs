/******************************************************************************

	FIRM1 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm1 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_qc1" )
/*
Credit class of firm in sector 1 (1,2,3,4).
Updated in 'adjBankRank'. 
*/
RESULT( CURRENT )	


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_W1" )
/*
Total wages paid by firm in sector 1
*/

// total workers in firm after possible shortage
v[0] = round( V( "_LD1d" ) * VS( PARENT, "L1" ) / 
			  ( VS( PARENT, "L1d" ) + VS( PARENT, "L1rd" ) ) );

RESULT( v[0] * VS( PARENT, "w1avg" ) )


/*======================== STATISTICS-ONLY EQUATIONS =========================*/

EQUATION( "_NW1chg" )
/*
Change in net wealth for firm in sector 1
*/

RESULT( V( "_NW1" ) - VL( "_NW1", 1 ) )
