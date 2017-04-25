/******************************************************************************

	FIRM1 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm1 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_W1" )
/*
Total wages paid by firm in sector 1
*/

// total workers in firm after possible shortage
v[0] = round( V( "_Ld1d" ) * VS( PARENT, "L1e" ) / 
			  ( VS( PARENT, "LD1dtot" ) + VS( PARENT, "LD1rdtot" ) ) );

RESULT( v[0] * VS( PARENT, "wAvg1" ) )


/*======================== STATISTICS-ONLY EQUATIONS =========================*/

EQUATION( "_NW1chg" )
/*
Change in net wealth for firm in sector 1
*/

RESULT( V( "_NW1" ) - VL( "_NW1", 1 ) )
