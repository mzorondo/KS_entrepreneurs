/******************************************************************************

	FIRM1 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm1 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_W1leg" )
/*
Total wages paid by firm in sector 1
*/

// total workers in firm after possible shortage
v[0] = round( V( "_L1dLeg" ) * VS( PARENT, "L1" ) / 
			  ( VS( PARENT, "L1dLeg" ) + VS( PARENT, "L1rdLeg" ) ) );

RESULT( v[0] * VS( PARENT, "w1avg" ) )


/*============================= DUMMY EQUATIONS ==============================*/
