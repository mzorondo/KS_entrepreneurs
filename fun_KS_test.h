/******************************************************************************

	TEST EQUATIONS
	--------------

	Equations that are not required for the model to run but can be used for
	testing, in-depth consistency analysis, and debugging.
 
 ******************************************************************************/

/*========================= COUNTRY-LEVEL TESTS ==============================*/

/*========================== SECTOR-LEVEL TESTS ==============================*/

/*=========================== FIRM-LEVEL TESTS ===============================*/

EQUATION( "test1firm" )
/*
Print detailed statistics of firms in capital-good sector
Set the firm range by firm _ID1 in 'test1idIni' and 'test1idEnd'
Set the time range in 'test1tIni' and 'test1tEnd'
If 'test1idIni' is zero, list up to 'test1idEnd' firms entered in 'test1tIni'
*/

v[1] = V( "test1tIni" );
v[2] = V( "test1tEnd" );

if ( t < v[1] || t > v[2] )
	END_EQUATION( 0 )

v[3] = V( "test1idIni" );
v[4] = V( "test1idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static vector < double > iniAtau( i ), iniBtau( i ); 

if ( t == v[1] )
{
	PLOG( "\n ### TESTING OF CAPITAL-GOOD FIRMS STARTED" );

	if ( v[3] > 0 )
		PLOG( " (t=%g-%g, firm ID1=%g-%g)", v[1], v[2], v[3], v[4] )
	else
		PLOG( " (t=%g-%g, up to %g entrants)", v[1], v[2], v[4] )
}

k = v[0] = 0;									// firm accumulator and error flag
CYCLES( CAPMKTL1, cur, "Firm1" )
{
	i = VS( cur, "_ID1" );
	h = VS( cur, "_t1ent" );
	
	// print ID range
	if ( v[3] > 0 && ( i < v[3] || i > v[4] ) )	
		continue;
	
	// print entrants in certain period
	if ( v[3] <= 0 && ( h != v[1] || k >= v[4] ) )
		continue;
	
	v[10] = COUNTS( cur, "Client" );
	v[11] = VS( cur, "_Atau" );
	v[12] = VS( cur, "_Btau" );
	v[13] = VS( cur, "_HC" );
	v[14] = VS( cur, "_NC" );

	// first period actions
	if ( t == v[1] )
	{
		iniAtau[ k ] = v[11];
		iniBtau[ k ] = v[12];
	}
	
	PLOG( "\n  ## (t=%d) ID1=%d t1ent=%d #Client=%g:", t, i, h, v[10] );
	
	// innovation, productivity and client dynamics
	PLOG( "\n   # RD=%g Atau=%g Btau=%g c1=%g p1=%g Q1=%g HC=%g NC=%g BC=%g", 
		  VS( cur, "_RD" ), v[11], v[12], VS( cur, "_c1" ), VS( cur, "_p1" ), 
		  VS( cur, "_Q1" ), v[13], v[14], VS( cur, "_BC" ) );
		 
	if ( v[10] != v[13] + v[14] )
	{
		PLOG( " INCONSISTENT-CLIENTS" );
		v[0] = 1;
	}

	PLOG( "\n   # RD=%g B1=%g A1=%g c1=%g p1=%g Q1=%g nclient=%g", 
		  DO_EXTS( PARENT, KScountry, RD, 1, i ), VS( cur, "_AtauLeg" ),
		  VS( cur, "_BtauLeg" ), VS( cur, "_c1leg" ), VS( cur, "_p1leg" ), 
		  VS( cur, "_Q1leg" ), VS( cur, "_BCleg" ) );

	// finance
//	PLOG( "\n   # NW1=%g Deb1=%g Deb1max=%g cred1=%g cred1c=%g", 
//		  VS( cur, "_NW1" ), VS( cur, "_Deb1" ), VS( cur, "_Deb1max" ), 
//		  VS( cur, "_cred1" ), VS( cur, "_cred1c" ) );
	
	PLOG( "\n   # NW1=%g Deb1=%g Debmax1=%g debres1=%g", VS( cur, "_NW1leg" ), 
		 VS( cur, "_Deb1leg" ), DO_EXTS( PARENT, KScountry, Debmax1, i ), 
		 DO_EXTS( PARENT, KScountry, debres1, i ) ); 
		 
	// last period actions
	if ( t == v[2] )
	{
		PLOG( "\n   # AtauGwth=%.3g BtauGwth=%.3g", 
			  ( log( v[11] ) - log( iniAtau[ k ] ) ) / v[5], 
			  ( log( v[12] ) - log( iniBtau[ k ] ) ) / v[5] );
	}
		  
	++k;
}

RESULT( v[0] )


EQUATION( "test2firm" )
/*
Print detailed statistics of firms in consumption-good sector
Set the firm range by firm _ID2 in 'test2idIni' and 'test2idEnd'
Set the time range in 'test2tIni' and 'test2tEnd'
If 'test2idIni' is zero, list up to 'test2idEnd' firms entered in 'test2tIni'
*/

v[1] = V( "test2tIni" );
v[2] = V( "test2tEnd" );

if ( t < v[1] || t > v[2] )
	END_EQUATION( 0 )

v[3] = V( "test2idIni" );
v[4] = V( "test2idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static vector < double > iniK( i ), iniNW2( i ), iniDeb2( i ), prevK( i ); 

if ( t == v[1] )
{
	PLOG( "\n ### TESTING OF CONSUMER-GOOD FIRM STARTED" );
	
	if ( v[3] > 0 )
		PLOG( " (t=%g-%g, firm ID2=%g-%g)", v[1], v[2], v[3], v[4] )
	else
		PLOG( " (t=%g-%g, up to %g entrants)", v[1], v[2], v[4] )
}

k = v[0] = 0;									// firm accumulator and error flag
CYCLES( CONSMKTL1, cur, "Firm2" )
{
	j = VS( cur, "_ID2" );
	h = VS( cur, "_t2ent" );
	
	// print ID range
	if ( v[3] > 0 && ( j < v[3] || j > v[4] ) )
		continue;
	
	// print entrants in certain period
	if ( v[3] <= 0 && ( h != v[1] || k >= v[4] ) )
		continue;
	
	v[10] = COUNTS( cur, "Brochure" );
	v[11] = COUNTS( cur, "Vintage" );
	v[12] = VS( cur, "_Kavb" );
	v[13] = VS( cur, "_SId" );
	v[14] = VS( cur, "_EI" );
	v[15] = VS( cur, "_SI" );
	v[16] = VS( cur, "_K" );
	v[17] = VS( cur, "_Qd" );
	v[18] = VS( cur, "_Q2" );
	v[19] = VS( cur, "_Q2e" );
	
	v[30] = VS( cur, "_Pi2" );
	v[31] = VS( cur, "_NW2" );
	v[32] = VS( cur, "_Deb2" );
	
	v[40] = VS( cur, "_mu2" );
	v[41] = VS( cur, "_p2" );
	v[42] = VS( cur, "_D2" );
	v[43] = VS( cur, "_S2" );
	v[44] = VS( cur, "_f2e" );
	v[45] = VS( cur, "_N" );

	// first period actions
	if ( t == v[1] )
	{
		iniK[ k ] = v[16];
		iniNW2[ k ] = v[31];
		iniDeb2[ k ] = v[32];
		prevK[ k ] = 0;
	}
	
	PLOG( "\n  ## (t=%d) ID2=%d t2ent=%d #Brochure=%g #Vintage=%g:", t, j, h, 
		 v[10], v[11] );
	
	// capital and investment
	PLOG( "\n   # Kd=%g Kavb=%g EId=%g SId=%g EI=%g SI=%g K=%g Qd=%g Q2=%g Q2e=%g c2e=%.3g", 
		  VS( cur, "_Kd" ), v[12], VS( cur, "_EId" ), v[13], v[14], v[15], v[16], 
		  v[17], v[18], v[19], VS( cur, "_c2e" ) );
		 
	if ( ( t != v[1] && v[12] > prevK[ k ] ) || v[13] > v[12] || 
		 v[16] > v[12] + v[14] + v[15] )
	{
		PLOG( " INCONSISTENT-CAPITAL" );
		v[0] = 1;
	}
		 
	prevK[ k ] = v[16];
	
	if ( v[18] > v[17] || v[19] > v[16] || v[19] > v[18] )
	{
		PLOG( " INCONSISTENT-PRODUCTION" );
		v[0] = 1;
	}

	PLOG( "\n   # Kd=%g EId=%g SId=%g EI=%g SI=%g K=%g Qd=%g Q2=%g c2e=%.3g", 
		  VS( cur, "_KdLeg" ),  VS( cur, "_EIdLeg" ), VS( cur, "_SIdLeg" ), 
		  VS( cur, "_EIleg" ), VS( cur, "_SIleg" ), VS( cur, "_Kleg" ), 
		  VS( cur, "_QdLeg" ), VS( cur, "_Q2leg" ), VS( cur, "_c2eLeg" ) );

	// finance
	PLOG( "\n   # Pi2=%g NW2=%g Deb2=%g Deb2max=%g cred2=%g cred2c=%g", v[30], v[31], 
		  v[32], VS( cur, "_Deb2max" ), VS( cur, "_cred2" ), VS( cur, "_cred2c" ) );
	
	PLOG( "\n   # Pi2=%g NW2=%g Deb2=%g Debmax2=%g debres2=%g", VS( cur, "_Pi2leg" ), 
		  VS( cur, "_NW2leg" ), VS( cur, "_Deb2leg" ), 
		  DO_EXTS( PARENT, KScountry, Debmax2, j ), 
		  DO_EXTS( PARENT, KScountry, debres2, j ) ); 
		  
	// market
	PLOG( "\n   # mu2=%.2g p2=%3g D2=%g S2=%g f2e=%.3g N=%g", v[40], v[41], v[42],
		  v[43], v[44], v[45] );
		  
	PLOG( "\n   # mu2=%.2g p2=%3g D2=%g S2=%g f2e=%.3g N=%g", 
		  DO_EXTS( PARENT, KScountry, mu2, 1, j ), VS( cur, "_p2leg" ),
		  VS( cur, "_D2leg" ), VS( cur, "_S2leg" ), VS( cur, "_f2leg" ),
		  VS( cur, "_Nleg" ) );
		  
	// last period actions
	if ( t == v[2] )
	{
		PLOG( "\n   # Kgwth=%.3g NW2gwth=%.3g Deb2gwth=%.3g", 
			  ( log( v[16] ) - log( iniK[ k ] ) ) / v[5], 
			  ( log( v[31] ) - log( iniNW2[ k ] ) ) / v[5], 
			  ( log( v[32] ) - log( iniDeb2[ k ] ) ) / v[5] );
	}
		  
	++k;
}

RESULT( v[0] )
