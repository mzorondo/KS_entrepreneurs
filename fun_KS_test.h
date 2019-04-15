/******************************************************************************

	TEST EQUATIONS
	--------------

	Equations that are not required for the model to run but can be used for
	testing, in-depth consistency analysis, and debugging.
 
 ******************************************************************************/

#define TEST1FILE "firms1.csv"					// names of test files on disk
#define TEST2FILE "firms2.csv"

/*========================= COUNTRY-LEVEL TESTS ==============================*/

/*========================== SECTOR-LEVEL TESTS ==============================*/

/*=========================== FIRM-LEVEL TESTS ===============================*/

EQUATION( "test1firm" )
/*
Print detailed statistics of firms in capital-good sector
Set the firm range by firm _ID1 in 'test1idIni' and 'test1idEnd'
Set the time range in 'test1tIni' and 'test1tEnd'
If 'test1idIni' is zero, list up to 'test1idEnd' firms entered from 'test1tIni'
*/

static FILE *firms1 = NULL;						// output file pointer

v[1] = V( "test1tIni" );
v[2] = V( "test1tEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

v[3] = V( "test1idIni" );
v[4] = V( "test1idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static vector < double > iniAtau( i ), iniBtau( i ); 

if ( t == v[1] )
{
	LOG( "\n *** TESTING OF CAPITAL-GOOD FIRMS STARTED" );

	if ( v[3] > 0 )
		LOG( " (t=%g-%g, ID1=%g-%g, file=%s)", 
			 v[1], v[2], v[3], v[4], TEST1FILE )
	else
		LOG( " (t=%g-%g, up to %g entrants, file=%s)", 
			 v[1], v[2], v[4], TEST1FILE )
	
	if ( firms1 == NULL )						// don't reopen if already open
	{
		firms1 = fopen( TEST1FILE, "w" );		// (re)create the file
		fprintf( firms1, "%s,%s,%s,%s,%s,%s,%s\n",// file header
				 "t,ID1,t1ent,Client",
				 "RD,Atau,Btau,c1,D1,Q1,Q1e,L1d,L1",
				 "RD_,B1_,A1_,c1_,D1p_,Q1_,Q1e_,L1d_,L1_",
				 "Pi1,NW1,Deb1,Deb1max,cred1,cred1c",
				 "Pi1_,NW1_,Deb1_,Debmax1_,debres1_",
				 "HC,NC,BC,p1,S1,f1", 
				 "nclient_,p1_,S1_,f1_" );
	}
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
	if ( v[3] <= 0 && ( h < v[1] || k >= v[4] ) )
		continue;
	
	v[10] = COUNTS( cur, "Client" );
	v[11] = VS( cur, "_Atau" );
	v[12] = VS( cur, "_Btau" );
	v[13] = VS( cur, "_HC" );
	v[14] = VS( cur, "_NC" );
	v[15] = VS( cur, "_RD" );
	v[17] = VS( cur, "_D1" );
	v[18] = VS( cur, "_Q1" );
	v[19] = VS( cur, "_Q1e" );
	v[20] = VS( cur, "_BC" );
	v[22] = VS( cur, "_c1" );
	v[24] = VS( cur, "_L1d" );
	v[25] = VS( cur, "_L1" );
	
	v[30] = VS( cur, "_Pi1" );
	v[31] = VS( cur, "_NW1" );
	v[32] = VS( cur, "_Deb1" );
	v[33] = VS( cur, "_Deb1max" );
	v[34] = VS( cur, "_cred1" );
	v[35] = VS( cur, "_cred1c" );
	
	v[41] = VS( cur, "_p1" );
	v[43] = VS( cur, "_S1" );
	v[44] = VS( cur, "_f1" );
			  
	// first period actions
	if ( t == v[1] )
	{
		iniAtau[ k ] = v[11];
		iniBtau[ k ] = v[12];
	}
	
	LOG( "\n  ** (t=%d) ID1=%d t1ent=%d #Client=%g:", t, i, h, v[10] );
	fprintf( firms1, "%d,%d,%d,%g", t, i, h, v[10] );
	
	// innovation, productivity
	LOG( "\n   * RD=%g Atau=%.3g Btau=%.3g c1=%.3g D1=%g Q1=%g Q1e=%g L1d=%g L1=%g", 
		 round( v[15] ), v[11], v[12], v[22], v[17], v[18], v[19], v[24], v[25] ); 
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g,%g,%g,%g",
			 v[15], v[11], v[12], v[22], v[17], v[18], v[19], v[24], v[25] );
		 
	if ( v[10] != v[13] + v[14] )
	{
		LOG( " INCONSISTENT-CLIENTS" );
		v[0] = 1;
	}

	LOG( "\n   * RD=%g B1=%.3g A1=%.3g c1=%.3g D1=%g Q1=%g Q1e=%g L1d=%g L1=%g", 
		 round( DO_EXTS( PARENT, KScountry, RD, 1, i ) ), VS( cur, "_AtauLeg" ),
		 VS( cur, "_BtauLeg" ), VS( cur, "_c1leg" ), 
		 DO_EXTS( PARENT, KScountry, D1, i ), 
		 DO_EXTS( PARENT, KScountry, Q1d, i ), VS( cur, "_Q1eLeg" ), 
		 VS( cur, "_L1dLeg" ), DO_EXTS( PARENT, KScountry, Ld1, 1, i ) );
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g,%g,%g,%g", 
			 DO_EXTS( PARENT, KScountry, RD, 1, i ), VS( cur, "_AtauLeg" ),
			 VS( cur, "_BtauLeg" ), VS( cur, "_c1leg" ), 
			 DO_EXTS( PARENT, KScountry, D1, i ), 
			 DO_EXTS( PARENT, KScountry, Q1d, i ), VS( cur, "_Q1eLeg" ), 
			 VS( cur, "_L1dLeg" ), DO_EXTS( PARENT, KScountry, Ld1, 1, i ) );

	// finance
	LOG( "\n   * Pi1=%g NW1=%g Deb1=%g Deb1max=%g cred1=%g cred1c=%g", 
		 round( v[30] ), round( v[31] ), round( v[32] ), round( v[33] ), 
		 round( v[34] ), round( v[35] ) );
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g", 
			 v[30], v[31], v[32], v[33], v[34], v[35] );
	
	LOG( "\n   * Pi1=%g NW1=%g Deb1=%g Debmax1=%g debres1=%g", 
		 round( DO_EXTS( PARENT, KScountry, Pi1, i ) ), 
		 round( VS( cur, "_NW1leg" ) ), round( VS( cur, "_Deb1leg" ) ), 
		 round( DO_EXTS( PARENT, KScountry, Debmax1, i ) ), 
		 round( DO_EXTS( PARENT, KScountry, debres1, i ) ) ); 
	fprintf( firms1, ",%g,%g,%g,%g,%g", 
			 DO_EXTS( PARENT, KScountry, Pi1, i ), 
			 VS( cur, "_NW1leg" ), VS( cur, "_Deb1leg" ), 
			 DO_EXTS( PARENT, KScountry, Debmax1, i ), 
			 DO_EXTS( PARENT, KScountry, debres1, i ) ); 
		 
	// market and client dynamics
	LOG( "\n   * HC=%g NC=%g BC=%g p1=%.2g S1=%g f1=%.2g", 
		 v[13], v[14], v[20], v[41], round( v[43] ), v[44] );
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g", 
			 v[13], v[14], v[20], v[41], v[43], v[44] );
		  
	LOG( "\n   * nclient=%g p1=%.2g S1=%g f1=%.2g", 
		 VS( cur, "_BCleg" ), VS( cur, "_p1leg" ), round( VS( cur, "_S1leg" ) ), 
		 DO_EXTS( PARENT, KScountry, f1, 1, i ) );
	fprintf( firms1, ",%g,%g,%g,%g", 
			 VS( cur, "_BCleg" ), VS( cur, "_p1leg" ), VS( cur, "_S1leg" ), 
			 DO_EXTS( PARENT, KScountry, f1, 1, i ) );
		  
	if ( v[11] < 0 || v[12] < 0 || v[13] < 0 || v[14] < 0 || v[15] < 0 || 
		 v[17] < 0 || v[18] < 0 || v[19] < 0 || v[20] < 0 || v[22] < 0 || 
		 v[24] < 0 || 
		 v[31] < 0 || v[32] < 0 || v[33] < 0 || v[34] < 0 || v[35] < 0 ||
		 v[41] < 0 || v[43] < 0 || v[44] < 0 )
	{
		LOG( " NEGATIVE-VALUE" );
		v[0] = 1;
	}
	
	// last period actions
	if ( t == v[2] )
	{
		LOG( "\n   * AtauGwth=%.3g BtauGwth=%.3g", 
			 ( log( v[11] ) - log( iniAtau[ k ] ) ) / v[5], 
			 ( log( v[12] ) - log( iniBtau[ k ] ) ) / v[5] );
	}
	
	fputs( "\n", firms1 );
	++k;
}

if ( t == v[2] )
{
	LOG( "\n *** TESTING OF CAPITAL-GOOD FIRMS FINISHED" );
	fclose( firms1 );
	firms1 = NULL;
}

RESULT( v[0] )


EQUATION( "test2firm" )
/*
Print detailed statistics of firms in consumption-good sector
Set the firm range by firm _ID2 in 'test2idIni' and 'test2idEnd'
Set the time range in 'test2tIni' and 'test2tEnd'
If 'test2idIni' is zero, list up to 'test2idEnd' firms entered from 'test2tIni'
*/

static FILE *firms2 = NULL;						// output file pointer

v[1] = V( "test2tIni" );
v[2] = V( "test2tEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

v[3] = V( "test2idIni" );
v[4] = V( "test2idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static vector < double > iniK( i ), iniNW2( i ), iniDeb2( i ), prevK( i ); 

if ( t == v[1] )
{
	LOG( "\n ### TESTING OF CONSUMER-GOOD FIRMS STARTED" );
	
	if ( v[3] > 0 )
		LOG( " (t=%g-%g, ID2=%g-%g, file=%s)", 
			 v[1], v[2], v[3], v[4], TEST2FILE )
	else
		LOG( " (t=%g-%g, up to %g entrants, file=%s)", 
			 v[1], v[2], v[4], TEST2FILE )
	
	if ( firms2 == NULL )						// don't reopen if already open
	{
		firms2 = fopen( TEST2FILE, "w" );		// (re)create the file
		fprintf( firms2, "%s,%s,%s,%s,%s,%s,%s\n",	// file header
				 "t,ID2,t2ent,Brochure,Vintage",
				 "Kd,Kavb,EId,SId,EI,SI,CI,K,Q2d,Q2,Q2e,L2d,L2,c2e,s2avg",
				 "Kd_,EId_,SId_,EI_,SI_,K_,Q2d_,Q2_,L2d_,L2_,c2e_",
				 "Pi2,NW2,Deb2,Deb2max,cred2,cred2c",
				 "Pi2_,NW2_,Deb2_,Debmax2_,debres2_",
				 "mu2,p2,D2,S2,f2,N",
				 "mu2_,p2_,D2_,S2_,f2_,N_");
	}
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
	if ( v[3] <= 0 && ( h < v[1] || k >= v[4] ) )
		continue;
	
	v[10] = COUNTS( cur, "Brochure" );
	v[11] = COUNTS( cur, "Vintage" );
	v[12] = VS( cur, "_Kavb" );
	v[13] = VS( cur, "_SId" );
	v[14] = VS( cur, "_EI" );
	v[15] = VS( cur, "_SI" );
	v[16] = VS( cur, "_K" );
	v[17] = VS( cur, "_Q2d" );
	v[18] = VS( cur, "_Q2" );
	v[19] = VS( cur, "_Q2e" );
	v[20] = VS( cur, "_Kd" );
	v[21] = VS( cur, "_EId" );
	v[22] = VS( cur, "_c2e" );
	v[23] = VS( cur, "_s2avg" );
	v[24] = VS( cur, "_L2d" );
	v[25] = VS( cur, "_L2" );
	v[26] = VS( cur, "_CI" );
	
	v[30] = VS( cur, "_Pi2" );
	v[31] = VS( cur, "_NW2" );
	v[32] = VS( cur, "_Deb2" );
	v[33] = VS( cur, "_Deb2max" );
	v[34] = VS( cur, "_cred2" );
	v[35] = VS( cur, "_cred2c" );
	
	v[40] = VS( cur, "_mu2" );
	v[41] = VS( cur, "_p2" );
	v[42] = VS( cur, "_D2" );
	v[43] = VS( cur, "_S2" );
	v[44] = VS( cur, "_f2" );
	v[45] = VS( cur, "_N" );

	// first period actions
	if ( t == v[1] )
	{
		iniK[ k ] = v[16];
		iniNW2[ k ] = v[31];
		iniDeb2[ k ] = v[32];
		prevK[ k ] = 0;
	}
	
	LOG( "\n  ## (t=%d) ID2=%d t2ent=%d #Brochure=%g #Vintage=%g:", t, j, h, 
		 v[10], v[11] );
	fprintf( firms2, "%d,%d,%d,%g,%g", t, j, h, v[10], v[11] );
	
	// capital and investment
	LOG( "\n   # Kd=%g Kavb=%g EId=%g SId=%g EI=%g SI=%g CI=%g K=%g", 
		 v[20], v[12], v[21], v[13], v[14], v[15], v[26], v[16] );
	LOG( "\n   # Q2d=%g Q2=%g Q2e=%g L2d=%g L2=%g c2e=%.2g s2avg=%.2g", 
		 v[17], v[18], round( v[19] ), v[24], v[25], v[22], v[23] );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g", 
		 v[20], v[12], v[21], v[13], v[14], v[15], v[26], v[16], v[17], v[18], 
		 v[19], v[24], v[25], v[22], v[23] );
		 
	if ( ( t != v[1] && v[12] > prevK[ k ] ) || v[13] > v[12] || 
		 v[16] > v[12] + v[14] + v[15] )
	{
		LOG( " INCONSISTENT-CAPITAL" );
		v[0] = 1;
	}
		 
	prevK[ k ] = v[16];
	
	if ( v[18] > v[17] || v[19] > v[16] * v[23] || v[19] > v[18] )
	{
		LOG( " INCONSISTENT-PRODUCTION" );
		v[0] = 1;
	}

	LOG( "\n   # Kd=%g EId=%g SId=%g EI=%g SI=%g K=%g", 
		 round( VS( cur, "_KdLeg" ) ),  VS( cur, "_EIdLeg" ), VS( cur, "_SIdLeg" ), 
		 VS( cur, "_EIleg" ), VS( cur, "_SIleg" ), VS( cur, "_Kleg" ) );
	LOG( "\n   # Q2d=%g Q2=%g L2d=%g L2=%g c2e=%.2g", 
		 VS( cur, "_Q2dLeg" ), VS( cur, "_Q2leg" ), VS( cur, "_L2dLeg" ), 
		 DO_EXTS( PARENT, KScountry, Ld2, 1, j ), VS( cur, "_c2eLeg" ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g", 
			 VS( cur, "_KdLeg" ),  VS( cur, "_EIdLeg" ), VS( cur, "_SIdLeg" ), 
			 VS( cur, "_EIleg" ), VS( cur, "_SIleg" ), VS( cur, "_Kleg" ), 
			 VS( cur, "_Q2dLeg" ), VS( cur, "_Q2leg" ), VS( cur, "_L2dLeg" ), 
			 DO_EXTS( PARENT, KScountry, Ld2, 1, j ), VS( cur, "_c2eLeg" ) );

	// finance
	LOG( "\n   # Pi2=%g NW2=%g Deb2=%g Deb2max=%g cred2=%g cred2c=%g", 
		 round( v[30] ), round( v[31] ), round( v[32] ), round( v[33] ), 
		 round( v[34] ), round( v[35] ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g", 
			 v[30], v[31], v[32], v[33], v[34], v[35] );
	
	LOG( "\n   # Pi2=%g NW2=%g Deb2=%g Debmax2=%g debres2=%g", 
		 round( VS( cur, "_Pi2leg" ) ), round( VS( cur, "_NW2leg" ) ), 
		 round( VS( cur, "_Deb2leg" ) ), 
		 round( DO_EXTS( PARENT, KScountry, Debmax2, j ) ), 
		 round( DO_EXTS( PARENT, KScountry, debres2, j ) ) ); 
	fprintf( firms2, ",%g,%g,%g,%g,%g", 
			 VS( cur, "_Pi2leg" ), VS( cur, "_NW2leg" ), VS( cur, "_Deb2leg" ), 
			 DO_EXTS( PARENT, KScountry, Debmax2, j ), 
			 DO_EXTS( PARENT, KScountry, debres2, j ) ); 
		  
	// market
	LOG( "\n   # mu2=%.2g p2=%.2g D2=%g S2=%g f2e=%.2g N=%g", v[40], v[41], 
		 round( v[42] ), round( v[43] ), v[44], round( v[45] ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g", v[40], v[41], v[42], v[43], v[44], 
			 v[45] );
		  
	if( v[40] > 1 )
	{
		LOG( " EXCESSIVE-MARKUP" );
		v[0] = 1;
	}
		  
	if( v[41] <= 0 )
	{
		LOG( " INVALID-PRICE" );
		v[0] = 1;
	}
	
	LOG( "\n   # mu2=%.2g p2=%.2g D2=%g S2=%g f2=%.2g N=%g", 
		 DO_EXTS( PARENT, KScountry, mu2, 1, j ), VS( cur, "_p2leg" ),
		 round( VS( cur, "_D2leg" ) ), round( VS( cur, "_S2leg" ) ), 
		 VS( cur, "_f2leg" ), round( VS( cur, "_Nleg" ) ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g", 
			 DO_EXTS( PARENT, KScountry, mu2, 1, j ), VS( cur, "_p2leg" ),
			 VS( cur, "_D2leg" ), VS( cur, "_S2leg" ), VS( cur, "_f2leg" ), 
			 VS( cur, "_Nleg" ) );
			 
	if ( v[12] < 0 || v[13] < 0 || v[14] < 0 || v[15] < 0 || v[16] < 0 || 
		 v[17] < 0 || v[18] < 0 || v[19] < 0 || v[20] < 0 || v[21] < 0 || 
		 v[22] < 0 || v[23] < 0 || v[24] < 0 ||
		 v[31] < 0 || v[32] < 0 || v[33] < 0 || v[34] < 0 || v[35] < 0 ||
		 v[40] < 0 || v[41] < 0 || v[42] < 0 || v[43] < 0 || v[44] < 0 || 
		 v[45] < 0 )
	{
		LOG( " NEGATIVE-VALUE" );
		v[0] = 1;
	}
		  
	// last period actions
	if ( t == v[2] )
	{
		LOG( "\n   # Kgwth=%.3g NW2gwth=%.3g Deb2gwth=%.3g",
			 ( log( v[16] ) - log( iniK[ k ] ) ) / v[5], 
			 ( log( v[31] ) - log( iniNW2[ k ] ) ) / v[5], 
			 ( log( v[32] ) - log( iniDeb2[ k ] ) ) / v[5] );
	}
		  
	fputs( "\n", firms2 );
	++k;
}

if ( t == v[2] )
{
	LOG( "\n ### TESTING OF CONSUMER-GOOD FIRM FINISHED" );
	fclose( firms2 );
	firms2 = NULL;
}

RESULT( v[0] )
