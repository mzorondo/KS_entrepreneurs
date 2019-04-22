/******************************************************************************

	FINANCIAL MARKET OBJECT EQUATIONS
	---------------------------------

	Equations that are specific to the financial market object in the K+S  
	LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "phi" )
/*
Unemployment benefit rate on average wages applied by government 
*/

v[1] = V( "phiT" );										// target unempl. benefit
v[2] = VLS( PARENT, "Def", 1 );							// gov. deficit in t-1
v[3] = VLS( PARENT, "GDPnom", 1 );						// monetary GDP in t-1
v[4] = V( "defRule" );									// deficit rule ratio
v[5] = VLS( PARENT, "dGDP", 1 );						// growth rate in t-1
v[6] = VLS( PARENT, "Deb", 1 );							// gov. debt in t-1
v[7] = V( "debRule" );									// debt rule ratio
v[8] = V( "rAdj" );										// rate adjustment step

switch ( ( int ) VS( PARENT, "flagFiscalRule" ) )		// fiscal rule to use
{
	case 0:												// fixed benefit
	default:
		v[0] = v[1];
		break;

	case 2:												// soft max deficit rule
		if ( v[5] < 0 )									// negative GDP growth?
		{
			v[0] = CURRENT;								// keep benefit
			break;
		}
			
	case 1:												// max deficit rule
		v[11] = ( v[3] > 0 ) ? v[2] / v[3] : 0;			// deficit on GDP
		if ( v[11] > v[4] )
			v[0] = CURRENT - v[8];						// reduce benefit
		else
			if ( CURRENT < v[1] )
				v[0] = min( CURRENT + v[8], v[1] );		// increase benefit
			else
				v[0] = CURRENT;
		break;
		
	case 4:												// soft debt-reduction rule
		if ( v[5] < 0 )									// negative GDP growth?
		{
			v[0] = CURRENT;								// keep benefit
			break;
		}
			
	case 3:												// debt-reduction rule
		v[11] = ( v[3] > 0 ) ? v[2] / v[3] : 0;			// deficit on GDP
		v[12] = ( v[3] > 0 ) ? v[6] / v[3] : 0;			// debt on GDP
		if ( v[11] > v[4] || v[12] > v[7] )
			v[0] = CURRENT - v[8];						// reduce benefit
		else
			if ( CURRENT < v[1] )
				v[0] = min( CURRENT + v[8], v[1] );		// increase benefit
			else
				v[0] = CURRENT;
		break;
}

RESULT( max( v[0], 0 ) )								// no negative rate


EQUATION( "r" )
/*
Interest rate set by the central bank (prime rate)
*/

v[0] = CURRENT;											// last period rate
v[1] = V( "rT" );										// target interest rate
v[2] = V( "gammaPi" );									// inflation sensitivity
v[3] = VLS( CONSECL1, "dCPI", 1 );						// inflation rate (CPI)
v[4] = V( "piT" );										// inflation rate target
v[5] = V( "gammaU" );									// unemployment sensitivity
v[6] = VLS( LABSUPL1, "Ue", 1 );						// unemployment rate
v[7] = V( "Ut" );										// unemployment target
v[8] = V( "rAdj" );										// rate adjustment step

switch ( ( int ) VS( PARENT, "flagPrimeRule" ) )		// prime rate rule
{
	case 0:												// fixed rate (target)
	default:
		v[9] = v[1];
		break;
		
	case 1:												// inflation target
		v[9] = v[1] + v[2] * ( v[3] - v[4] );			// Taylor rule
		break;
		
	case 2:												// unemployment target
		v[9] = v[1] + v[5] * ( v[7] - v[6] );			// Taylor rule
		break;

	case 3:												// inflation & unemployment
		v[9] = v[1] + v[2] * ( v[3] - v[4] ) + v[5] * ( v[7] - v[6] );// Taylor rule
		break;
}

if ( abs( v[9] - v[0] ) > v[8] )						// smooth rate adjustment
	v[0] += ( v[9] > v[0] ) ? v[8] : - v[8];

RESULT( max( v[0], 0 ) )								// no negative interest


EQUATION( "rDeb" )
/*
Interest rate charged by banks on debt
*/

v[1] = V( "r" );										// central bank rate
v[2] = V( "muDeb" );									// bank mark-up on debt

RESULT( v[1] * ( 1 + v[2] ) )


EQUATION( "rRes" )
/*
Interest rate paid by central bank to banks' reserves
*/

v[1] = V( "r" );										// central bank rate
v[2] = V( "muRes" );									// central bank mark-up

RESULT( v[1] / ( 1 + v[2] ) )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "Cl" )
/*
Total number of firm clients (customers) of the banking sector
*/

V( "NWb" );												// make sure it is updated

RESULT( SUM( "_Cl" ) )


EQUATION( "Depo" )
/*
Total banking sector reserves (deposits on Central Bank)
*/

V( "NWb" );												// make sure it is updated

RESULT( SUM( "_Depo" ) )								// sum-up banks deposits


EQUATION( "DivB" )
/*
Total banking sector distributed dividends
*/

V( "NWb" );												// make sure it is updated

RESULT( SUM( "_DivB" ) )								// sum-up banks dividends	


EQUATION( "Gbail" )
/*
Total government bailout funds to banking sector
*/

V( "NWb" );												// make sure it is updated

RESULT( SUM( "_Gbail" ) )								// sum-up banks bailouts


EQUATION( "NWb" )
/*
Total banking sector net worth (liquid assets)
*/
RESULT( SUM( "_NWb" ) )									// sum-up banks net worth


EQUATION( "cScores" )
/*
Adjust the pecking order of firms according to the bank credit scores
Also define the credit class for the firms
*/

VS( CAPSECL1, "entry1exit" );							// ensure entry-exit done
VS( CONSECL1, "entry2exit" );

firmLisT rank1, rank2;

CYCLES( CAPSECL1, cur, "Firm1" )						// build ranking for sector 1
{
	v[1] = VS( cur, "_NW1" );							// net worth
	v[2] = VS( cur, "_S1" );							// sales
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank1.push_back( { .NWtoS = v[3], .firm = cur } );
}

CYCLES( CONSECL1, cur, "Firm2" )						// build ranking for sector 2
{
	v[1] = VS( cur, "_NW2" );							// net worth
	v[2] = VS( cur, "_S2" );							// sales
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank2.push_back( { .NWtoS = v[3], .firm = cur } );
}

// order rankings in descending order
rank1.sort( descend_rank );
rank2.sort( descend_rank );

h = i = rank1.size( );									// # of firms in sector 1
j = 0; 													// firm counter
for ( firmLisT::iterator itr = rank1.begin( ); itr != rank1.end( ); ++j, ++itr )
{
	// find the credit class of firm
	k = ( j < i * 0.25 ) ? 1 : ( j < i * 0.5 ) ? 2 : ( j < i * 0.75 ) ? 3 : 4; 
	WRITES( itr->firm, "_qc1", k );						// save credit class
	WRITES( itr->firm, "_pOrd1", j + 1 );				// save pecking order
}

h += i = rank2.size( );									// # of firms in sector 2
j = 0; 													// firm counter
for ( firmLisT::iterator itr = rank2.begin( ); itr != rank2.end( ); ++j, ++itr )
{
    // find the credit class of firm
	k = ( j < i * 0.25 ) ? 1 : ( j < i * 0.5 ) ? 2 : ( j < i * 0.75 ) ? 3 : 4; 
	WRITES( itr->firm, "_qc2", k );						// save credit class
	WRITES( itr->firm, "_pOrd2", j + 1 );				// save pecking order
}

// sort the firm objects so credit is requested first by top ranking firms
SORTS( CAPSECL1, "Firm1", "_pOrd1", "UP" );
SORTS( CONSECL1, "Firm2", "_pOrd2", "UP" );

RESULT( h )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "banksMaps" )
/*
Updates the table of market share cumulative weights, used by firms when 
choosing a bank
*/

// clear vectors
EXEC_EXTS( PARENT, country, banksPtr, clear );
EXEC_EXTS( PARENT, country, banksWgtd, clear );

// add-up market share
i = 0;													// bank index in vector
v[0] = v[1] = 0;										// cumulative market share

CYCLE( cur, "Bank" )
{
	EXEC_EXTS( PARENT, country, banksPtr, push_back, cur );// pointer to bank
	
	v[1] += v[2] = max( VS( cur, "_fd" ), 0 );
	EXEC_EXTS( PARENT, country, banksWgtd, push_back, v[2] );
	
	++i;
}

// rescale the shares to 1 (just in case) and accumulate them
for ( j = 0; j < i; ++j )
{
	v[0] += V_EXTS( PARENT, country, banksWgtd[ j ] ) / v[1];
	WRITE_EXTS( PARENT, country, banksWgtd[ j ], min( v[0], 1 ) );
}

RESULT( i )


EQUATION( "pickBank" )
/*
Pick a bank randomly with probability proportional to the desired market shares
of banks
*/

//V( "banksMaps" );										// ensure vector updated

dblVecT *weight = & V_EXTS( PARENT, country, banksWgtd );// bank weights

// see which bank is in the RND position for accumulated market share
// in practice, it draws banks with probability proportional to m.s.
dblVecT::iterator bank = upper_bound( weight->begin( ), weight->end( ), RND );

// calculate position (index) in the vector (same as bank ID - 1)
i = bank - weight->begin( ) + 1;

RESULT( i )


/*============================= DUMMY EQUATIONS ==============================*/
