/******************************************************************************

	FINANCIAL MARKET OBJECT EQUATIONS
	---------------------------------

	Equations that are specific to the financial market object in the K+S  
	LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "r" )
/*
Interest rate set by the central bank (prime rate)
*/

v[0] = CURRENT;											// last period rate
v[1] = V( "rT" );										// target interest rate
v[2] = V( "gammaPi" );									// inflation sensitivity
v[3] = VLS( CONSMKTL1, "diff_cpi", 1 );					// inflation rate (cpi)
v[4] = V( "piT" );										// inflation rate target
v[5] = V( "gammaU" );									// unemployment sensitivity
v[6] = VLS( LABMKTL1, "Ue", 1 );						// unemployment rate
v[7] = V( "UT" );										// unemployment target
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
		v[9] = v[1] + v[2] * ( v[3] - v[4] ) + v[5] * ( v[7] - v[6] );	// Taylor rule
		break;
}

if ( abs( v[9] - v[0] ) > v[8] )						// smooth rate adjustment
	v[0] += ( v[9] > v[0] ) ? v[8] : - v[8];

RESULT( max( v[0], 0 ) )								// no negative interest


EQUATION( "rDeb" )
/*
Interest rate charged by banks on debt
*/

v[1] = V( "r" );										// central bank interest rate
v[2] = V( "muDeb" );									// bank mark-up on debt

RESULT( v[1] * ( 1 + v[2] ) )


EQUATION( "rRes" )
/*
Interest rate paid by central bank to banks' reserves
*/

v[1] = V( "r" );										// central bank interest rate
v[2] = V( "muRes" );									// central bank mark-up

RESULT( v[1] / ( 1 + v[2] ) )


EQUATION( "Bda" )
/*
Banks financial fragility defined as the ratio between accumulated bad debt (loans
in default) and total bank assets (stock of loans)
*/

v[1] = V( "BadDeb" );									// losses with bad debt in t-1
v[2] = V( "Loans" );									// stock of non-defaulted loans in t-1

v[1] = max( v[1], 0 );									// discard negative losses (proceedings)

RESULT( ( v[1] + v[2] ) > 0 ? v[1] / ( v[1] + v[2] ) : 0 )


EQUATION( "TC" )
/*
Total credit supply provided by banks to firms.
Negative value (-1) means unlimited credit.
*/

v[1] = V( "tauB" );										// capital adequacy rate
v[2] = V( "betaB" );									// banks sensitivity to fragility	
v[3] = V( "NWb" );										// banks net equity in t-1
v[4] = V( "Bda" );										// banks financial fragility in t-1

if ( VS( PARENT, "flagCreditRule" ) == 1 )
	v[0] = v[3] / ( v[1] * ( 1 + v[2] * v[4] ) );		// Basel-like credit rule
else
	v[0] = -1;											// no-limit rule	

RESULT( v[0] )	


EQUATION( "phi" )
/*
Unemployment benefit rate on average wages applied by government 
*/

v[1] = V( "phiT" );										// target unemployment benefit
v[2] = VS( PARENT, "Def" );								// gov. deficit in t-1
v[3] = VS( PARENT, "GDPm" );							// monetary GDP in t-1
v[4] = V( "defRule" );									// deficit rule ratio
v[5] = VLS( PARENT, "diff_GDP", 1 );					// growth rate in t-2
v[6] = VS( PARENT, "Deb" );								// gov. debt in t-1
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


/*============================ SUPPORT EQUATIONS =============================*/

/*========================== SUPPORT LSD FUNCTIONS ===========================*/

FUNCTION( "adjBankRank" )
/*
Adjust the pecking order of firms according to the bank creditworthiness ranking
*/

struct rank												// rankings for firms
{
	int ID;
	double NWtoS;
};
function< bool( rank, rank ) > sort_rank = [ ]( rank el1, rank el2 ) 
										   { return el1.NWtoS > el2.NWtoS; };
list< rank > rank1, rank2;

CYCLES( CAPMKTL1, cur, "Firm1" )						// build ranking for sector 1
{
	v[1] = VS( cur, "_NW1" );
	v[2] = VS( cur, "_S1" );
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank1.push_back( { .ID = ( int ) VS( cur, "ID1" ), .NWtoS = v[3] } );
}

CYCLES( CONSMKTL1, cur, "Firm2" )						// build ranking for sector 2
{
	v[1] = VS( cur, "_NW2" );
	v[2] = VS( cur, "_S2" );
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank2.push_back( { .ID = ( int ) VS( cur, "ID2" ), .NWtoS = v[3] } );
}

// order rankings in descending order
rank1.sort( sort_rank );
rank2.sort( sort_rank );

// recreate firm order lists considering the rankings
VS_OS_COUNTRY( PARENT, op1, clear );
VS_OS_COUNTRY( PARENT, op2, clear );
for ( auto itr = rank1.begin( ); itr != rank1.end( ); ++itr )
	VS_OS_COUNTRY( PARENT, op1, push_back, itr->ID );
for ( auto itr = rank2.begin( ); itr != rank2.end( ); ++itr )
	VS_OS_COUNTRY( PARENT, op2, push_back, itr->ID );

RESULT( t )
