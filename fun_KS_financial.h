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
v[2] = VS( PARENT, "DefLeg" );							// gov. deficit in t-1
v[3] = VS( PARENT, "GDPnomLeg" );						// monetary GDP in t-1
v[4] = V( "defRule" );									// deficit rule ratio
v[5] = VLS( PARENT, "dGDPleg", 1 );						// growth rate in t-2
v[6] = VS( PARENT, "DebLeg" );							// gov. debt in t-1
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
v[3] = VLS( CONSMKTL1, "dCPIleg", 1 );					// inflation rate (CPI)
v[4] = V( "piT" );										// inflation rate target
v[5] = V( "gammaU" );									// unemployment sensitivity
v[6] = VLS( LABMKTL1, "Ue", 1 );						// unemployment rate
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


EQUATION( "GbailB" )
/*
Total government bailout funds to banking sector
*/

V( "NWb" );												// make sure it is updated

RESULT( SUM( "_GbailB" ) )								// sum-up banks bailouts


EQUATION( "NWb" )
/*
Total banking sector net worth (liquid assets)
*/
RESULT( SUM( "_NWb" ) )									// sum-up banks net worth


EQUATION( "banksWgtd" )
/*
Updates the table of market share cumulative weights, used by firms when 
choosing a bank
*/

h = V( "B" );											// number of banks

for ( i = 0; i < h; ++i )								// clear vector
	WRITE_1A_COUNTRYS( PARENT, banksWgtd, i, 1 );

// add-up market share
i = 0;													// bank index in array
v[0] = v[1] = 0;										// cumulative market share
CYCLE( cur, "Bank" )
{
	v[1] += v[2] = max( VS( cur, "_fd" ), 0 );
	WRITE_1A_COUNTRYS( PARENT, banksWgtd, i++, v[2] );
}

// rescale the shares to 1 (just in case) and accumulate them
for ( j = 0; j < i; ++j )
{
	v[0] += V_1A_COUNTRYS( PARENT, banksWgtd, j ) / v[1];
	WRITE_1A_COUNTRYS( PARENT, banksWgtd, j, min( v[0], 1 ) );
}

PARAMETER;												// run just once (static)

RESULT( i )


/*============================= DUMMY EQUATIONS ==============================*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "adjBankRank" )
/*
Adjust the pecking order of firms according to the bank creditworthiness ranking.
Also define the credit class for the firms.
*/

struct rank												// rankings for firms
{
	int ID;
	double NWtoS;
	object *firm;
};
function< bool( rank, rank ) > sort_rank = [ ]( rank el1, rank el2 ) 
										   { return el1.NWtoS > el2.NWtoS; };
list< rank > rank1, rank2;

CYCLES( CAPMKTL1, cur, "Firm1" )						// build ranking for sector 1
{
	v[1] = VS( cur, "_NW1leg" );						// net worth
	v[2] = VS( cur, "_S1leg" );							// sales (from legacy)
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank1.push_back( { .ID = ( int ) VS( cur, "_ID1" ), .NWtoS = v[3], .firm = cur } );
}

CYCLES( CONSMKTL1, cur, "Firm2" )						// build ranking for sector 2
{
	v[1] = VS( cur, "_NW2leg" );						// net worth
	v[2] = VS( cur, "_S2leg" );							// sales (from legacy)
	v[3] = ( v[2] > 0 ) ? v[1] / v[2] : v[1];			// net-worth to sales ratio
	rank2.push_back( { .ID = ( int ) VS( cur, "_ID2" ), .NWtoS = v[3], .firm = cur } );
}

// order rankings in descending order
rank1.sort( sort_rank );
rank2.sort( sort_rank );

// recreate firm order lists considering the rankings
EXEC_EXTS( PARENT, KScountry, op1, clear );
EXEC_EXTS( PARENT, KScountry, op2, clear );

i = rank1.size( );										// # of firms in sector 1
j = 0; 													// firm counter
for ( auto itr = rank1.begin( ); itr != rank1.end( ); ++j, ++itr )
{
	EXEC_EXTS( PARENT, KScountry, op1, push_back, itr->ID );
	
	// find the credit class of firm
	k = ( j < i * 0.25 ) ? 1 : ( j < i * 0.5 ) ? 2 : ( j < i * 0.75 ) ? 3 : 4; 
	WRITES( itr->firm, "_qc1", k );						// save credit class
	WRITE_1A_COUNTRYS( PARENT, qc1, itr->ID, k );
}

i = rank2.size( );										// # of firms in sector 2
j = 0; 													// firm counter
for ( auto itr = rank2.begin( ); itr != rank2.end( ); ++j, ++itr )
{
	EXEC_EXTS( PARENT, KScountry, op2, push_back, itr->ID );
	
	// find the credit class of firm
	k = ( j < i * 0.25 ) ? 1 : ( j < i * 0.5 ) ? 2 : ( j < i * 0.75 ) ? 3 : 4; 
	WRITES( itr->firm, "_qc2", k );						// save credit class
	WRITE_1A_COUNTRYS( PARENT, qc2, itr->ID, k );
}

RESULT( t )


EQUATION( "pickBank" )
/*
Pick a bank randomly with probability proportional to the desired market shares
of banks
*/

j = V( "banksWgtd" );									// cumulative m.s. array
double *weight = V_EXTS( PARENT, KScountry, banksWgtd );// banks weights

// see which bank is in the RND position for accumulated market share
// in practice, it draws banks with probability proportional to m.s.
double *bank = upper_bound( weight, weight + j, RND );

// calculate position (index) in the array (same as bank ID - 1)
i = bank - weight + 1;
if ( i > j || i < 1 )									// work-around for errors
	i = j;

RESULT( i )
