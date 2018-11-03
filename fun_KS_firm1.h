/******************************************************************************

	FIRM1 OBJECT EQUATIONS
	----------------------

	Equations that are specific to the Firm1 objects in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/

EQUATION( "_Atau" )
/*
Productivity of the current vintage of machines when employed for production.
Also updates '_Btau'.
*/

v[0] = VL( "_Btau", 1 );					// previous period prod. productivity
v[1] = V( "_RD" );							// R&D expenditure in period
v[2] = VS( PARENT, "xi" );					// share of R&D for innovation
v[3] = VS( PARENT, "zeta1" );				// weight of R&D in innovation prob. 
v[4] = VS( PARENT, "zeta2" );				// weight of R&D in innovation prob. 

// innovation process
v[5] = 1 - exp( - v[3] * v[2] * v[1] );		// innovation success probability

if ( bernoulli( v[5] ) )					// innovation succeeded?
{
	v[6] = VS( PARENT, "x1inf" );			// lower beta draw support (innov.) 
	v[7] = VS( PARENT, "x1sup" );			// upper beta draw support (innov.) 
	v[8] = VS( PARENT, "alpha1" );			// beta distribution alpha parameter
	v[9] = VS( PARENT, "beta1" );			// beta distribution beta parameter
	
	// new final productivity (A) from innovation
	v[10] = CURRENT * ( 1 + v[6] + beta( v[8], v[9] ) * ( v[7] - v[6] ) );
	
	// new production productivity (B) from innovation
	v[11] = v[0] * ( 1 + v[6] + beta( v[8], v[9] ) * ( v[7] - v[6] ) );
		
	v[12] = v[10] * v[11];					// combined meta-productivity
}
else
	v[10] = v[11] = v[12] = 0;				// innovation failure

// imitation process
v[13] = 1 - exp( - v[4] * ( 1 - v[2] ) * v[1] );	// imitation success probability

if ( bernoulli( v[13] ) )					// imitation succeeded?
{
	k = V( "F1e" );							// number of firms in sector 1
	vector< double > imiProb( k );			// create vector for tech distance
	v[14] = i = 0;							// inverse distance/firm accumulators	
	CYCLES( PARENT, cur, "Firm1" )			// first run: absolute inv. distance
		if ( cur == p )
			imiProb[ i++ ] = 0;
		else
		{
			v[15] = sqrt( pow( VLS( cur, "_Btau", 1 ) - v[0], 2 ) +
						  pow( VLS( cur, "_Atau", 1 ) - CURRENT, 2 ) );
			v[14] += imiProb[ i++ ] = ( v[15] > 0 ) ? 1 / v[15] : 0;
		}

	if ( v[14] > 0 )
	{
		v[16] = i = 0;						// probabilities/firm accumulators
		CYCLES( PARENT, cur, "Firm1" )		// 2nd run: cumulative imit. prob.
		{
			v[16] += imiProb[ i ] / v[14];	// normalize to add up to 1
			imiProb[ i++ ] = v[16];
		}
			
		// draw a firm to imitate according to the distance probabilities
		j = upper_bound( imiProb.begin( ), imiProb.end( ), RND ) - imiProb.begin( );
		
		if ( j < k )							// at least one firm reachable?
		{
			cur = TSEARCHS( PARENT, "Firm1", j + 1 );	// get pointer to firm
			
			v[17] = VLS( cur, "_Atau", 1 );		// get imitated firm productivities
			v[18] = VLS( cur, "_Btau", 1 );
			v[19] = v[17] * v[18];
		}
		else
			v[17] = v[18] = v[19] = 0;			// imitation failure
	}
	else
		v[17] = v[18] = v[19] = 0;				// imitation failure
}
else
	v[17] = v[18] = v[19] = 0;					// imitation failure

// select the best option between the three options
v[20] = CURRENT;							// current machine productivities
v[21] = v[0];
v[22] = v[20] * v[21];

if ( v[12] > v[22] || v[19] > v[22] )		// superior meta-productivity found?
{
	if ( v[12] > v[18] )					// pick the best between innov./imit.
	{
		v[20] = v[10];
		v[21] = v[11];
	}
	else
	{
		v[20] = v[17];
		v[21] = v[18];
	}
}

WRITE( "_Btau", v[21] );					// update _Btau here

RESULT( v[20] )


EQUATION_DUMMY( "_Btau", "_Atau" )
/*
Productivity of labor in producing the current vintage of machines.
Updated in '_Atau'.
*/


EQUATION( "_p1" )
/*
Price of good of firm in capital-good sector
*/

RESULT( ( 1 + VS( PARENT, "mu1" ) ) * V( "_c1" ) )


EQUATION( "_RD" )
/*
R&D expenditure of firm in capital-good sector
*/

RESULT( VS( PARENT, "nu" ) * VL( "_S1", 1 ) )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION_DUMMY( "_qc1", "adjBankRank" )
/*
Credit class of firm in sector 1 (1,2,3,4).
Updated in 'adjBankRank'. 
*/


EQUATION( "_c1" )
/*
Unit cost of production (1 machine) of firm in capital-good sector.
Use sectoral average (pool of sector 1 workers).
*/

RESULT( VS( PARENT, "w1avg" ) / V( "_Btau" ) )


EQUATION( "_W1" )
/*
Total wages paid by firm in sector 1
*/

// total workers in firm after possible shortage
v[0] = round( V( "_LD1d" ) * VS( PARENT, "L1" ) / 
			  ( VS( PARENT, "L1d" ) + VS( PARENT, "L1rd" ) ) );

RESULT( v[0] * VS( PARENT, "w1avg" ) )


EQUATION( "_HC" )
/*
Number of historical client firms from consumer-good sector.
Also removes old, non-buying clients.
*/

j = V( "ID1" );									// current firm ID

i = 0;											// client counter
CYCLE_SAFE( cur, "Client" )						// remove old clients
	if ( cur->hook != NULL )
	{
		if ( VS( cur, "_tSel" ) < t - 1 )		// last selection is old?
		{
			cur1 = SEARCH_CNDS( cur->hook, "IDs", j );	// find own entry
			DELETE( cur1 );						// remove supplier entry
			DELETE( cur );						// remove client entry
		}
		else
			++i;
	}

RESULT( i )


EQUATION( "_NC" )
/*
Number of new client firms in the period.
Also creates the client-supplier connecting objects.
*/

firmMapT firms = V_P_COUNTRYS( GRANDPARENT, firms2map );	// list with all firms
h = firms.size( );								// number of firms in sector 2
k = V( "_HC" );									// number of historical clients
j = V( "ID1" );									// current firm ID
v[1] = VS( PARENT, "gamma" );					// new customer share
v[2] = VS( PARENT, "NC0" );						// initial new clients

CYCLE( cur, "Client" )							// remove historical clients
	firms.erase( ( int ) VS( cur, "IDc" ) );
	
i = ceil( v[1] * k );							// new clients in period
i = v[0] = min( max( i, 1 ), h - k ) ;			// between [1, F2]

if ( k + i < v[2] )								// ensure at least initial client #
	i = v[2] - k;

// build vector of all target firms (not yet clients)
vector < firmPairT > targets( firms.begin( ), firms.end( ) );

// draw new clients from target list, updating the list after each draw
for ( ; i > 0; --i )
{
	h = uniform_int( 0, targets.size( ) - 1 );	// draw a index in the list
	auto client = targets.begin( ) + h;			// retrieve drawn map pair

	cur1 = ADDOBJ( "Client" );					// add object to new client
	WRITES( cur1, "IDc", client->first );		// update client ID
	WRITES( cur1, "_tSel", t );					// update selection time
	cur1->hook = client->second;				// and object pointer

	cur2 = ADDOBJS( client->second, "Supplier" );	// add supplier object to client
	WRITES( cur2, "IDs", j );					// update supplier ID
	cur2->hook = p;								// and object pointer

	targets.erase( client );					// remove drawn firm from list
}

RESULT( v[0] )


/*======================== STATISTICS-ONLY EQUATIONS =========================*/

EQUATION( "_NW1chg" )
/*
Change in net wealth for firm in sector 1
*/

RESULT( V( "_NW1" ) - VL( "_NW1", 1 ) )
