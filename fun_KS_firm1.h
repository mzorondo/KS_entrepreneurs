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
	k = V( "F1" );							// number of firms in sector 1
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


EQUATION( "_RD" )
/*
R&D expenditure of firm in capital-good sector
*/

v[1] = VS( PARENT, "nu" );						// rate of RD expenditure
v[2] = VL( "_S1leg", 1 );						// sales in previous period

if ( v[2] > 0 )
	v[0] = v[1] * v[2];
else											// no sales
	if ( V( "_t1ent" ) == t )
	{	// entrant expected unit cost
		v[3] = VLS( PARENT, "w1avg", 1 ) /  VL( "_Btau", 1 ) / VS( PARENT, "m1" );
		v[4] = ( 1 + VS( PARENT, "mu1" ) ) * v[3];	// expected price
		
		// entrant expect selling one machine per potential client
		v[0] = v[1] * V( "_NC" ) * v[4];	
	}
	else
		v[0] = CURRENT;							// incumbent keep current expend.

RESULT( v[0] )


EQUATION( "_p1" )
/*
Price of good of firm in capital-good sector
*/

RESULT( ( 1 + VS( PARENT, "mu1" ) ) * V( "_c1" ) )


EQUATION_DUMMY( "_Btau", "" )
/*
Productivity of labor in producing the current vintage of machines.
Updated in '_Atau'.
*/


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "_HC" )
/*
Number of historical client firms from consumer-good sector.
Also removes old, non-buying clients.
*/

j = V( "_ID1" );								// current firm ID

i = 0;											// client counter
CYCLE_SAFE( cur, "Client" )						// remove old clients
	if ( HOOKS( cur, BROCH ) != NULL )
	{
		if ( VS( cur, "_tSel" ) < t - 1 )		// last selection is old?
		{
			DELETE( HOOKS( cur, BROCH ) );		// remove supplier entry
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

firmMapT firms = V_EXTS( GRANDPARENT, KScountry, firms2map );// list with all firms
h = firms.size( );								// number of firms in sector 2
k = V( "_HC" );									// number of historical clients
j = V( "_ID1" );								// current firm ID
v[1] = VS( PARENT, "gamma" );					// new customer share
v[2] = VS( PARENT, "F1" );						// firms in sector 1

CYCLE( cur, "Client" )							// remove historical clients
	firms.erase( ( int ) VS( cur, "IDc" ) );
	
i = ceil( v[1] * k );							// new clients in period
i = v[0] = min( max( i, 1 ), min( h - k, firms.size( ) ) );// between [1, F2 - HC]

v[3] = max( 1, ceil( h / v[2] ) );				// firm fair share

if ( k + i < v[3] )								// ensure at least fair share
	i = v[0] = v[3] - k;

// build vector of all target firms (not yet clients)
vector < firmPairT > targets( firms.begin( ), firms.end( ) );

// draw new clients from target list, updating the list after each draw
for ( ; i > 0; --i )
{
	h = uniform_int( 0, targets.size( ) - 1 );	// draw a index in the list
	firmPairT client = targets[ h ];			// retrieve drawn map pair
	targets.erase( targets.begin( ) + h );		// remove drawn firm from list

	cur1 = ADDOBJ( "Client" );					// add object to new client
	ADDHOOKS( cur1, CLIENTHK );					// add object hooks
	WRITES( cur1, "IDc", client.first );		// update client ID
	WRITES( cur1, "_tSel", t );					// update selection time
	WRITE_HOOKS( cur1, FIRM2, client.second );	// and object pointer to client

	cur2 = ADDOBJS( client.second, "Brochure" );// add brochure to client
	ADDHOOKS( cur2, BROCHHK );
	WRITES( cur2, "IDs", j );					// update supplier ID
	WRITE_HOOKS( cur2, FIRM1, p );				// and pointer to supplier
	WRITE_HOOKS( cur2, CLIENT, cur1 );			// pointer to supplier client list
	WRITE_HOOKS( cur1, BROCH, cur2 );			// pointer to client brochure list
}

RESULT( v[0] )


EQUATION( "_Tax1" )
/*
Total tax paid by firm in capital-good sector
*/
RESULT( 0 )


EQUATION( "_c1" )
/*
Unit cost of production (1 machine) of firm in capital-good sector.
Use sectoral average (pool of sector 1 workers).
*/

RESULT( VLS( PARENT, "w1avg", 1 ) / V( "_Btau" ) / VS( PARENT, "m1" ) )
