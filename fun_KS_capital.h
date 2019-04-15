/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/


EQUATION( "entryExit1" )
/*
Adjusts the objects representing the firms in sector 1 to reflect entry and exit
in the legacy K+S code.
*/

h = V( "F1max" );								// max firms in sector 1

double Deb10ratio = V( "Deb10ratio" );			// bank finance to equity ratio
double Phi3 = V( "Phi3" );						// lower support for NW share
double Phi4 = V( "Phi4" );						// upper support for NW share
double alpha2 = V( "alpha2" );					// lower support for imitation
double beta2 = V( "beta2" );					// upper support for imitation
double x5 = V( "x5" );							// entrant upper advantage
double NW1avg = AVEL( "_NW1", 1 );				// average wealth in sector 1
double AtauMax = MAXL( "_Atau", 1 );			// best machine productivity
double BtauMax = MAXL( "_Btau", 1 );			// best productivity in sector 1

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm1" )							// scan operating firms
{
	int id = VS( cur, "_ID1" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}
	
for ( v[1] = v[2] = k = 0, i = 1; i <= h; ++i )	// scan all potential firms
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ i ] && ( ! DO_EXTS( PARENT, KScountry, ind_op1, i ) || 
						 DO_EXTS( PARENT, KScountry, ind_ee1, i ) ) )
	{
		// account liquidation credit due to public, if any
		v[3] = VS( firmLsd[ i ], "_Deb1" ) - VS( firmLsd[ i ], "_NW1" );
		if ( v[3] < 0 )
			v[2] -= v[3];
		
		// leave supplier lists of sector 2 firms and bank
		DELETE( HOOKS( firmLsd[ i ], BCLIENT ) );
		CYCLES( firmLsd[ i ], cur, "Client" )
			DELETE( HOOKS( cur, BROCH ) );		// delete from client brochure list
			
		DELETE( firmLsd[ i ] );
		opLsd[ i ] = false;
		
		--k;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ i ] && DO_EXTS( PARENT, KScountry, ind_ee1, i ) )
	{
		cur = ADDOBJL( "Firm1", t - 1 );		// add object (recompute in t)
		ADDHOOKS( cur, FIRM1HK );				// add object hooks
		WRITES( cur, "_ID1", i );				// save legacy id
		WRITES( cur, "_t1ent", t );				// save time of entry
		
		// initial net wealth and debt
		v[3] = Phi3 + RND * ( Phi4 - Phi3 );	// draw from U(Phi3,Phi4)
		v[4] = v[3] * NW1avg;					// fraction of average wealth
		v[1] += v[2] * ( 1 - Deb10ratio );		// account public entry equity
		
		WRITELS( cur, "_NW1", v[4], t - 1 );	// initial cash
		WRITELS( cur, "_Deb1", v[4] * Deb10ratio, t - 1 );// capital to borrow
		
		// initial technological conditions (imitation from best firm)
		v[3] = beta( alpha2, beta2 );			// draw from Beta(alpha,beta)
		v[4] = AtauMax * v[3] * ( 1 + x5 );		// fraction of top firm
		v[5] = beta( alpha2, beta2 );			// draw from Beta(alpha,beta)
		v[6] = BtauMax * v[5] * ( 1 + x5 );		// fraction of top firm
		
		WRITELS( cur, "_Atau", v[4], t - 1 );
		WRITELS( cur, "_Btau", v[6], t - 1 );
		
		// select associated bank
		j = VS( FINMKTL1, "pickBank" );			// draw bank
		cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, j );// bank object
		WRITES( cur, "_bank1", j );
		WRITE_HOOKS( cur, BANK, cur1 );
		WRITE_1A_COUNTRYS( PARENT, bank1, i, j );
		
		cur2 = ADDOBJS( cur1, "Client1" );		// add to bank client list
		ADDHOOKS( cur2, CLIENTBHK );
		WRITES( cur2, "_IDc1", i );				// update object
		WRITE_HOOKS( cur2, FIRM1, cur );		// pointer back to client
		WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
		
		// remove empty client instance
		cur3 = SEARCHS( cur, "Client" );
		DELETE( cur3 );
	
		++k;
	}
}

INCRS( PARENT, "cEntry", v[1] );				// account equity cost of entry
INCRS( PARENT, "cExit", v[2] );					// account exit credits

RESULT( k )


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A1" )
/*
Productivity of capital-good sector
*/
RESULT( V( "Q1e" ) / ( V( "L1" ) * V( "m1" ) ) )


EQUATION( "Div1" )
/*
Total dividends paid by firms in capital-good sector
*/

V( "Tax1" );									// ensure dividends are computed

RESULT( SUM( "_Div1" ) )


EQUATION( "F1" )
/*
Number of firms in capital-good sector.
Seeds turbo search for capital-good firms.
*/

i = COUNT( "Firm1" );							// count existing firms
INIT_TSEARCHT( "Firm1", i );					// prepare turbo search (indexing)

RESULT( i )


EQUATION( "PPI" )
/*
Producer price index
*/
RESULT( WHTAVE( "_p1", "_f1" ) )


EQUATION( "Tax1" )
/*
Total taxes paid by firms in capital-good sector
*/
RESULT( SUM( "_Tax1" ) )


/*============================= DUMMY EQUATIONS ==============================*/


/*========================== SUPPORT LSD FUNCTIONS ===========================*/
