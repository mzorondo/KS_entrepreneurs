/******************************************************************************

	CAPITAL-GOODS MARKET OBJECT EQUATIONS
	-------------------------------------

	Equations that are specific to the capital-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "F1" )
/*
Number of firms in capital-good sector.
Seeds turbo search for capital-good firms.
*/

i = COUNT( "Firm1" );							// count existing firms
INIT_TSEARCHT( "Firm1", i );					// prepare turbo search (indexing)

RESULT( i )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "adjFirms1" )
/*
Adjusts the objects representing the firms in sector 1 to reflect entry and exit
in the legacy K+S code.
*/

h = V( "F1max" );								// max firms in sector 1

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm1" )							// scan operating firms
{
	int id = VS( cur, "_ID1" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}
	
for ( k = 0, i = 1; i <= h; ++i )				// scan all potential firms
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ i ] && ( ! DO_EXTS( PARENT, KScountry, ind_op1, i ) || 
						 DO_EXTS( PARENT, KScountry, ind_ee1, i ) ) )
	{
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
		
		WRITELS( cur, "_Atau", DO_EXTS( PARENT, KScountry, B1, i ), t - 1 );
		WRITELS( cur, "_Btau", DO_EXTS( PARENT, KScountry, A1, i ), t - 1 );
		
		// select associated bank
		j = VS( FINMKTL1, "pickBank" );			// draw bank
		cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, j );// bank object
		WRITES( cur, "_bank1", j );
		WRITE_HOOKS( cur, BANK, cur1 );
		WRITE_1A_COUNTRYS( PARENT, bank1, i, j );
		
		cur2 = ADDOBJS( cur1, "Client1" );		// add to bank client list
		ADDHOOKS( cur2, CLIENTBHK );
		WRITES( cur2, "IDc1", i );				// update object
		WRITE_HOOKS( cur2, FIRM1, cur );		// pointer back to client
		WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
		
		// remove empty client instance
		cur3 = SEARCHS( cur, "Client" );
		DELETE( cur3 );
	
		++k;
	}
}

RESULT( k )
