/******************************************************************************

	CONSUMER-GOODS MARKET OBJECT EQUATIONS
	--------------------------------------

	Equations that are specific to the consumer-goods market objects in the 
	K+S LSD model are coded below.
 
 ******************************************************************************/

/*============================== KEY EQUATIONS ===============================*/


EQUATION( "D2" )
/*
Demand fulfilled by firms in consumption-good sector
*/

////////////// DEMAND ALLOCATION CODE ////////////////

WRITE( "D2p", V( "_D2pLeg" ) )

RESULT( V( "_D2leg" ) )


EQUATION_DUMMY( "D2p", "D2" )
/*
Potential demand received by firms in consumption-good sector
*/


/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "A2" )
/*
Productivity of consumption-good sector
*/
RESULT( V( "Q2e" ) / V( "L2" ) )


EQUATION( "Kavg" )
/*
Average capital stock of firm in consumption-good sector
*/
RESULT( AVE( "_K" ) )


/*========================== SUPPORT LSD FUNCTIONS ===========================*/

EQUATION( "adjFirms2" )
/*
Adjusts the objects representing the firms in sector 2 to reflect entry and exit
in the legacy K+S code
*/

h = V( "F2max" );								// max firms in sector 2

double mu20 = VS( PARENT, "mu20" );				// initial mark-up in sector 2
double m2 = VS( PARENT, "m2" );					// machine output per period
double NW20 = VS( PARENT, "NW20" );				// average initial capital
double Deb20ratio = VS( PARENT, "Deb20ratio" );	// bank finance to equity ratio
double Phi1 = VS( PARENT, "Phi1" );				// lower support for K share
double Phi2 = VS( PARENT, "Phi2" );				// upper support for K share
double iota = VS( PARENT, "iota" );				// desired inventories factor
double Kavg = VLS( PARENT, "Kavg", 1 );			// average capital in sector 2
double w2avg = VLS( PARENT, "w2avg", 1 );		// average wage in sector 2
double PPIleg = VLS( CAPMKTL1, "PPIleg", 1 );	// producer price index
double PPI0 = ( 1 + VS( CAPMKTL1, "mu1" ) ) / VS( CAPMKTL1, "m1" );// initial PPI

vector < bool > opLsd( h + 1, false );			// vector w/ firms' status
vector < object * > firmLsd( h + 1, NULL );		// vector w/ firms' objects

CYCLE( cur, "Firm2" )							// scan operating firms
{
	int id = VS( cur, "_ID2" );					// firm id in legacy K+S
	opLsd[ id  ] = true;						// register operating in LSD
	firmLsd[ id ] = cur;						// save pointer to it
}

// scan all potential firms
for ( k = v[1] = v[2] = v[3] = 0, j = 1; j <= h; ++j )
{
	// remove firm object for non-existing or entering firm
	if ( opLsd[ j ] && ( ! DO_EXTS( PARENT, KScountry, ind_op2, j ) || 
						 DO_EXTS( PARENT, KScountry, ind_ee2, j ) ) )
	{
		// first fire all workers
		v[1] += fire_workers( firmLsd[ j ], MODE_EXIT, 0, &v[2] );
		v[2] += VS( firmLsd[ j ], "_quits2" );	// account quits
		
		// leave customer lists of sector 1 firms and bank
		DELETE( HOOKS( firmLsd[ j ], BCLIENT ) );
		CYCLES( firmLsd[ j ], cur, "Brochure" )
			DELETE( HOOKS( cur, CLIENT ) );		// delete from supplier client list
			
		WRITES( firmLsd[ j ], "_life2cycle", 3 );// mark as exiting firm
		
		// update firm map before removing LSD object and 
		EXEC_EXTS( PARENT, KScountry, firms2map, erase, VS( firmLsd[ j ], "_ID2" ) );
		DELETE( firmLsd[ j ] );

		opLsd[ j ] = false;
		
		--k;
	}
	
	// add firm object for entering firm
	if ( ! opLsd[ j ] && DO_EXTS( PARENT, KScountry, ind_ee2, j ) )
	{
		cur = ADDOBJL( "Firm2", t - 1 );		// add object (recompute in t)
		ADDHOOKS( cur, FIRM2HK );				// add object hooks
		ADDEXTS( cur, extFirm2 );				// allocate extended data
		
		WRITES( cur, "_ID2", j );				// save legacy id
		WRITES( cur, "_t2ent", t );				// save time of entry
		WRITES( cur, "_life2cycle", 0 );		// mark as pre-operational firm
		WRITELS( cur, "_mu2", mu20, t - 1 );
		WRITELS( cur, "_A2", VL( "A2", 1 ), t - 1 );
		
		// set past demand perceived to form expectations
		v[4] = VS( PARENT, "u" ) * DO_EXTS( PARENT, KScountry, Ke, j );
		for ( i = 0; i <= 4; ++i )
		{
			WRITELLS( cur, "_D2", v[4], t, i );
			WRITELLS( cur, "_D2p", v[4], t, i );
		}
		
		// select associated bank
		i = VS( FINMKTL1, "pickBank" );			// draw bank
		cur1 = V_1A_COUNTRYS ( PARENT, banksPtr, i );// bank object
		WRITES( cur, "_bank2", i );
		WRITE_HOOKS( cur, BANK, cur1 );
		WRITE_1A_COUNTRYS( PARENT, bank2, j, i );
		
		cur2 = ADDOBJS( cur1, "Client2" );		// add to bank client list
		ADDHOOKS( cur2, CLIENTBHK );
		WRITES( cur2, "IDc2", j );				// update object
		WRITE_HOOKS( cur2, FIRM2, cur );		// pointer back to client
		WRITE_HOOKS( cur, BCLIENT, cur2 );		// pointer to bank client list
		
		// draw current machine supplier
		cur3 = RNDDRAW_FAIRS( CAPMKTL1, "Firm1" );// draw a supplier
		cur4 = ADDOBJS( cur3, "Client" );		// add to supplier client list
		ADDHOOKS( cur4, CLIENTHK );
		WRITES( cur4, "IDc", j );				// update object
		WRITES( cur4, "_tSel", t );
		WRITE_HOOKS( cur4, FIRM2, cur );		// pointer back to client
		
		cur5 = SEARCHS( cur, "Brochure" );		// add to firm brochure list
		ADDHOOKS( cur5, BROCHHK );
		WRITES( cur5, "IDs", VS( cur3, "_ID1" ) );// update object
		WRITE_HOOKS( cur5, FIRM1, cur3 );		// pointer to supplier
		WRITE_HOOKS( cur5, CLIENT, cur4 );		// pointer to supplier client list
		WRITE_HOOKS( cur4, BROCH, cur5 );		// pointer to client brochure list
		WRITE_HOOKS( cur, SUPPLIER, cur5 );		// pointer to current supplier
		
		// define entrant initial free cash (1 period wages or default minimum)
		v[5] = max( ( 1 + iota ) * VS( cur, "_De" ), 0 );// desired production
		v[6] = w2avg / VS( cur3, "_Atau" );		// unit cost
		v[7] = max( v[5] * v[6], NW20 * PPIleg / PPI0 );
		
		// initial net worth allows financing initial capital and pay wages
		v[8] = ceil( Kavg * ( Phi1 + RND * ( Phi2 - Phi1 ) ) / m2 ) * m2;
												// desired capital
		v[9] = VS( cur3, "_p1" ) * v[8] / m2 + v[7];
		
		WRITES( cur, "_Kd", v[8] );				// initial capital desired
		WRITELS( cur, "_NW2", v[9], t - 1 );	// firm initial net worth
		WRITELS( cur, "_Deb2", v[9] * Deb20ratio, t - 1 );// firm initial debt
		v[3] += v[9] * ( 1 - Deb20ratio );		// accumulated equity
	
		++k;
	}
}

// update the firm ID to pointer map table
V( "updFirms2ptr" );

WRITE( "fires2exit", v[1] );					// register fires
WRITE( "quits2exit", v[2] );					// register quits
INCRS( SECSTL1, "eq2acc", v[3] );				// update accumulated equity

RESULT( v[0] )
