/******************************************************************************

	SUPPORT C FUNCTIONS
	-------------------

	Pure C support functions used in the objects in the K+S LSD model are 
	coded below.
 
 ******************************************************************************/

/*================== LABOR SUPPLY (L2) SUPPORT C FUNCTIONS ===================*/

// support function to update worker after machine vintage change
void update_worker_vintage( object *worker, int sec, object *firm )
{
	bool employed = true;
	double sV;
	object *vint, *wrk;
	
	// if already has a bridge object, destroy it first
	if ( HOOKS( worker, FWRK ) != NULL )
	{
		DELETE( HOOKS( worker, FWRK ) );
		WRITE_HOOKS( worker, FWRK, NULL );
	}
	
	// then handle the case at hand, setting vintage and bridge objects
	if ( sec < 2 )								// unemployed or sector 1?
	{
		vint = NULL;							// no vintage in use
		sV = VS( worker->up, "sigma" );			// public skills
		
		if ( sec == 1 )
		{
			// add bridge objects between 'Wrk1' (in Capital) to 'Worker' objects
			wrk = ADDOBJS( firm, "Wrk1" );
			WRITES( wrk, "_IDw1", VS( worker, "_ID" ) );
		}
	}
	else
	{
		int flagWorkerLBU = VS( worker->up->up, "flagWorkerLBU" );
		vint = HOOKS( firm, TOPVINT );			// top vintage
		
		if ( flagWorkerLBU != 0 && flagWorkerLBU != 2 )
		{
			// start with the vintage-specific public skills
			int IDvint = VS( vint, "_IDvint" );		// vintage ID
			sV = V_EXTS( worker->up->up, country, vintProd[ IDvint ].sVp );
		}
		else
			sV = 1;
		
		// add bridge-objects between 'Wrk1'/'Wrk2' (in firms) to 'Worker' objects
		wrk = ADDOBJS( HOOKS( firm, TOPVINT ), "Wrk2" );
		WRITES( wrk, "_IDw2", VS( worker, "_ID" ) );// register ID
	}
	
	if ( sec > 0 )
	{
		ADDHOOKS( wrk, FWRKHK );
		WRITE_HOOKS( wrk, WORKER, worker );		// pointer to worker from firm
		WRITE_HOOKS( worker, FWRK, wrk );		// pointer to firm from worker
	}
	
	WRITE_HOOKS( worker, VINT, vint );
	WRITES( worker, "_sV", sV );
	WRITES( worker, "_CQ", 0 );					// no production yet
}


// support function to update a worker after hiring
void hire_worker( object *worker, int sec, object *firm, double wage )
{
	WRITES( worker, "_employed", sec );
	WRITES( worker, "_Te", 0 );
	WRITES( worker, "_w", wage );	
	
	if ( sec == 2 )
		WRITE_HOOKS( worker, EMPL, firm );		// save pointer to firm in sec 2
	else
		WRITE_HOOKS( worker, EMPL, NULL );		// no pointer to firm

	update_worker_vintage( worker, sec, firm );	// set current vintage
}


// support function to update a worker after firing
void fire_worker( object *worker )
{
	WRITES( worker, "_employed", 0 );			// register fire
	WRITES( worker, "_Te", 0 );
	RECALCS( worker, "_w" );					// recalc. wage if already done
	
	WRITE_HOOKS( worker, EMPL, NULL );
	
	update_worker_vintage( worker, 0, NULL );	// reset current vintage
}


// support function to perform worker quitting from current firm
void quit_worker( object *worker )
{
	setT::iterator it;
	
	int k = VS( worker->up, "Lscale" );			// labor scaling
	
	if ( VS( worker, "_employed" ) == 1 )		// sector 1?
		INCRS( V_EXTS( worker->up->up, country, capSec ), "quits1", k );
	else										// no: assume sector 2
		INCRS( HOOKS( worker, EMPL ), "_quits2", k );
	
	fire_worker( worker );						// register fire
}


/*=================== FIRM LEVEL (L2) SUPPORT C FUNCTIONS ===================*/

// support functions for equation '_Tax1'
void update_debt1( object *firm, double desired, double loan )
{
	INCRS( firm, "_Deb1", loan );				// increment firm's debt stock
	
	if ( loan > 0 )								// ignore loan repayment
		WRITES( firm, "_cred1c", desired - loan );// credit constraint
	
	object *cur = HOOKS( firm, BANK );			// firm's bank
	double TC1free = VS( cur, "_TC1free" );		// available credit at firm's bank
	
	// if credit limit active, adjust bank's available credit
	if ( TC1free > -0.1 )
		WRITES( cur, "_TC1free", max( TC1free - loan, 0 ) );
}


// support functions for equations '_Q2', '_EI', '_SI', '_Tax2'
void update_debt2( object *firm, double desired, double loan )
{
	INCRS( firm, "_Deb2", loan );				// increment firm's debt stock
	
	if ( loan > 0 )								// ignore loan repayment
		WRITES( firm, "_cred2c", desired - loan );// credit constraint
	
	object *cur = HOOKS( firm, BANK );			// firm's bank
	double TC2free = VS( cur, "_TC2free" );		// available credit at firm's bank
	
	// if credit limit active, adjust bank's available credit
	if ( TC2free > -0.1 )
		WRITES( cur, "_TC2free", max( TC2free - loan, 0 ) );
}


void send_order( object *firm, int nMach )
{
	// find firm entry on supplier client list
	object *cur = HOOKS( HOOKS( firm, SUPPL ), CLIENT );
	
	int k = VS( cur, "_tOrd" );					// last order time
	
	if ( k < t )								// if first order in period
	{
		WRITES( cur, "_nOrd", nMach );			// set new order size
		WRITES( cur, "_tOrd", t );				// set order time
		WRITES( cur, "_nCan", 0 );				// no machine canceled yet
	}
	else
		INCRS( cur, "_nOrd", nMach );			// increase existing order size
}


// support function for functions 'order_offers' and 'order_workers'
void shuffle_list( setT *list )
{
	if ( list->size() == 0 )					// prevent empty lists
		return;
		
	// make a copy of the workers list into a vector 
	vector < setElem > temp( list->size() );
	copy( list->begin(), list->end(), temp.begin() );
	
	// shuffle firms to choose hiring order
	random_shuffle( temp.begin(), temp.end() );
	
	// and copy it back to a list
	copy( temp.begin(), temp.end(), list->begin() );
}


// support function for equation 'hires2'
void order_offers( int order, setT *offers )
{
	int i;
	setT noWorker;
	setT::iterator it;
	
	if ( order == 2 || order == 3 )				// no worker firms priority?
	{
		offers->sort( ascend2 );				// sort by number of workers
		// find first firm with employers
		for ( i = 0, it = offers->begin(); 
			  it->attr2 == 0 && it != offers->end(); ++i, ++it );
		if ( i > 0 && it != offers->end() )		// at least one no worker firm?
			// move no worker firm(s) to separate list
			noWorker.splice( noWorker.begin(), *offers, offers->begin(), it );
	}

	switch( order )
	{
		default:
		case 0:									// random order
			shuffle_list( offers );
			break;
		case 1:									// higher offers first
			offers->sort( descend1 );			// sort by higher offers first
			break;
		case 2:									// no worker first + random
			
			shuffle_list( & noWorker );			// shuffle noWorker firm(s)
			shuffle_list( offers );				// shuffle the rest of the list
			// insert the shuffled list of no worker firm(s) at the beginning
			offers->splice( offers->begin(), noWorker, 
							noWorker.begin(), noWorker.end() );
			break;
		case 3:									// no worker first + higher off.
			noWorker.sort( descend1 );			// sort noWorker firm(s)
			offers->sort( descend1 );			// sort the rest of the list
			// insert the shuffled list of no worker firm(s) at the beginning
			offers->splice( offers->begin(), noWorker, 
							noWorker.begin(), noWorker.end() );
	}
}


// support functions for dealing with worker bridges and lists

#define MODE_ALL 1								// fire all workers
#define MODE_ADJ 2								// fire only for adjustment
#define MODE_PBACK 3							// fire negative paybacks
#define MODE_IPROT 4							// fire non protected workers
#define MODE_EXIT 5								// fire all when firm exiting

#define OBJ_WRK1 0								// operate on sector 1 workers
#define OBJ_WRK2 1								// operate on sector 2 workers
#define OBJ_APPL1 2								// operate on sector 1 applicants
#define OBJ_APPL2 3								// operate on sector 2 applicants

const char *wrkName[ ] = { "Wrk1", "Wrk2", "Appl1", "Appl2" }, 
		   *wName[ ] = { "_w1", "_w2", "_wR1", "_wR2" }, 
		   *sName[ ] = { "_s1", "_s2", "_sO1", "_sO2" }, 
		   *wsName[ ] = { "_pb1", "_pb2", "_pbO1", "_pbO2" }, 
		   *TeName[ ] = { "_Te1", "_Te2", "_TeO1", "_TeO2" }, 
		   *rndName[ ] = { "_rnd1", "_rnd2", "_rnd1a", "_rnd2a" };		

// update workers attributes in firm's worker bridge object instances
void update_workers( int obj, object *firm, setT *workers )
{
	double w, s;
	object *wrk, *worker;
	
	CYCLES( firm, wrk, wrkName[ obj ] )
	{
		worker = HOOKS( wrk, WORKER );			// pointer to current worker
		w = VS( worker, "_w" );
		s = VLS( worker, "_s", 1 );
		
		WRITES( wrk, wName[ obj ], w );			// copy attributes to bridge obj
		WRITES( wrk, sName[ obj ], s );
		WRITES( wrk, wsName[ obj ], w / s );
		WRITES( wrk, TeName[ obj ], VLS( worker, "_Te", 1 ) );
		WRITES( wrk, rndName[ obj ], RND );		// random value for sorting
	}

//////////////// TO REMOVE ///////////////
if ( obj > 1 )
	for ( setT::iterator it = workers->begin( ); it != workers->end( ); ++it )
	{
		w = VS( it->ptr, "_w" );
		s = VLS( it->ptr, "_s", 1 );
		
		it->attr1 = w;							// save wage,
		it->attr2 = s;							// compound skills,
		it->attr3 = w / s;						// payback,
		it->attr4 = VLS( it->ptr, "_Te", 1 );	// and time in job to list
	}
//////////////////////////////////////////
}


// order workers in firm's worker bridge object instances
void order_workers( int order, int obj, object *firm, setT *workers )
{
	char key[ 6 ], dir[ 5 ];
	
	switch ( order )
	{
		default:
		case 0:									// random order
			strcpy( key, rndName[ obj ] );
			strcpy( dir, "UP" );
			shuffle_list( workers );
			break;
		case 1:									// higher wage first order
			strcpy( key, wName[ obj ] );
			strcpy( dir, "DOWN" );
			workers->sort( descend1 );
			break;
		case 2:									// lower wage first order
			strcpy( key, wName[ obj ] );
			strcpy( dir, "UP" );
			workers->sort( ascend1 );
			break;
		case 3:									// higher skills first order
			strcpy( key, sName[ obj ] );
			strcpy( dir, "DOWN" );
			workers->sort( descend2 );
			break;
		case 4:									// lower skills first order
			strcpy( key, sName[ obj ] );
			strcpy( dir, "UP" );
			workers->sort( ascend2 );
			break;
		case 5: 								// higher payback first order
			strcpy( key, wsName[ obj ] );
			strcpy( dir, "DOWN" );
			workers->sort( descend3 );
			break;
		case 6: 								// lower payback first order
			strcpy( key, wsName[ obj ] );
			strcpy( dir, "UP" );
			workers->sort( ascend3 );
			break;
		case 7:									// old hires first order
			strcpy( key, TeName[ obj ] );
			strcpy( dir, "DOWN" );
			workers->sort( descend4 );
			break;
		case 8:									// recent hires first order
			strcpy( key, TeName[ obj ] );
			strcpy( dir, "UP" );
			workers->sort( ascend4 );
			break;
	}
	
//////////////// TO REMOVE ///////////////
if ( obj < 2 )
//////////////////////////////////////////
	SORTS( firm, wrkName[ obj ], key, dir );	// sort the bridge objects
}


// update workers attributes in firm' worker list
void create_worker_list( int order, object *firm, setT *workers )
{
	double w, s;
	object *vint, *wrk, *worker;
	
	// copy all workers data to the list
	CYCLES( firm, vint, "Vint" )
		CYCLES( vint, wrk, "Wrk2" )
		{
			worker = HOOKS( wrk, WORKER );		// pointer to current worker
			w = VS( worker, "_w" );
			s = VLS( worker, "_s", 1 );
			
			const setElem e = { .ID = ( int ) VS( worker, "_ID" ), .ptr = worker, 
								.attr1 = w, .attr2 = s, .attr3 = w / s,
								.attr4 = VLS( worker, "_Te", 1 ) };
			
			workers->push_back( e );			// copy data to disk
		}

	// sort list
	switch ( order )
	{
		default:
		case 0:									// random order
			shuffle_list( workers );
			break;
		case 1:									// higher wage first order
			workers->sort( descend1 );
			break;
		case 2:									// lower wage first order
			workers->sort( ascend1 );
			break;
		case 3:									// higher skills first order
			workers->sort( descend2 );
			break;
		case 4:									// lower skills first order
			workers->sort( ascend2 );
			break;
		case 5: 								// higher payback first order
			workers->sort( descend3 );
			break;
		case 6: 								// lower payback first order
			workers->sort( ascend3 );
			break;
		case 7:									// old hires first order
			workers->sort( descend4 );
			break;
		case 8:									// recent hires first order
			workers->sort( ascend4 );
			break;
	}
}


// realize firing for firm in sector 2
double fire_workers( object *firm, int mode, double xsCap, double *redCap )
{
	setT workers;								// ranked list of workers
	
	object *cnt = firm->up->up;				// pointers to objects
	object *lab = V_EXTS( cnt, country, labSup );
	
	int i = 0;									// fired workers counter
	*redCap = 0;								// reduced capacity accumulator
	xsCap *= 1 - VS( lab, "theta" );			// create slack (extra workers)
	int Tp = VS( lab, "Tp" );					// time for protected workers
	
	// order workers to fire according firm preference
	int fOrder = VS( firm, "_postChg" ) ? VS( cnt, "flagFireOrder2Chg" ) : 
										  VS( cnt, "flagFireOrder2" );
	if ( mode == MODE_PBACK )					// explicit payback firing?
		fOrder = 0;								// ignore order set
		
	// create sorted list of workers according to the chosen attributes
	create_worker_list( fOrder, firm, & workers );
	
	// check firing worker by worker: firm desired adjustments
	for ( setT::iterator it = workers.begin( ); it != workers.end( ); ++it )
	{
		bool fire = false;

		// contract not finished and firm not exiting market?
		if ( it->attr4 + 1 < VS( it->ptr, "_Tc" ) && mode != MODE_EXIT )
			continue;						// go to next worker
			
		switch ( mode )							// handle different modes
		{
			case MODE_ALL:						// fire all workers
			case MODE_EXIT:						// firm exiting market
				fire = true;					// simply fire
				break;
			case MODE_IPROT:					// fire only unprotected
				if ( *redCap < xsCap )			// not enough fires?
				{
					if ( it->attr4 + 1 <= Tp )	// is worker yet unprotected
						fire = true;
				}
				else
					goto done;
				break;
			case MODE_PBACK:					// fire negative paybacks
				// negative payback (attrib.) or required labor reduction
				if ( it->attr3 < 0 )
					fire = true;
				// no 'break' here, even if payback is positive, fire if excess
			case MODE_ADJ:						// fire only for adjustment
				if ( *redCap < xsCap )			// not enough fires?
					fire = true;
				else
					goto done;
				break;
			default:							// all other cases: do nothing
				goto done;
		}

		if ( fire )								// if marked, process firing
		{
			fire_worker( it->ptr );				// register fire
			*redCap += VLS( it->ptr, "_Qp", 1 );// potential fired capacity
			++i;								// scaled equivalent fires
		}
	}

	done:
	return i * VS( lab, "Lscale" );
}
