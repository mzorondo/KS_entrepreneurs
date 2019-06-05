/******************************************************************************

	SUPPORT C FUNCTIONS
	-------------------

	Pure C support functions used in the objects in the K+S LSD model are 
	coded below.
 
 ******************************************************************************/

/*====================== FINANCIAL SUPPORT C FUNCTIONS =======================*/

// comparison function for sort method in equation 'cScores'

bool rank_desc_NWtoS( firmRank e1, firmRank e2 ) 
{ 
	return e1.NWtoS > e2.NWtoS; 
}


// update firm debt in equation 'Q1', '_Tax1'

void update_debt1( object *firm, double desired, double loan )
{
	INCRS( firm, "_Deb1", loan );				// increment firm's debt stock

	if ( loan > 0 && desired > loan )			// ignore loan repayment
		INCRS( firm, "_cred1c", desired - loan );// credit constraint
	
	object *bank = HOOKS( firm, BANK );			// firm's bank
	double TC1free = VS( bank, "_TC1free" );	// available credit firm's bank

	// if credit limit active, adjust bank's available credit
	if ( TC1free > -0.1 )
		WRITES( bank, "_TC1free", max( TC1free - loan, 0 ) );
}


// update firm debt in equations '_Q2', '_EI', '_SI', '_Tax2'

void update_debt2( object *firm, double desired, double loan )
{
	INCRS( firm, "_Deb2", loan );				// increment firm's debt stock
	
	if ( loan > 0 && desired > loan )			// ignore loan repayment
		INCRS( firm, "_cred2c", desired - loan );// credit constraint
	
	object *bank = HOOKS( firm, BANK );			// firm's bank
	double TC2free = VS( bank, "_TC2free" );	// available credit at firm's bank
	
	// if credit limit active, adjust bank's available credit
	if ( TC2free > -0.1 )
		WRITES( bank, "_TC2free", max( TC2free - loan, 0 ) );
}


/*================== CAPITAL MANAGEMENT SUPPORT C FUNCTIONS ==================*/

// send new machine order in equations '_EI', '_SI'

void send_order( object *firm, double nMach )
{
	// find firm entry on supplier client list
	object *cli = SHOOKS( HOOKS( firm, SUPPL ) );
	
	if ( VS( cli, "_tOrd" ) < t )				// if first order in period
	{
		WRITES( cli, "_nOrd", nMach );			// set new order size
		WRITES( cli, "_tOrd", t );				// set order time
		WRITES( cli, "_nCan", 0 );				// no machine canceled yet
	}
	else
		INCRS( cli, "_nOrd", nMach );			// increase existing order size
}


// add new vintage to the capital stock of a firm in equation 'K'

void add_vintage( object *firm, double nMach )
{
	double Atau;
	object *vint, *suppl, *wrk;
	
	vint = ADDOBJS( firm, "Vint" );				// create new vintage
	WRITE_SHOOKS( vint, HOOKS( firm, TOPVINT ) );// save previous vintage
	WRITE_HOOKS( firm, TOPVINT, vint );			// save pointer to top vintage
	
	suppl = SHOOKS( HOOKS( firm, SUPPL ) )->up;	// pointer to supplier
	Atau = VS( suppl, "_Atau" );
	WRITES( vint, "_IDvint", VNT( t, VS( suppl, "_ID1" ) ) );// vintage ID
	WRITES( vint, "_Avint", Atau );				// vintage notional productivity
	WRITES( vint, "_AeVint", Atau );			// vintage effective product.
	WRITELS( vint, "_AeVint", Atau, 1 );
	WRITES( vint, "_nVint", nMach );			// number of machines in vintage
	WRITES( vint, "_tVint", t );				// vintage build time
	
	wrk = SEARCHS( vint, "WrkV" );				// remove empty worker object
	DELETE( wrk );
}

// scrap (remove) vintage from capital stock in equation 'K'
// return -1 if last vintage (not removed but shrank to 1 machine)

double scrap_vintage( object *vint )
{
	double RS;
	object *cur;
	
	if ( vint->next != NULL )					// don't remove last vintage
	{
		// move all workers out from this vintage
		CYCLES( vint, cur, "WrkV" )
			WRITE_HOOKS( SHOOKS( cur ), VWRK, NULL );
		
		// remove as previous vintage from next vintage
		if ( SHOOKS( vint->next ) == vint )
			WRITE_SHOOKS( vint->next, NULL );
		
		RS = abs( VS( vint, "_RS" ) );					
		DELETE( vint );							// delete vintage
	}
	else
	{
		RS = -1;								// signal last machine
		WRITES( vint, "_nVint", 1 );			// keep just 1 machine
	}
	
	return RS;
}


/*================== LABOR MANAGEMENT SUPPORT C FUNCTIONS ====================*/

// update a worker after hiring in equations 'hire1', 'hire2'

void hire_worker( object *worker, int sec, object *firm, double wage )
{
	int flagWorkerLBU, ID = VS( worker, "_ID" );
	object *wrk;
	
	WRITES( worker, "_employed", sec );
	WRITES( worker, "_Te", 0 );
	WRITES( worker, "_CQ", 0 );					// no cumulated production yet
	WRITES( worker, "_w", wage );	
	
	flagWorkerLBU = VS( worker->up->up, "flagWorkerLBU" );
	if ( flagWorkerLBU != 0 && flagWorkerLBU != 2 )
		WRITES( worker, "_sV", VS( worker->up, "sigma" ) );// public skills
	else
		WRITES( worker, "_sV", 1 );

	// then handle the case at hand, setting vintage and bridge objects
	if ( sec < 2 )								// unemployed or sector 1?
	{
		wrk = NULL;								// no Firm2 in use
		
		if ( sec == 1 )
		{
			// add bridge object between 'Wrk1' (in Capital) to 'Worker'
			wrk = ADDOBJS( firm, "Wrk1" );
			WRITE_SHOOKS( wrk, worker );		// pointer to worker from firm
			WRITES( wrk, "_IDw1", ID );
		}
	}
	else
	{
		// add bridge-object between 'Wrk2' (in Firm2) to 'Worker'
		wrk = ADDOBJS( firm, "Wrk2" );
		WRITE_SHOOKS( wrk, worker );			// pointer to worker from firm
		WRITES( wrk, "_IDw2", ID );				// register worker ID ID
	}
	
	WRITE_HOOKS( worker, FWRK, wrk );			// pointer to firm from worker
}


// update a worker after firing in equations 'fires1', '_fires2', 'entry2exit', 
// 'quits1', 'retires1', '_quits2', '_retires2' 

void fire_worker( object *worker )
{
	WRITES( worker, "_employed", 0 );			// register fire
	WRITES( worker, "_Te", 0 );
	RECALCS( worker, "_w" );					// recalc. wage if already done
	
	// if already has a bridge object, destroy it first
	if ( HOOKS( worker, FWRK ) != NULL )
	{
		DELETE( HOOKS( worker, FWRK ) );
		WRITE_HOOKS( worker, FWRK, NULL );
		
		// and also destroy vintage bridge object 
		if ( HOOKS( worker, VWRK ) != NULL )
		{
			DELETE( HOOKS( worker, VWRK ) );
			WRITE_HOOKS( worker, VWRK, NULL );
		}
	}
}


// perform worker quitting from current firm in equations 'hires1', 'hires2'

void quit_worker( object *worker )
{
	double Lscale = VS( worker->up, "Lscale" );	// labor scaling
	
	if ( VS( worker, "_employed" ) == 1 )		// sector 1?
		INCRS( V_EXTS( worker->up->up, country, capSec ), "quits1", Lscale );
	else										// no: assume sector 2
		INCRS( HOOKS( worker, FWRK )->up, "_quits2", Lscale );
	
	fire_worker( worker );						// register fire
}


// move worker to a different vintage in equation 'alloc2'

void move_worker( object *worker, object *vint, bool vint_learn )
{
	double sV;
	int IDv;
	object *wrkV;
	
	if ( vint_learn )							// learning-by-vintage mode?
	{											// worker has public skills
		IDv = VS( vint, "_IDvint" );
		sV = V_EXTS( vint->up->up, country, vintProd[ IDv ].sVp );
	}
	else
		sV = 1;
	
	wrkV = ADDOBJS( vint, "WrkV" );				// add worker-bridge object
	WRITE_SHOOKS( wrkV, worker );				// save pointer to work object
	WRITE_HOOKS( worker, VWRK, wrkV );			// register vint. in worker
	
	WRITES( wrkV, "_IDwV", VS( worker, "_ID" ) );
	WRITES( worker, "_sV", sV );				// set vintage skills
	WRITES( worker, "_CQ", 0 );					// no cumulated production yet
}


// order wage offers in equation 'hires2'

bool wo_asc_wrk( wageOffer e1, wageOffer e2 ) { return e1.workers < e2.workers; };
bool wo_desc_off( wageOffer e1, wageOffer e2 ) { return e1.offer > e2.offer; };

void shuffle_offers( woLisT *offers )
{
	// make a copy of the workers list into a vector 
	vector < wageOffer > temp( offers->size( ) );
	copy( offers->begin( ), offers->end( ), temp.begin( ) );
	
	// shuffle firms to choose hiring order
	random_shuffle( temp.begin( ), temp.end( ) );
	
	// and copy it back to a list
	copy( temp.begin( ), temp.end( ), offers->begin( ) );
}

void order_offers( int order, woLisT *offers )
{
	int i;
	woLisT noWorker;
	woLisT::iterator it;
	
	if ( order == 2 || order == 3 )				// no worker firms priority?
	{
		offers->sort( wo_asc_wrk );				// sort by number of workers
		
		// find first firm with employers
		for ( i = 0, it = offers->begin( ); 
			  it->workers == 0 && it != offers->end( ); ++i, ++it );
			  
		if ( i > 0 && it != offers->end( ) )	// at least one no worker firm?
			// move no worker firm(s) to separate list
			noWorker.splice( noWorker.begin( ), *offers, offers->begin( ), it );
	}

	switch( order )
	{
		default:
		case 0:									// random order
			shuffle_offers( offers );
			break;
			
		case 1:									// higher offers first
			offers->sort( wo_desc_off );			// sort by higher offers first
			break;
			
		case 2:									// no worker first + random
			
			shuffle_offers( & noWorker );		// shuffle noWorker firm(s)
			shuffle_offers( offers );			// shuffle the rest of the list
			// insert the shuffled list of no worker firm(s) at the beginning
			offers->splice( offers->begin(), noWorker, 
							noWorker.begin(), noWorker.end() );
			break;
			
		case 3:									// no worker first + higher off.
			noWorker.sort( wo_desc_off );		// sort noWorker firm(s)
			offers->sort( wo_desc_off );		// sort the rest of the list
			// insert the shuffled list of no worker firm(s) at the beginning
			offers->splice( offers->begin( ), noWorker, 
							noWorker.begin( ), noWorker.end( ) );
	}
}


// sort job applications in equations 'hires1', 'hires2'

bool appl_asc_w( application e1, application e2 ) { return e1.w < e2.w; };
bool appl_desc_w( application e1, application e2 ) { return e1.w > e2.w; };
bool appl_asc_s( application e1, application e2 ) { return e1.s < e2.s; };
bool appl_desc_s( application e1, application e2 ) { return e1.s > e2.s; };
bool appl_asc_ws( application e1, application e2 ) { return e1.ws < e2.ws; };
bool appl_desc_ws( application e1, application e2 ) { return e1.ws > e2.ws; };
bool appl_asc_Te( application e1, application e2 ) { return e1.Te < e2.Te; };
bool appl_desc_Te( application e1, application e2 ) { return e1.Te > e2.Te; };

void order_applications( int order, appLisT *appls )
{
	if ( appls->size( ) == 0 )					// prevent empty lists
		return;
				
	vector < application > temp( appls->size( ) );
	
	switch ( order )
	{
		default:
		case 0:									// random order
			// make a copy of list to a vector, shuffle, and copy back
			copy( appls->begin( ), appls->end( ), temp.begin( ) );
			random_shuffle( temp.begin( ), temp.end( ) );
			copy( temp.begin( ), temp.end( ), appls->begin( ) );
			break;
		case 1:									// higher wage first order
			appls->sort( appl_desc_w );
			break;
		case 2:									// lower wage first order
			appls->sort( appl_asc_w );
			break;
		case 3:									// higher skills first order
			appls->sort( appl_desc_s );
			break;
		case 4:									// lower skills first order
			appls->sort( appl_asc_s );
			break;
		case 5: 								// higher payback first order
			appls->sort( appl_desc_ws );
			break;
		case 6: 								// lower payback first order
			appls->sort( appl_asc_ws );
			break;
		case 7:									// old hires first order
			appls->sort( appl_desc_Te );
			break;
		case 8:									// recent hires first order
			appls->sort( appl_asc_Te );
			break;
	}
}


// sort worker bridge objects in equation 'fires1', 'fires2'

#define OBJ_WRK1 0								// operate on sector 1 workers
#define OBJ_WRK2 1								// operate on sector 2 workers

const char *wrkName[ ] = { "Wrk1", "Wrk2" }, 
		   *keyName[ ] = { "_key1", "_key2" };
		   
void order_workers( int order, int obj, object *firm )
{
	char keyN[ 4 ], dir[ 5 ];
	double keyV;
	object *wrk;
	
	switch ( order )							// handle selected sort scheme
	{
		case 0:									// random order
			strcpy( dir, "UP" );
			break;
		case 1:									// higher wage first order
			strcpy( keyN, "_wR" );
			strcpy( dir, "DOWN" );
			break;
		case 2:									// lower wage first order
			strcpy( keyN, "_wR" );
			strcpy( dir, "UP" );
			break;
		case 3:									// higher skills first order
			strcpy( keyN, "_s" );
			strcpy( dir, "DOWN" );
			break;
		case 4:									// lower skills first order
			strcpy( keyN, "_s" );
			strcpy( dir, "UP" );
			break;
		case 5: 								// higher payback first order
			strcpy( dir, "DOWN" );
			break;
		case 6: 								// lower payback first order
			strcpy( dir, "UP" );
			break;
		case 7:									// old hires first order
			strcpy( keyN, "_Te" );
			strcpy( dir, "DOWN" );
			break;
		case 8:									// recent hires first order
			strcpy( keyN, "_Te" );
			strcpy( dir, "UP" );
	}
	
	CYCLES( firm, wrk, wrkName[ obj ] )			// update all employees
	{
		if ( order == 0 )						// random order?
			keyV = RND;
		else
			if ( order == 5 || order == 6 )
				keyV = VS( SHOOKS( wrk ), "_wR" ) /
					   VS( SHOOKS( wrk ), "_s" );
			else
				keyV = VS( SHOOKS( wrk ), keyN );
		
		WRITES( wrk, keyName[ obj ], keyV );	// copy key to bridge obj
	}
	
	SORTS( firm, wrkName[ obj ], keyName[ obj ], dir );// sort the bridge objects
}


// realize firing for firm in equation 'fires2'

#define MODE_ALL 1								// fire all workers
#define MODE_ADJ 2								// fire only for adjustment
#define MODE_PBACK 3							// fire negative paybacks
#define MODE_IPROT 4							// fire non protected workers
#define MODE_EXIT 5								// fire all when firm exiting

double fire_workers( object *firm, int mode, double xsCap, double *redCap )
{
	bool fire;
	int Te;
	object *cyccur, *wrk, *worker;
	
	object *cnt = firm->up->up;					// pointers to objects
	object *lab = V_EXTS( cnt, country, labSup );
	
	int i = 0;									// fired workers counter
	int Tp = VS( lab, "Tp" );					// time for protected workers
	double w2avg = VLS( firm->up, "w2avg", 1 );	// average wage
	double Lscale = VS( lab, "Lscale" );		// labor scale
	
	*redCap = 0;								// reduced capacity accumulator
	xsCap *= 1 - VS( lab, "theta" );			// create slack (extra workers)
	
	// order workers to fire according firm preference
	int fOrder = VS( firm, "_postChg" ) ? VS( cnt, "flagFireOrder2Chg" ) : 
										  VS( cnt, "flagFireOrder2" );
	if ( mode == MODE_PBACK )					// explicit payback firing?
		fOrder = 0;								// ignore order set
		
	// create sorted list of workers according to the chosen attributes
	order_workers( fOrder, OBJ_WRK2, firm );	// sort bridge objects
	
	// check firing worker by worker: firm desired adjustments
	CYCLE_SAFES( firm, wrk, "Wrk2" )
	{
		fire = false;
		worker = SHOOKS( wrk );
		Te = VLS( worker, "_Te", 1 ) + 1;
		
		// contract not finished and firm not exiting market?
		if ( Te < VS( worker, "_Tc" ) && mode != MODE_EXIT )
			continue;							// go to next worker
			
		switch ( mode )							// handle different modes
		{
			case MODE_ALL:						// fire all workers
			case MODE_EXIT:						// firm exiting market
				fire = true;					// simply fire
				break;
				
			case MODE_IPROT:					// fire only unprotected
				// vintage-unallocated worker or not enough fires?
				if ( HOOKS( worker, VWRK ) == NULL || *redCap < xsCap )
				{
					if ( Te <= Tp )				// is worker yet unprotected
						fire = true;
				}
				
				break;
				
			case MODE_PBACK:					// fire negative paybacks
				// insufficient payback
				if ( VS( worker, "_wR" ) / w2avg / VS( worker, "_s" ) > 1 )
					fire = true;
				// no 'break' here, even if payback is ok, fire if excess
				
			case MODE_ADJ:						// fire only for adjustment
				// vintage-unallocated worker or not enough fires?
				if ( HOOKS( worker, VWRK ) == NULL || *redCap < xsCap )
					fire = true;
				
				break;
				
			default:							// all other cases
				// just fire vintage-unallocated workers?
				if ( HOOKS( worker, VWRK ) == NULL )
					fire = true;
		}

		if ( fire )								// if marked, process firing
		{
			fire_worker( worker );				// register fire
			*redCap += VLS( worker, "_Q", 1 ) * Lscale;// pot. fired capacity
			++i;								// scaled equivalent fires
		}
	}

	return i * Lscale;
}


/*======================== GENERAL SUPPORT C FUNCTIONS =======================*/

// calculate the bounded, 4-period-moving-average growth rate of variable
// if lim is zero, there is no bounding

double mov_avg_bound( object *obj, const char *var, double lim )
{
	double prev, g, sum_g;
	int i;
	
	for ( sum_g = i = 0; i < 4; ++i )
	{
		prev = VLS( obj, var, i + 1 );
		g = ( prev != 0 ) ? VLS( obj, var, i ) / prev - 1 : 0;
		
		if ( lim > 0 )
		{
			g = min( g, lim );					// apply bounds
			g = max( g, - lim );
		}
		
		sum_g += g;
	}

	return sum_g / i;
}

/*======================== TESTING SUPPORT C FUNCTIONS =======================*/

// append error messages and increment error counter

void check_error( bool cond, const char* errMsg, int errCount, int *errCounter )
{
	if ( ! cond )
		return;
	
	if ( errCount == 0 )
		LOG( " %s", errMsg )
	else
		LOG( " %s(%d)", errMsg, errCount )
	
	++( *errCounter );
}
