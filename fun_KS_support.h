/******************************************************************************

	SUPPORT C FUNCTIONS
	-------------------

	Pure C support functions used in the objects in the K+S LSD model are 
	coded below.
 
 ******************************************************************************/

/*================== MARKET LEVEL (L1) SUPPORT C FUNCTIONS ===================*/

// support function for functions "order_offers" and "order_workers"
void shuffle_list( set *list )
{
	if ( list->size() == 0 )					// prevent empty lists
		return;
	// make a copy of the workers list into a vector 
	vector< setElem > temp( list->size() );
	copy( list->begin(), list->end(), temp.begin() );
	// shuffle firms to choose hiring order
	random_shuffle( temp.begin(), temp.end() );
	// and copy it back to a list
	copy( temp.begin(), temp.end(), list->begin() );
}


// support function for equation "hires1e" and "hires2e"
void quit_worker( object *worker )
{
	set::iterator it;
	
	int k = VS( worker->up, "laborScale" );		// labor scaling
	
	if ( VS( worker, "_employed" ) == 1 )		// sector 1?
	{
		// get pointer in existing workers pool
		set *workers = & VS_P_COUNTRY( worker->up->up, firms1workers );	
		it = find_elem( workers, ( int ) VS( worker, "ID" ) );
		// remove from sector 1 workers pool, if found
		if ( it != workers->end( ) )
		{
			INCRS( SEARCHS( worker->up->up, "CapitalMkt" ), "quits1", k );
			workers->erase( it );
		}
	}
	else										// no: assume sector 2
	{
		// get pointer to current employer
		object *firm = VS_EXT( worker, extWorker, employer2 );
		// get pointer in current employer workers list
		it = find_elem( &( PS_EXT( firm, extFirm2 )->workers ), 
						( int ) VS( worker, "ID" ) );
		// remove from previous employer's workers list, if found
		if ( it != EXECS_EXT( firm, extFirm2, workers, end ) )
		{
			object *cur = VS_EXT( worker, extWorker, employer2 );
			INCRS( cur, "_quits2", k );
			EXECS_EXT( firm, extFirm2, workers, erase, it );
		}
	}
}


/*=================== FIRM2 LEVEL (L2) SUPPORT C FUNCTIONS ===================*/

// support function for equation "hires2e"
void order_offers( int order, set *offers )
{
	int i;
	set noWorker;
	set::iterator it;
	
	if ( order == 2 || order == 3 )				// no worker firms priority?
	{
		offers->sort( ascend2 );				// sort by number of workers
		// find first firm with employers
		for ( i = 0, it = offers->begin(); it->attr2 == 0; ++i, ++it );
		if ( i > 0 )							// at least one no worker firm?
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


// support functions for equations "fires1e" and "_fires2e"

#define MODE_RETIR 0							// fire retiring workers
#define MODE_ALL 1								// fire all workers
#define MODE_ADJ 2								// fire only for adjustment
#define MODE_PBACK 3							// fire negative paybacks
#define MODE_IPROT 4							// fire non protected workers
#define MODE_EXIT 5								// fire all when firm exiting


// update workers attributes in firm' worker list
void update_workers( set *workers )
{
	for ( set::iterator it = workers->begin( ); it != workers->end( ); ++it )
	{
		double w = VS( it->ptr, "_w" );
		double s = VLS( it->ptr, "_s", 1 );
		it->attr1 = w;							// save wage,
		it->attr2 = s;							// compound skills,
		it->attr3 = w / s;						// payback,
		it->attr4 = VLS( it->ptr, "_Te", 1 );	// and time in job to list
	}
}


// order firing list for firm in sector 2
void order_workers( int order, set *workers )
{
	switch ( order )
	{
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
		default:								// don't reorder
			break;
	}
}


// realize firing for firm in sector 2
double fire_workers( object *firm, int mode, double xsCap, double *redCap )
{
	set::iterator it, it1;						// iterators to list sets	
	object *cur = firm->up->up;					// pointers to objects
	object *cur3 = SEARCHS( cur, "LaborMkt" );
	int i = 0, j = 0;							// fired/quit workers counter
	int k = VS( cur3, "laborScale" );			// labor scaling
	*redCap = 0;								// reduced capacity accumulator
	xsCap *= 1 - VS( cur3, "theta" );			// create slack (extra workers)
	int Tp = VS( cur3, "Tp" );					// time for protected workers
	int Tr = VS( cur3, "Tr" );					// retiring age
	double unBenef = VS( cur3, "wUnemp" );		// unemployment benefit in t
	
	// order workers to fire according firm preference
	int fOrder = VS( firm, "_postChg2" ) ? VS( cur, "flagFireOrder2Chg" ) : 
										   VS( cur, "flagFireOrder2" );
	if ( mode == MODE_PBACK )					// explicit payback firing?
		fOrder = 0;								// ignore order set
	// update workers attributes
	update_workers( & PS_EXT( firm, extFirm2 ) -> workers );
	order_workers( fOrder, & PS_EXT( firm, extFirm2 ) -> workers );
	
	// check firing worker by worker
	// first round: retirement and quits
	for ( it = EXECS_EXT( firm, extFirm2, workers, begin );
		  it != EXECS_EXT( firm, extFirm2, workers, end ); )
	{
		bool fire = false;
		object *worker = it->ptr;
		it1 = it++;								// save current, points next
		int Te = VLS( worker, "_Te", 1 ) + 1;
		int age =  VS( worker, "_age" );

		// check retirement
		if ( Tr > 0 && age >= Tr )				// retiring?
			fire = true;						// yes: mark for firing
		else
			// contract not finished and firm not exiting market?
			if ( Te < VS( worker, "_Tc" ) && mode != MODE_EXIT )
				continue;						// go to next worker
			
		// wage under unemployment benefit? Worker quits
		if ( VS( worker, "_w" ) < unBenef )
		{
			fire = true;
			++j; 								// one more quit
			INCRS( firm, "_quits2", k );		// account quitting
		}
			
		if ( fire )								// if marked, process firing
		{
			WRITES( worker, "_employed", 0 );	// register fire
			WRITES( worker, "_vintage", 0.0 );	// no vintage assigned
			*redCap += VLS( worker, "_Qp", 1 );	// potential fired capacity
			EXECS_EXT( firm, extFirm2, workers, erase, it1 );
			++i;								// scaled equivalent fires
		}
	}
	
	if ( mode == MODE_RETIR )					// just retirements and quits?
		return ( i - j ) * k;

	// second round: firm desired adjustments
	for ( it = EXECS_EXT( firm, extFirm2, workers, begin );
		  it != EXECS_EXT( firm, extFirm2, workers, end ); )
	{
		bool fire = false;
		object *worker = it->ptr;
		it1 = it++;								// save current, points next
		int Te = VLS( worker, "_Te", 1 ) + 1;

		// contract not finished and firm not exiting market?
		if ( Te < VS( worker, "_Tc" ) && mode != MODE_EXIT )
			continue;						// go to next worker
			
		switch ( mode )							// handle different modes
		{
			case MODE_ALL:						// fire all workers
			case MODE_EXIT:						// firm exiting market
				fire = true;					// simply fire
				break;
			case MODE_IPROT:					// fire only unprotected
				if ( *redCap < xsCap )			// not enough fires?
					if ( Te <= Tp )				// is worker yet unprotected
						fire = true;
				break;
			case MODE_PBACK:					// fire negative paybacks
				// negative payback (attrib.) or required labor reduction
				if ( it->attr3 < 0 )
					fire = true;
				// no 'break' here, even if payback is positive, fire if excess
			case MODE_ADJ:						// fire only for adjustment
				if ( *redCap < xsCap )			// not enough fires?
					fire = true;
				break;
			default:							// all other cases: do nothing
				break;
		}

		if ( fire )								// if marked, process firing
		{
			WRITES( worker, "_employed", 0 );	// register fire
			WRITES( worker, "_vintage", 0.0 );	// no vintage assigned
			*redCap += VLS( worker, "_Qp", 1 );	// potential fired capacity
			EXECS_EXT( firm, extFirm2, workers, erase, it1 );
			++i;								// scaled equivalent fires
		}
	}

	return ( i - j ) * k;
}
