/******************************************************************************

	SUPPORT C FUNCTIONS
	-------------------

	Pure C support functions used in the objects in the K+S LSD model are 
	coded below.
 
 ******************************************************************************/

/*--------------------- Firm2 object support C functions ---------------------*/

// support function for equation "_fires2e"

#define MODE_RETIR 0							// fire retiring workers
#define MODE_ALL 1								// fire all workers
#define MODE_ADJ 2								// fire only for adjustment
#define MODE_PBACK 3							// fire negative paybacks
#define MODE_IPROT 4							// fire non protected workers
#define MODE_EXIT 5								// fire all when firm exiting

double fire_workers( object *firm, int mode, double xsCap, double *redCap )
{
	set::iterator it, it1;						// iterators to list sets	
	int i = 0, j = 0;							// fired/quit workers counter
	int k = VS( root, "laborScale" );			// labor scaling
	*redCap = 0;								// reduced capacity accumulator
	xsCap *= 1 - VS( root, "zeta" );			// create slack (extra workers)
	int Tp = VS( root, "Tp" );					// time for protected workers
	int Tr = VS( root, "Tr" );					// retiring age
	double unBenef = VS( root, "wUnemp" );		// unemployment benefit in t
	
	// attribute paybacks and order workers set if required
	if ( mode == MODE_ADJ || mode == MODE_PBACK )
	{
		CYCLES_EXT( firm, it, extFirm2, workers )	// run over all workers
			it->attr = VLS( it->ptr, "_pBack", 1 );	// and save payback to list

		EXECS_EXT( firm, extFirm2, workers, sort, ascend );
	}

	// check firing worker by worker
	for ( it = ( reinterpret_cast< extFirm2 * >( firm->hook ) ) -> workers.begin();
		  it != ( reinterpret_cast< extFirm2 * >( firm->hook ) ) -> workers.end(); )
	{
		bool fire = false;
		object *worker = it->ptr;
		it1 = it++;								// save current, points next
		int Te = VLS( worker, "_Te", 1 ) + 1;

		// wage under unemployment benefit? Worker quits
		if ( VS( worker, "_w" ) < unBenef )
		{
			fire = true;
			++j; 								// one more quit
			INCRS( firm, "_quits2", k );		// account quitting
		}
			
		
		// contract not finished and firm not exiting market?
		if ( Te < VS( worker, "_Tc" ) && mode != MODE_EXIT )
			continue;							// go to next worker

		// check retirement
		if ( Tr > 0 && Te >= Tr )				// retiring?
			fire = true;						// yes: mark for firing
			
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
				if ( it->attr < 0 )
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
			*redCap += VLS( worker, "_Qp", 1 );	// potential fired capacity
			EXECS_EXT( firm, extFirm2, workers, erase, it1 );
			++i;								// scaled equivalent fires
		}
	}
	return ( i - j ) * k;
}


/*-------------------- Country object support C functions --------------------*/

// support function for equation "hires1e"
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


// support function for equation "hires2e"
void shuffle_array( object **array, int size, set *list )
{
	if ( size == 0 )							// prevent empty arrays
		return;
	// make a copy of the firms pointer array 
	object **temp = new object *[ size ];
	object **tempOrig = temp;					// save original pointer
	copy( array, array + size, temp );
	// shuffle firms to choose hiring order
	random_shuffle( temp, temp + size );
	// and copy it back to a list
	list->clear();								// clear existing list
	for ( int i = 0; i < size; ++i )			// and copy random list
	{
		setElem item = { .ID = 0, .ptr = temp[ i ], .attr = 0 };
		list->push_back( item );
	}
	delete [] tempOrig;							// free temp copy
}


// support function for equation "hires1e" and "hires2e"
void quit_worker( object *worker )
{
	set::iterator it;
	object *cur;
	set *workers = & VS_P_COUNTRY( worker->up, firms1workers );	
												// pointer to worker pool
	
	int k = VS( root, "laborScale" );			// labor scaling
	
	if ( VS( worker, "_employed" ) == 1 )		// sector 1?
	{
		// get pointer in existing workers pool
		it = find_elem( workers, ( int ) VS( worker, "ID" ) );
		// remove from sector 1 workers pool, if found
		if ( it != workers->end( ) )
		{
			INCRS( worker->up, "quits1", k );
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
			cur = VS_EXT( worker, extWorker, employer2 );
			INCRS( cur, "_quits2", k );
			EXECS_EXT( firm, extFirm2, workers, erase, it );
		}
	}
}
