void LABOR( void )							// Calcola domanda di lavoro nei 2 settori
{
	L1dTot = L2dTot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		L1dTot += Ld1( 1, i );				// save desired production labor demand (before shortage)
		Ld1d( i ) = Ld1( 1, i ) + Ld1rd( i );
		Q1d( i ) = Q1( i );					// and desired production (before labor shortage & after financial constraint)
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		L2dTot += Ld2d( j ) = Ld2( 1, j );
		Q2d( j ) = Q2( 1, j );
	}
	
	if ( flagAddWorkers == 1 && L1rdTot + L2dTot + L1dTot>LS )
		LS *= 1.02;

	if ( L1rdTot > 0.2 * LSe )
		LOG( "\n L1rdTot > 20%%%% LS (t=%d): L1rdTot=%.3gxLS", t, L1rdTot / LS );
	
	LSe = LS - min( L1rdTot, LS );

	if ( L2dTot + L1dTot > LSe )
	{
		if ( LSe < 1 )
			PLOG( "\n ERROR: LSe==0 (t=%d): L1rdTot=%.2g", t, L1rdTot );
		
		if ( L2dTot > 1.5 * LS || L1dTot > 0.5 * LS )
			LOG( "\n Severe labor shortage (t=%d): L1dTot=%.2gxLS L2dTot=%.2gxLS", t, L1dTot / LS, L2dTot / LS );
		
		contFE++;
		
		double short1, short2, shortTot;
		shortTot = LSe / ( L1dTot + L2dTot );				// total labor constraint
		if ( shortTot < ( 1 - short1max ) )					// handle steep labor shortages
		{
			if ( L1dTot < LSe * LD1max )				 	// sector 1 less than cap of labor market?
			{
				short1 = 1 - short1max;							// cap shortage in sector 1
				short2 = ( LSe - L1dTot * short1 ) / L2dTot;	// and compensate in sector 2
			}
			else											// split at the fixed ratio
			{
				short1 = LSe * LD1max / L1dTot;			// cap sector 1 in the labor market
				short2 = LSe * (1 - LD1max ) / L2dTot;		// and the rest to sector 2
			}
		}
		else
			short1 = short2 = shortTot;
		
		short1 = max( 0, min( 1, short1 ) );				// enforce limits in
		short2 = max( 0, min( 1, short2 ) );				// particular situations

		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{
			Q2d(j) = Q2(1, j) = ceil( Q2(1, j) * short2 );	// Riduco produzione imprese
			Ld2(1, j) = ceil( Ld2(1, j) * short2 );			// Ricalcolo domanda lavoro	
		}

		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if (Q1(i) > 0)
			{
				Q1(i) = ceil( Q1(i) * short1 );
				Ld1(1, i) = ceil( Ld1(1, i) * short1 );		// Domanda lavoro
				
				for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
					if ( Match(j, i) == 1 )
					{
						if( flagMachDeliv )
							// adjust customer investment to labor shortage
							I(1, j) = floor( ( I(1, j) / m2 ) * Q1(i) / Q1d(i) ) * m2;
						
						// if machine supplier is not exiting, try to preserve entrant minimum order
						if ( NW1(1, i) > 0 && Ke(j) > 0 && I(1, j) == 0 )
						{
							I(1, j) = m2;
							Q1(i)++;
							Q1d(i)++;							
							Ld1(1, i) += 1 / ( A1(i) * m1 );	// aggiungo lavoratori per produrre macchina
							LOG( "\n Entrant with K == 1 because of labor shortage (t=%d/firm2=%d)", t, j );
						}
						
						if ( I(1, j) < EI(1, j) )				// Dato razionamento, ripartizione investimenti
							EI(1, j) = I(1, j);
						SI(1, j) = I(1, j) - EI(1, j);
					}
			}
	}

	// compute hires and fires for both sectors
	L1tot = hires1tot = fires1tot = L2tot = hires2tot = fires2tot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		int hires = Ld1( 1, i ) - Ld1( 2, i );
		hires1tot += hires1( i ) = max( 0, hires );
		fires1tot += fires1( i ) = max( 0, - hires );
		L1tot += Ld1( 1, i );
	}
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		int hires = Ld2( 1, j ) - Ld2( 2, j );
		hires2tot += hires2( j ) = max( 0, hires );
		fires2tot += fires2( j ) = max( 0, - hires );
		L2tot += Ld2( 1, j );
	}
	
	LD = L1tot + L2tot + L1rdTot;
	LDprod = L1tot + L2tot;
	
	// compute labor market indicators
	L1ent = ( L1tot > 0 ) ? hires1tot / L1tot : 0;
	L1ext = ( L1tot > 0 ) ? fires1tot / L1tot : 0;
	L1vac = ( L1tot > 0 ) ? L1dTot / L1tot - 1 : 0;
	L2ent = ( L2tot > 0 ) ? hires2tot / L2tot : 0;
	L2ext = ( L2tot > 0 ) ? fires2tot / L2tot : 0;
	L2vac = ( L2tot > 0 ) ? L2dTot / L2tot - 1 : 0;
}
