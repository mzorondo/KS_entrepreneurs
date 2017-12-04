void LABOR( void )							// Calcola domanda di lavoro nei 2 settori
{
	LD1dtot = LD2dtot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		LD1dtot += Ld1( 1, i );				// save desired production labor demand (before shortage)
		Ld1d( i ) = Ld1( 1, i ) + Ld1rd( i );
		Qd1( i ) = Q1( i );					// and desired production (before labor shortage & after financial constraint)
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		LD2dtot += Ld2d( j ) = Ld2( 1, j );
		Qd2( j ) = Q2( 1, j );
	}
	
	if ( flagEXTRA == 1 && LD1rdtot + LD2dtot + LD1dtot>LS )
		LS *= 1.02;

	if ( LD1rdtot > 0.2 * LSe )
		LOG( "\n LD1rdtot > 20%%%% LS (t=%d): LD1rdtot=%.3gxLS", t, LD1rdtot / LS );
	
	LSe = LS - min( LD1rdtot, LS );

	if ( LD2dtot + LD1dtot > LSe )
	{
		if ( LSe < 1 )
			PLOG( "\n ERROR: LSe==0 (t=%d): LD1rdtot=%.2g", t, LD1rdtot );
		
		if ( LD2dtot > 1.5 * LS || LD1dtot > 0.5 * LS )
			LOG( "\n Severe labor shortage (t=%d): LD1dtot=%.2gxLS LD2dtot=%.2gxLS", t, LD1dtot / LS, LD2dtot / LS );
		
		contFE++;
		
		double short1, short2, shortTot;
		shortTot = LSe / ( LD1dtot + LD2dtot );				// total labor constraint
		if ( shortTot < ( 1 - short1max ) )					// handle steep labor shortages
		{
			if ( LD1dtot < LSe * LD1max )				 	// sector 1 less than cap of labor market?
			{
				short1 = 1 - short1max;							// cap shortage in sector 1
				short2 = ( LSe - LD1dtot * short1 ) / LD2dtot;	// and compensate in sector 2
			}
			else											// split at the fixed ratio
			{
				short1 = LSe * LD1max / LD1dtot;			// cap sector 1 in the labor market
				short2 = LSe * (1 - LD1max ) / LD2dtot;		// and the rest to sector 2
			}
		}
		else
			short1 = short2 = shortTot;
		
		short1 = max( 0, min( 1, short1 ) );				// enforce limits in
		short2 = max( 0, min( 1, short2 ) );				// particular situations

		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{
			Qd2(j) = Q2(1, j) = ceil( Q2(1, j) * short2 );	// Riduco produzione imprese
			Ld2(1, j) = ceil( Ld2(1, j) * short2 );			// Ricalcolo domanda lavoro	
		}

		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if (Qd1(i) > 0)
			{
				Qd1(i) = Q1(i) = ceil( Q1(i) * short1 );
				Ld1(1, i) = ceil( Ld1(1, i) * short1 );		// Domanda lavoro
				
				for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
					if ( Match(j, i) == 1 )
					{
						// adjust customer investment to labor shortage
						I(1, j) = floor( ( I(1, j) / dim_mach ) * Q1(i) / Qd1(i) ) * dim_mach;
						
						// if machine supplier is not exiting, try to preserve entrant minimum order
						if ( NW1(1, i) > 0 && flagENTRY >= 2 && Ke(j) > 0 && I(1, j) == 0 )
						{
							I(1, j) = dim_mach;
							Q1(i)++;
							Qd1(i)++;							
							Ld1(1, i) += 1 / ( A1(i) * a );	// aggiungo lavoratori per produrre macchina
							LOG( "\n Entrant with K == 1 because of labor shortage (t=%d/firm2=%d)", t, j );
						}
						
						if ( I(1, j) < EI(1, j) )				// Dato razionamento, ripartizione investimenti
							EI(1, j) = I(1, j);
						SI(1, j) = I(1, j) - EI(1, j);
					}
			}
	}

	// compute hires and fires for both sectors
	LD1tot = hires1tot = fires1tot = LD2tot = hires2tot = fires2tot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		int hires = Ld1( 1, i ) - Ld1( 2, i );
		hires1tot += hires1( i ) = max( 0, hires );
		fires1tot += fires1( i ) = max( 0, - hires );
		LD1tot += Ld1( 1, i );
	}
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		int hires = Ld2( 1, j ) - Ld2( 2, j );
		hires2tot += hires2( j ) = max( 0, hires );
		fires2tot += fires2( j ) = max( 0, - hires );
		LD2tot += Ld2( 1, j );
	}
	
	LD = LD1tot + LD2tot + LD1rdtot;
	LDprod = LD1tot + LD2tot;
	
	// compute labor market indicators
	Lentry1 = ( LD1tot > 0 ) ? hires1tot / LD1tot : 0;
	Lexit1 = ( LD1tot > 0 ) ? fires1tot / LD1tot : 0;
	Lvacan1 = ( LD1tot > 0 ) ? LD1dtot / LD1tot - 1 : 0;
	Lentry2 = ( LD2tot > 0 ) ? hires2tot / LD2tot : 0;
	Lexit2 = ( LD2tot > 0 ) ? fires2tot / LD2tot : 0;
	Lvacan2 = ( LD2tot > 0 ) ? LD2dtot / LD2tot - 1 : 0;
	
	if ( flagFeedLaborMkt == 0 && LD >= LS * ( 1 + 0.02 ) )
		PLOG( "\n ERROR: LD > LS dopo rescaling (t=%d): LD=%.3g LS=%.3g", t, LD, LS);
}
