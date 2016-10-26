void BROCHURE(void)						// Calcolo competitivita industria macchinari + invio brochure
{
	ColumnVector ftot(3);				// Somma market share
	ftot = flag = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// Per ogni impresa che produce macchinari, determinano quali
	{																		// potenziali clienti riceveranno la brochure
		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			nclient(1, i) += Match(j, i);									// Numero clienti
			
		if (nclient(1, i) <= 0)
			flag = 1;
		
		newbroch = ROUND(nclient(1, i)*gamma);
		if (newbroch == 0)
			newbroch++;
		
		if (f1(2, i)>f1max)													// Se f1max < 1 c'e antitrust
			newbroch = 0;
			
		while (newbroch > 0)
		{
			rni = DRAW_FIRM( 2, false );									// random draw operating firms
			Match(rni, i) = 1;
			newbroch--;
		}
	}
	
	if (flag == 1)
		plog("\n ERRORE: Numero clienti pari a zero!!!");

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// Ogni impresa che produce beni di consumo sceglie
	{																		// fornitore di fiducia
		indforn = int(fornit(j));
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if (B(i) > 0)
			{
				if (Match(j, i) == 1 && p1(1, i) / B(i) < p1(1, indforn) / B(indforn) ) //Impresa sceglie fornitore con minore p*c
					indforn = i;
			}
			else 
				plog("\n ERRORE: B(i) = 0!!!");
			
		fornit(j) = indforn;
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if (i != indforn)
				Match(j, i) = 0;
	}

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			if (Match(j, i) == 1)
				nclient(1, i)++;
	}

	nclientmax = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 ) // calcolo numero di clienti massimi che ha impresa beni capitali
		if (nclient(1, i) > nclientmax)
			nclientmax = nclient(1, i);
	
	if ( nclientmax / F2(1) >= 0.99 )
		contMONOP++;
}

//--------------------------------------------------------------------------------------------

// Random draw firm in both sectors
int DRAW_FIRM( int sector, bool hard )
{
	int N, rni;
	double rnd;
	
	// iterators to cycle through (supposedly) operating firms
	list <int>::iterator it = ( sector == 1 ) ? op1.begin() : op2.begin(),
						 it_end = ( sector == 1 ) ? op1.end() : op2.end();
	
	if ( hard )										// draw during sector 1 exit-entry process
	{
		N = ( sector == 1 ) ? F1max : F2max;		// pick maximum number of firms
		for ( int i = 0; i < 2 * N; ++i )			// try up to 2 times Nmax
		{
			rnd = int(RND * 10000) % N + 1;
			rni = isnan( rnd ) ? *it : rnd;			// try to recover from some float point bugs
			// draw an operating firm
			if ( ( sector == 1 && ind_op1( rni ) == 1 && ind_ee1( rni ) == 0 ) ||
				 ( sector == 2 && ind_op2( rni ) == 1 && ind_ee2( rni ) == 0) )
				return rni;
		}
		
		// couldn't random draw a firm to clone
		double bestW = -DBL_MAX;
		int bestFirm = *it;
		for ( ; it != it_end; ++it )				// operating firms only
			// find the best firm alive
			if ( ( sector == 1 && ind_op1( *it ) == 1 && W1(1, *it) > bestW ) ||
				 ( sector == 2 && ind_op2( *it ) == 1 && W2(1, *it) > bestW ) )
			{			
				bestFirm = *it;
				bestW = ( sector == 1 ) ? W1(1, *it) : W2(1, *it);
			}

		return bestFirm;
	}
	
	N = ( sector == 1 ) ? F1(1) : F2(1);			// pick effective number of firms
	rnd = int(RND * 10000) % N;
	rni = isnan( rnd ) ? 0 : rnd;					// try to recover from some float point bugs
	advance( it, rni );
	return *it;
}
