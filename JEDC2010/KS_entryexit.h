void ENTRYEXIT(void)								// Entrata - uscita imprese
{
	flag = 2;
	ee1 = 0;
	ee2 = 0;
	W1m = 0;
	W2m = 0;
	Km = 0;
	next1 = 0;
	next2 = 0;
	ind_ee1 = 0;
	ind_ee2 = 0;
	die = 0;
	Kexp = 0;
	cEntry = 0;
	cExit = 0;
	
	ColumnVector orders( N1 );						// count total orders in the last nexit1 periods
	orders = 0;
	// exit statistics
	int nexit1MS = 0, nexit1W = 0, nexit2MS = 0, nexit2W = 0;

	list <int> op1ini = op1;						// save the initial operating firms list
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); i = *it1 )
	{
		for ( int k = 1; k <= nexit1; ++k )
			orders( i ) += nclient( k, i );
		
		if ( orders( i ) >= exit1 && W1(1, i) > 0 )
		{
			W1m += W1(1, i);
			it1++;									// next operating firm
		}
		else
		{
			ind_ee1(i) = 1;							// Se impresa muore ee1 = 1
			N1--;									// update current number of firms in sector 1
			it1 = op1.erase( it1 );					// remove from operating list (domestic)
			op1w.erase( find( op1w.begin(), op1w.end(), i ) );	// remove from worldwide list
			cExit += Deb1(1, i) - W1(1, i);			// account closing balances (likely losses)

			if ( ! ( orders( i ) >= exit1 ) )			// keep exit statistics
				nexit1MS++;
			else
				if ( ! ( W1(1, i) > 0 ) )
					nexit1W++;
		}
	}
	
	if ( N1 <= 0 )									// prevent killing all firms (keep larger)
	{
		LOG( "\n One firm kept in sector 1 (t=%d)", t );
		
		double bestOrders = -1;
		int bestFirm = 1;
		
		// find the best dead firm
		for ( it1 = op1ini.begin(), i = *it1; it1 != op1ini.end(); ++it1, i = *it1 )
			if ( orders( i ) > bestOrders )
			{
				bestFirm = i;
				bestOrders = orders( i );
			}

		ind_ee1( bestFirm ) = 0;					// "revive" best firm found
		N1 = 1;										// update current number of firms in sector 1
		op1.push_back( bestFirm );					// reinsert operating firm in sector 1 list
		op1w.push_front( bestFirm );				// reinsert firm in worldwide list
		W1(1, bestFirm) = W10*ppi(1);				// provide new capital and "forgive" debt
		Deb1(1, bestFirm) = 0;
		W1m += W1(1, bestFirm);
		cEntry += W1( 1, bestFirm );				// revival cost
	}
	
	W1m /= N1;

	list <int> op2ini = op2;						// save the initial operating firms list
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); j = *it2 )
	{
		if ( f2(1, j) >= exit2 && W2(1, j) > 0 )
		{
			Km += K(j);
			W2m += W2(1, j);
			it2++;									// next operating firm
		}
		else
		{
			if (Ke(j) == 0)							// Impresa non e entrata nel turno precedente
			{
				ind_ee2(j) = 1;						// Se impresa muore, ee2 = 1
				N2--;								// update current number of firms in sector 2
				it2 = op2.erase( it2 );				// remove from operating list
				cExit += Deb2(1, j) - W2(1, j);		// account closing balances (likely losses)
				
				if ( ! ( f2(1, j) >= exit2 ) )		// keep exit statistics
					nexit2MS++;
				else
					if ( ! ( W2(1, j) > 0 ) )
						nexit2W++;
			}
		}
	}

	if ( N2 <= 0 )									// prevent killing all firms (keep largest)
	{
		LOG( "\n One firm kept in sector 2 (t=%d)", t );
		
		double bestK = -1;
		int bestFirm = 1;
		
		// find the largest dead firm
		for ( it2 = op2ini.begin(), j = *it2; it2 != op2ini.end(); ++it2, j = *it2 )
			if ( K( j ) > bestK )
			{
				bestFirm = j;
				bestK = K( j );
			}
			
		ind_ee2( bestFirm ) = 0;					// "revive" largest firm found
		N2 = 1;										// update current number of firms in sector 2
		op2.push_back( bestFirm );					// reinsert operating firm in sector 2 list
		W2( 1, bestFirm ) = W20 * ppi( 1 );			// provide new capital and "forgive" debt
		Deb2( 1, bestFirm ) = 0;
		f2( 1, bestFirm ) = 1;						// firm takes all market
		
		double newKcost = 0;
		if ( K( bestFirm ) < K0 * ppi( 1 ) )		// if too few machines, provide new machines
		{
			int newMach = floor( K0 * ppi( 1 ) / dim_mach );
			n_mach( bestFirm ) += newMach;
			K( bestFirm ) = n_mach( bestFirm ) * dim_mach;
			i = fornit( bestFirm ) = max( 1, min( N1, int( RND * 10000 ) % N1 + 1 ) );
			if( isnan( fornit( bestFirm ) ) )		// try to recover from some float point bugs
				i = fornit( bestFirm ) = 1;
			Match( bestFirm, i ) = 1;
			g[t - 1][i - 1][bestFirm - 1] = newMach;	
			gtemp[t - 1][i - 1][bestFirm - 1] = newMach;
			g_c[t - 1][i - 1][bestFirm - 1] = newMach;
			age[t - 1][i - 1][bestFirm - 1] = 1;
			LOG( "\n Last firm in sector 2 had no machine (t=%d)", t );
			newKcost = newMach * p1( 1, i );
		}
		Km += K( bestFirm );
		W2m += W2(1, bestFirm);
		cEntry += W2( 1, bestFirm ) + newKcost;		// revival cost
	}
	
	W2m /= N2;
	Km /= N2;
	
	if ( ( double ) ( nexit1MS + nexit1W ) / N1max > 0.2 || ( double ) ( nexit2MS + nexit2W ) / N2max > 0.2 )
		LOG( "\n Too many exits (t=%d): nexit1=%d/%d%% (MS=%d W=%d)  nexit2=%d/%d%% (MS=%d W=%d)",
			 t, nexit1MS + nexit1W, ( int ) ( 100 * ( nexit1MS + nexit1W ) / N1max ), nexit1MS, nexit1W, 
			 nexit2MS + nexit2W, ( int ) ( 100 * ( nexit2MS + nexit2W ) / N2max ), 
			 nexit2MS, nexit2W );

	if ( flagENTRY >= 2 )							// Se entry settore 2 non e random copy
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
			if (Ke(j)>0)							// chi entra al tempo t, dovra avere
			{										// quota mercato e domanda attesa al tempo t+1
				f2(1, j) = Ke(j) / (Km * N2);		// Per cui alla fine del tempo t, diamo
				if (f2(1, j) < exit2)				// quota di mercato proporzionale al K dei 
					f2(1, j) = exit2;				// sopravvissuti e mettiamo un flag per fare
				f2(2, j) = f2(1, j);				// che al tempo t+1 la domanda attesa coincida
				f2(3, j) = f2(1, j);				// con capacita produttiva desiderata
				Kexp(j) = 1;
			}

	Ke = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{												// Se fornitore impresa beni di consumo muore, l'impresa
		indforn = int(fornit(j));					// rimane senza fornitore e le macchine ordinate non
		if (ind_ee1(indforn) == 1)					// vengono consegnate
		{
			for (i = 1; i <= N1max; i++)
				for (tt = t0; tt <= t; tt++)
					gtemp[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];

			if (flagENTRY >= 2 && Kexp(j) == 1)		// Se impresa era appena entrata, rimane senza K...
			{										// ... muore
				Kexp(j) = 0;
				f2(1, j) = 0;
				f2(2, j) = 0;
				f2(3, j) = 0;
			}
			
			EI(1, j) = 0;
			EI(2, j) = 0;
			SI(1, j) = 0;
			SI(2, j) = 0;
			I(1, j) = 0;
			I(2, j) = 0;
			fornit(j) = 0;						// Fornitore assegnato turno successivo					
		}
	}

	for (i = 1; i <= N1; i++)
	{
		if ( ind_ee1(i) == 1 )					// Condizione di uscita
		{
			next1++;
			for (j = 1; j <= N2; j++)			// Se impresa muore, cancello i suoi clienti
			{									// e la elimino dai fornitori delle imprese
				Match(j, i) = 0;				// che producono beni di consumo
			}
			nclient.Column(i) = 0;
			W1(1, i) = 0;
			size1(1, i) = 0;
			size1(2, i) = 0;
			f1(1, i) = 0;
			f1(2, i) = 0;
			if ( flagENTRY == 0 || flagENTRY == 2 )	// Random Copy (if possible)
			{
				for ( flag = 0, ii = 1; flag == 0 && ii <= N1; ++ii )	// Entrata: copia di un'impresa esistente (if any)
				{
					rni = int(RND * 10000) % N1 + 1;
					if ( ind_ee1( rni ) == 0 ) 
					{
						ee1(i) = rni;
						flag = 1;
					}
				}
				if ( flag == 0 )
				{
					double bestW = - DBL_MAX;
					int bestFirm = 1;
					for ( ii = 1; ii <= N1; ++ii )				// find the best firm alive
						if ( ind_ee1(ii) == 0 && W1(1, ii) > bestW )
						{
							bestFirm = ii;
							bestW = W1(1, ii);
						}
					ee1( i ) = bestFirm;
				}
				iii = int(ee1(i));
				W1(1, i) = W1(1, iii);
				W1(2, i) = W1(2, iii);
				A1(i) = A1(iii);
				c1(i) = c1(iii);
				p1(1, i) = p1(1, iii);
				p1(2, i) = p1(2, iii);
				A1p(i) = A1p(iii);
				A(t, i) = A1(iii);
				nclient.Column(i) = nclient.Column(iii);
			}
			else if ( flagENTRY == 1 || flagENTRY == 3)	// Entra impresa medio piccola
			{
				rnd = RND;
				rnd = w1inf + rnd*(w1sup - w1inf);		// Estraggo da U(w1inf,w1sup)
				W1(1, i) = rnd*W1m;						// Impresa entra con frazione W media
				W1(2, i) = rnd*W1m;
				if (flagFRONT == 1)						// Frontiera Esogena
				{
					if (flagFRONTEX == 0 || flagFRONTEX == 2) // Prod. agganciata frontiera
					{
						rnd = betadev(b_a2, b_b2);		// Estraggo da Beta(b_a,b_b)
						A1(i) = rnd*A1front(2);				// Impresa entra con frazione
						rnd = betadev(b_a2, b_b2);		// produttività frontiera
						A1p(i) = rnd*A1pfront(2);
					}
					if (flagFRONTEX == 1 || flagFRONTEX == 3) // Prod. agganciata a incumbent
					{										// come frontiera endogena
						rnd = betadev(b_a2, b_b2);		// Estraggo da Beta(b_a,b_b)
						A1(i) = rnd*A1top(2)*(1 + uu7);			// Impresa entra con frazione
						rnd = betadev(b_a2, b_b2);		// produttività data da
						A1p(i) = rnd*A1ptop(2)*(1 + uu7);       // impresa miglore * (1+uu7)
					}

				}
				else if (flagFRONT == 2)				// Frontiera Endogena
				{
					rnd = betadev(b_a2, b_b2);		// Estraggo da Beta(b_a,b_b)
					A1(i) = rnd*A1top(2)*(1 + uu7);			// Impresa entra con frazione
					rnd = betadev(b_a2, b_b2);		// produttività data da
					A1p(i) = rnd*A1ptop(2)*(1 + uu7);       // impresa miglore * (1+uu7)
				}

				else plog("\n ERRORE: Frontiera!!!");
				A(t, i) = A1(i);
				if (A1p(i) > 0)
					c1(i) = w(2) / (A1p(i)*a);
				else 
					plog("\n ERRORE: A1p=0!!!");
				p1(1, i) = (1 + mi1)*c1(i);
				p1(2, i) = p1(1, i);
				nclient.Column( i ) = 1;			// to prevent early exit

				if (A1(i) > A1max && A1p(i) > A1pmax)
				{
					contA1entry++;
					LOG( "\n Produttivita entry > incumbent (t=%d/firm1=%d)", t, i );
				}
			}
			else
			{
				plog("\n ERRORE: flagENTRY!!!");
			}
			S1(1, i) = p1(1, i)*step;					// Se progr. tecn e endogeno, S1 determina quanto R&D
			S1(2, i) = S1(1, i);							// fa impresa appena entrata
			stepbis = step;								// Step=N2/N1;
			while (stepbis > 0)							// Creazione lista clienti
			{											// # clienti = N2/N1
				rni = int(RND * 10000) % N2 + 1;
				if (Match(rni, i) == 0)
				{
					Match(rni, i) = 1;
					stepbis--;
				}
			}
			
			cEntry += W1(1, i);							// account entry cost
		}
	}

	if (next1 > nextmax1)
		nextmax1 = next1;

	for (j = 1; j <= N2; j++)
	{
		if ( ind_ee2(j) == 1 )							// Condizione di uscita
		{
			if (Kexp(j) == 1) {
				plog("\n ERRORE: uscita con Kexp=1!!!");
			}
			next2++;
			indforn = int(fornit(j));
			if (indforn >= 1)
			{
				if (flagdie == 1)
					die(indforn) += p1(1, indforn)*I(1, j);
				Match(j, fornit(j)) = 0;				// Impresa macchinari perde cliente
				fornit(j) = 0;
			}
			N(1, j) = 0;
			N(2, j) = 0;
			Nm(1, j) = 0;
			Nm(2, j) = 0;
			size2(1, j) = 0;
			size2(2, j) = 0;
			EI(1, j) = 0;							// Chi entra non ha investito...
			EI(2, j) = 0;
			SI(1, j) = 0;
			SI(2, j) = 0;
			I(1, j) = 0;
			I(2, j) = 0;
			Deb2(1, j) = 0;							// ... e non ha debiti
			Deb2(2, j) = 0;
			double check;
			rni = check = max( 1, min( N1, int(RND * 10000) % N1 + 1 ) );	// Fornitore casuale
			if ( isnan( check ) )				// try to recover from some float point bugs
				rni = 1;
			fornit(j) = rni;
			Match(j, rni) = 1;
			if ( flagENTRY == 0 || flagENTRY == 1 )	// Entata Random Copy (if possible)
			{
				for ( flag = 0, jj = 1; flag == 0 && jj <= N2; ++jj )	// Entrata: copia di un'impresa esistente (if any)
				{
					rni = int(RND * 10000) % N2 + 1;
					if ( ind_ee2( rni ) == 0 ) 
					{
						ee2(j) = rni;
						flag = 1;
					}
				}
				if ( flag == 0 )
				{
					double bestW = - DBL_MAX;
					int bestFirm = 1;
					for ( jj = 1; jj <= N2; ++jj )			// find the best dead firm
						if ( ind_ee2(jj) == 1 && W2(1, jj) > bestW )
						{
							bestFirm = jj;
							bestW = W2(1, jj);
						}
					ee2( j ) = bestFirm;
				}
				jjj = int(ee2(j));						// Indice impresa da copiare
				f2(1, j) = f2(1, jjj);
				f2(2, j) = f2(2, jjj);
				f2(3, j) = f2(2, jjj);
				mu2(1, j) = mi2;					// force entrant to initial markup
				mu2(2, j) = mi2;					// (help controlling average markup)
				E2(1, j) = E2(1, jjj);
				E2(2, j) = E2(2, jjj);
				W2(1, j) = W2(1, jjj);
				W2(2, j) = W2(2, jjj);
				N(1, j) = N(1, jjj);
				N(2, j) = N(2, jjj);
				Nm(1, j) = Nm(1, jjj);
				Nm(2, j) = Nm(2, jjj);
				D2(1, j) = D2(1, jjj);
				D2(2, j) = D2(2, jjj);
				D2(3, j) = D2(3, jjj);
				D2(4, j) = D2(4, jjj);
				D2(5, j) = D2(5, jjj);
				De(1, j) = De(1, jjj);
				De(2, j) = De(2, jjj);
				De(3, j) = De(3, jjj);
				c2(1, j) = c2(1, jjj);
				c2(2, j) = c2(2, jjj);
				Q2(1, j) = Q2(1, jjj);
				Q2(2, j) = Q2(2, jjj);
				S2(1, j) = S2(1, jjj);
				S2(2, j) = S2(2, jjj);
				l2(j) = l2(jjj);
				K(j) = K(jjj);
				p2(1, j) = ( p2(1, jjj) < pmin ) ? pmin : p2(1, jjj);
				p2(2, j) = ( p2(2, jjj) < pmin ) ? pmin : p2(2, jjj);
				S2(1, j) = S2(1, jjj);				// Serve per avere limite massimo indebitamento
				S2(2, j) = S2(2, jjj);
				mol(j) = mol(jjj);
				n_mach(j) = round( n_mach(jjj) );
				for (i = 1; i <= N1; i++)
				{
					for (tt = t0; tt <= t; tt++)	// Non avendo investito lo stock di capitale
					{							// e costante
						g[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][jjj - 1];
						gtemp[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][jjj - 1];
						g_c[tt - 1][i - 1][j - 1] = g_c[tt - 1][i - 1][jjj - 1];
						age[tt - 1][i - 1][j - 1] = 0;	// Eta macchine e zero
					}
				}
				cEntry += W2( 1, j ) + n_mach( j ) * p1( 1, ( int ) fornit( jjj ) ) + Nm( 1, j );// entry cost
			}
			else if ( flagENTRY == 2 || flagENTRY == 3)	// Entra impresa medio piccola
			{
				rnd = RND;
				rnd = kinf + rnd*(ksup - kinf);						// Estraggo da U(Kinf,Ksup)
				Ke(j) = rnd*Km;									// Impresa entra con frazione K medio
				Ke(j) = floor(Ke(j) / dim_mach)*dim_mach;			// Arrotondo per difetto
				if (Ke(j) <= 0)									// Impresa deve avere almeno 1 macchina
					Ke(j) = dim_mach;
				rni = int(fornit(j));
				if (A1(rni) <= 0)
					plog("\n ERRORE: A1=0!!!");
				// define entrant initial free cash (1 period opex or default minimum)
				double cash = max( u * Ke( j ) * ( 1 + theta ) * w( 1 ) / A1( rni ), W20 * ppi( 1 ) );
				// W2 deve permettere di finanziare K e produzione primi 2 periodi
				W2( 1, j ) = Ke( j ) / dim_mach * p1( 1, rni ) + cash;
				W2(2, j) = W2(1, j);
				N(1, j) = 0;
				N(2, j) = 0;
				Nm(1, j) = 0;
				Nm(2, j) = 0;
				f2(1, j) = 0;
				f2(2, j) = 0;
				f2(3, j) = 0;
				mu2(1, j) = mi2;
				mu2(2, j) = mi2;
				E2(1, j) = 0;
				E2(2, j) = 0;
				D2(1, j) = 0;
				D2(2, j) = 0;
				D2(3, j) = 0;
				D2(4, j) = 0;
				D2(5, j) = 0;
				De(1, j) = 0;
				De(2, j) = 0;
				De(3, j) = 0;
				A2(j) = 0;
				c2(1, j) = 0;
				c2(2, j) = 0;
				Q2(1, j) = 0;
				Q2(2, j) = 0;
				S2(1, j) = 0;
				S2(2, j) = 0;
				l2(j) = 1;
				K(j) = 0;
				p2(1, j) = pmin;
				p2(2, j) = pmin;
				mol(j) = 0;
				n_mach(j) = 0;
				for (i = 1; i <= N1; i++)
				{
					for (tt = t0; tt <= t; tt++)
					{
						g[tt - 1][i - 1][j - 1] = 0;
						gtemp[tt - 1][i - 1][j - 1] = 0;
						g_c[tt - 1][i - 1][j - 1] = 0;
						age[tt - 1][i - 1][j - 1] = 0;	// Eta macchine e zero
					}
				}
				cEntry += W2( 1, j );					// entry cost
			}
			else
			{
				plog("\n ERRORE: flagENTRY!!!");
			}
		}
	}

	if (next2 > nextmax2)
		nextmax2 = next2;

	ColumnVector ftot(3);							// Somma market share
	ftot = 0;										// Riscaliamo quote mercato
	
	for (j = 1; j <= N2; j++)
	{
		ftot(1) += f2(1, j);
		ftot(2) += f2(2, j);
		ftot(3) += f2(3, j);
	}

	if ( ftot(1) > 1.2 )
		LOG( "\n Severe market share redistribution (>20%) (t=%d)", t );
	
	for (j = 1; j <= N2; j++)
	{
		f2(1, j) = ftot(1) > 0 ? f2(1, j) / ftot(1) : 1 / ( double ) N2;
		f2(2, j) = ftot(2) > 0 ? f2(2, j) / ftot(2) : f2(1, j);
		f2(3, j) = ftot(3) > 0 ? f2(3, j) / ftot(3) : f2(2, j);
	}

	for (i = 1; i <= N1; i++)
	{
		// save orders history before shuffling customers lists again
		for ( int h = nexit1; h > 1; --h )
			nclient( h, i ) = nclient( h - 1, i );

		nclient(1, i) = 0;
		for (j = 1; j <= N2; j++)
			nclient(1, i) += Match(j, i);
	}
	for (i = 1; i <= N1; i++)
	{
		if (nclient(1, i) == 0)
		{
			stepbis = step;
			while (stepbis > 0)						// Creazione lista clienti
			{
				rni = int(RND * 10000) % N2 + 1;
				if (Match(rni, i) == 0)
				{
					Match(rni, i) = 1;
					stepbis--;
				}
			}
		}
	}

	for (i = 1; i <= N1; i++)
	{
		nclient(1, i) = 0;
		for (j = 1; j <= N2; j++)
			nclient(1, i) += Match(j, i);
	}

	double f2check = 0;
	Creal = cpi( 1 ) > 0 ? Cons / cpi( 1 ) : Cons / cpi( 2 );
	
	for (j = 1; j <= N2; j++)
	{
		// assess potential demand in the period (after entry)
		D2pot( 1, j ) = Creal * f2( 1, j );
		
		f2check += f2(1, j);
		
		machtemp = n_mach(j);
		contmach = 0;
		for (i = 1; i <= N1; i++)
		{
			for (tt = t0; tt <= t; tt++)
			{
				machtemp -= g[tt - 1][i - 1][j - 1];
				contmach += g[tt - 1][i - 1][j - 1];
			}
		}
		if ( ( int ) machtemp != 0)
		{
			LOG( "\n K != g[] (t=%d/firm2=%d): extra_mach=%.0lf", t, j, machtemp);
			n_mach(j) = round( contmach );
			K(j)=n_mach(j)*dim_mach;
		}
	}
	
	if ( f2check < 0.999 || f2check > 1.001 )
		LOG( "\n Invalid m.s. sum (t=%d): f2tot=%.3lf", t, f2check );
}
