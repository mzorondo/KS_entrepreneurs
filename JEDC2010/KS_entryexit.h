void ENTRYEXIT(void)									// Entrata - uscita imprese
{
	flag = 2;
	ee1 = 0;
	ee2 = 0;
	W1m = 0;
	W2m = 0;
	Km = 0;
	nwm1 = 0;
	nwm2 = 0;
	next1 = 0;
	next2 = 0;
	ind_ee1 = 0;
	ind_ee2 = 0;
	die = 0;
	Kexp = 0;
	f2exit = 0;
	n2exit = 0;
	Em2(1) = 0;
	ColumnVector orders( N1 );			// count total orders in the last nexit1 periods
	orders = 0;
	// exit statistics
	int nexit1MS = 0, nexit1W = 0, nexit2MS = 0, nexit2W = 0, nexit2Q = 0;

	for (i = 1; i <= N1; i++)
	{
		for ( int k = 1; k <= nexit1; ++k )
			orders( i ) += nclient( k, i );
		
		if ( orders( i ) >= exit1 && W1(1, i) > 0 )
		{
			W1m += W1(1, i);
			nwm1++;						// Numero imprese sopravvissute industria 1
		}
		else
		{
			int ord = orders( i ), nclient1 = nclient( 1, i ), nclient2 = nclient( 2, i ), nclient3 = nclient( 3, i ), nclient4 = nclient( 4, i );
			double W1i = W1(1, i);
			
			ind_ee1(i) = 1;				// Se impresa muore ee1 = 1

			if ( ! ( orders( i ) >= exit1 ) )	// keep exit statistics
				nexit1MS++;
			else
				if ( ! ( W1(1, i) > 0 ) )
					nexit1W++;
		}
	}
	
	if (nwm1 == 0)							// prevent killing all firms (keep larger)
	{
		LOG( "\n Almost all firms in sector 1 killed (t=%d)", t );
		
		double bestOrders = -1;
		int bestFirm = 1;
		for ( i = 1; i <= N1; ++i )			// find the best dead firm
			if ( ind_ee1( i ) == 1 && orders( i ) > bestOrders )
			{
				bestFirm = i;
				bestOrders = orders( i );
			}
		ind_ee1( bestFirm ) = 0;			// "revive" best firm found
		W1(1, bestFirm) = W10*ppi(1);		// provide new capital and "forgive" debt
		Deb1(1, bestFirm) = 0;
		W1m += W1(1, bestFirm);
		nwm1++;								// Numero imprese sopravvissute industria 1
	}
	
	W1m /= nwm1;

	for (j = 1; j <= N2; j++)
	{
		if (f2(1, j) >= exit2 && W2(1, j) > 0 && Q2(1, j) >= 1 )
		{
			Km += K(j);
			W2m += W2(1, j);
			nwm2++;						// Numero imprese sopravvissute industria 2
		}
		else
		{
			if (Ke(j) == 0)				// Impresa non e entrata nel turno precedente
			{
				ind_ee2(j) = 1;			// Se impresa muore, ee2 = 1
				
				if ( ! ( f2(1, j) >= exit2 ) )	// keep exit statistics
					nexit2MS++;
				else
					if ( ! ( W2(1, j) > 0 ) )
						nexit2W++;
					else
						if ( ! ( Q2(1, j) >= 1 ) )
							nexit2Q++;
			}
		}
	}

	if ( nwm2 == 0 )						// prevent killing all firms (keep largest)
	{
		LOG( "\n Warning: almost all firms in sector 2 killed (t=%d)", t );
		
		double bestK = -1;
		int bestFirm = 1;
		for ( j = 1; j <= N2; ++j )			// find the largest dead firm
			if ( ind_ee2( j ) == 1 && K( j ) > bestK )
			{
				bestFirm = j;
				bestK = K( j );
			}
		ind_ee2( bestFirm ) = 0;			// "revive" largest firm found
		W2( 1, bestFirm ) = W20 * ppi( 1 );	// provide new capital and "forgive" debt
		Deb2( 1, bestFirm ) = 0;
		f2( 1, bestFirm ) = 1;				// firm takes all market
		if ( K( bestFirm ) < K0 * ppi( 1 ) )// if too few machines, provide new machines
		{
			long newMach = ( long ) floor( K0 * ppi( 1 ) / dim_mach );
			n_mach( bestFirm ) += newMach;
			K( bestFirm ) = n_mach( bestFirm ) * dim_mach;
			i = fornit( bestFirm ) = max( 1, min( N1, int( RND * 10000 ) % N1 + 1 ) );
			if( isnan( fornit( bestFirm ) ) )// try to recover from some float point bugs
				i = fornit( bestFirm ) = 1;
			Match( bestFirm, i ) = 1;
			g[t - 1][i - 1][bestFirm - 1] = newMach;	
			gtemp[t - 1][i - 1][bestFirm - 1] = newMach;
			g_c[t - 1][i - 1][bestFirm - 1] = newMach;
			age[t - 1][i - 1][bestFirm - 1] = 1;
			LOG( "\n Last firm in sector 2 had no machine (t=%d)", t );
		}
		Km += K( bestFirm );
		W2m += W2(1, bestFirm);
		nwm2++;								// Numero imprese sopravvissute industria 1
	}
	
	W2m /= nwm2;
	Km /= nwm2;
	
	if ( ( double ) ( nexit1MS + nexit1W ) / N1 > 0.2 || ( double ) ( nexit2MS + nexit2W + nexit2Q ) / N2 > 0.2 )
		LOG( "\n Too many exits (t=%d): nexit1=%d/%d%% (MS=%d W=%d)  nexit2=%d/%d%% (MS=%d W=%d Q=%d)",
			 t, nexit1MS + nexit1W, ( int ) ( 100 * ( nexit1MS + nexit1W ) / N1 ), nexit1MS, nexit1W, 
			 nexit2MS + nexit2W + nexit2Q, ( int ) ( 100 * ( nexit2MS + nexit2W + nexit2Q ) / N2 ), 
			 nexit2MS, nexit2W, nexit2Q );

	if (flagENTRY >= 2 )							// Se entry settore 2 non e random copy
	{												// chi entra al tempo t, dovra avere
		for (j = 1; j <= N2; j++)					// quota mercato e domanda attesa al tempo t+1
		{											// Per cui alla fine del tempo t, diamo
			if (Ke(j)>0)							// quota di mercato proporzionale al K dei 
			{										// sopravvissuti e mettiamo un flag per fare
				f2(1, j) = Ke(j) / (Km*nwm2);		// che al tempo t+1 la domanda attesa coincida
				if (f2(1, j) < exit2)				// con capacita produttiva desiderata
					f2(1, j) = exit2;
				f2(2, j) = f2(1, j);
				f2(3, j) = f2(1, j);
				Kexp(j) = 1;
				f2exit += f2(1, j);
				n2exit++;
			}
		}
		if (f2exit > f2max)
			f2max = f2exit;
	}

	Ke = 0;

	for (j = 1; j <= N2; j++)					// Se fornitore impresa beni di consumo muore, l'impresa
	{											// rimane senza fornitore e le macchine ordinate non
		indforn = int(fornit(j));				// vengono consegnate
		if (ind_ee1(indforn) == 1)
		{
			if ( orders( indforn ) == 0 && W1( 1, indforn ) > 0 )
				LOG( "\n Exiting firm with customer and W1>0 (t=%d/firm1=%d)", t, indforn );
			
			for (i = 1; i <= N1; i++)
			{
				for (tt = t0; tt <= t; tt++)
				{
					gtemp[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];
				}
			}
			if (flagENTRY >= 2 && Kexp(j) == 1)	// Se impresa era appena entrata, rimane senza K...
			{									// ... muore
				Kexp(j) = 0;
				f2(1, j) = 0;
				f2(2, j) = 0;
				f2(3, j) = 0;
				LOG( "\n Impresa appena entrata non ha K x morte fornitore (t=%d/firm2=%d)", t, j );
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
			if ( orders( i ) >= 1 && W1(1, i) <= 0 )
				LOG( "\n Uscita per W1 (t=%d/firm1=%d): W1=%.3g", t, i, W1(1, i));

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
			}
			else if ( flagENTRY == 2 || flagENTRY == 3)	// Entra impresa medio piccola
			{
				rnd = RND;
				rnd = w2inf + rnd*(w2sup - w2inf);					// Estraggo da U(w2inf,w2sup)
				W2(1, j) = rnd*W2m;								// Impresa entra con frazione W media
				W2(2, j) = rnd*W2m;
				rnd = RND;
				rnd = kinf + rnd*(ksup - kinf);						// Estraggo da U(Kinf,Ksup)
				Ke(j) = rnd*Km;									// Impresa entra con frazione K medio
				Ke(j) = floor(Ke(j) / dim_mach)*dim_mach;			// Arrotondo per difetto
				if (Ke(j) <= 0)									// Impresa deve avere almeno 1 macchina
					Ke(j) = dim_mach;
				rni = int(fornit(j));
				if (A1(rni) <= 0)
					plog("\n ERRORE: A1=0!!!");
				//if (W2(1,j) < Ke(j)/dim_mach*p1(1,rni)+(u*Ke(j)*(1+theta)*w(1)/A1(rni)))
				if (W2(1, j) < Ke(j) / dim_mach*p1(1, rni) + (Ke(j)*w(1) / A1(rni)))
				{																		// W2 deve permettere di finanziare
					//Ke(j)=W2(1,j)/(p1(1,rni)/dim_mach+(u*(1+theta)*w(1)/A1(rni)));	// K e produzione primi 2 periodi
					Ke(j) = W2(1, j) / (p1(1, rni) / dim_mach + (w(1) / A1(rni)));
					Ke(j) = floor(Ke(j) / dim_mach)*dim_mach;
					if (Ke(j) <= 0)
					{
						LOG( "\n Ke=0 dopo arrotondamento, forzato Ke=1 (t=%d/firm2=%d)", t, j );
						Ke(j) = dim_mach;
						//W2(1,j)=p1(1,rni)+u*dim_mach*(1+theta)*w(1)/A1(rni);
						W2(1, j) = p1(1, rni) + dim_mach*w(1) / A1(rni);
						W2(2, j) = W2(1, j);
					}
				}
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
	for (j = 1; j <= N2; j++)
	{
		f2check += f2(1, j);
		machtemp = n_mach(j);
		for (i = 1; i <= N1; i++)
		{
			for (tt = t0; tt <= t; tt++)
			{
				machtemp -= g[tt - 1][i - 1][j - 1];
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
		plog( "\n Error: sum of market shares is inconsistent!!!" );
}
