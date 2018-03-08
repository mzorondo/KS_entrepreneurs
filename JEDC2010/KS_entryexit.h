void ENTRYEXIT(void)								// Entrata - uscita imprese
{
	flag = 2;
	NW1m = 0;
	NW2m = 0;
	Km = 0;
	next1 = 0;
	next2 = 0;
	nent1 = 0;
	nent2 = 0;
	ind_ee1 = 0;
	ind_ee2 = 0;
	die = 0;
	Kexp = 0;
	cEntry = 0;
	cExit = 0;
	BadDeb.assign( B + 1, 0 );							// bank losses in period
	ColumnVector orders( F1max );					// count total orders in the last nexit1 periods
	ColumnVector share( F2max );					// maximum market share in the last nexit2 periods
	orders = 0;
	share = 0;
	int nexit1MS = 0, nexit1W = 0, nexit2MS = 0, nexit2W = 0;	// exit statistics
	int b1, b2, F2eff = 0;
	double netLoss;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		for ( int k = 1; k <= nexit1; ++k )
			orders( i ) += nclient( k, i );
		
		if ( orders( i ) >= exit1 && NW1(1, i) > 0 )
			NW1m += NW1(1, i);
		else
		{
			ind_ee1(i) = 1;							// Se impresa muore ee1 = 1
			F1(1)--;								// update current number of firms in sector 1
			netLoss = Deb1(1, i) - NW1(1, i);		// account closing balances
			BadDeb[ bank1[ i ] ] += netLoss * Deb10ratio;	// bank burden
			cExit += netLoss * ( 1 - Deb10ratio );	// shareholders burden

			if ( ! ( orders( i ) >= exit1 ) )		// keep exit statistics
				nexit1MS++;
			else
				if ( ! ( NW1(1, i) > 0 ) )
					nexit1W++;
		}
	}
	
	if ( F1(1) <= 0 )								// prevent killing all firms (keep larger)
	{
		LOG( "\n One firm kept in sector 1 (t=%d)", t );
		
		double bestOrders = -1;
		int bestFirm = 1;
		
		// find the best dead firm
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if ( orders( i ) > bestOrders )
			{
				bestFirm = i;
				bestOrders = orders( i );
			}
			
		ind_ee1( bestFirm ) = 0;					// "revive" best firm found
		F1(1) = 1;									// update current number of firms in sector 1
		NW1(1, bestFirm) = NW10 * ppi(1);			// provide new capital
		NW1m += NW1(1, bestFirm);
		Deb1(1, bestFirm) = NW1(1, bestFirm) * Deb10ratio;
		cEntry += NW1( 1, bestFirm ) * ( 1 - Deb10ratio );	// revival equity
	}
	
	NW1m /= F1(1);

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		for ( int k = 1; k <= nexit2; ++k )
			share( j ) += f2( k, j );				// compute accumulated market share in nexit2 periods
		
		if ( ( share( j ) >= exit2 && NW2(1, j) > 0 ) || Ke(j) > 0 )
		{											// Exit condition or impresa e entrata nel turno precedente
			if ( Ke(j) == 0 )						// account only opereting firms
			{
				Km += K(j);
				NW2m += NW2(1, j);
				F2eff++;
			}
		}
		else
		{
			ind_ee2(j) = 1;							// Se impresa muore, ee2 = 1
			F2(1)--;								// update current number of firms in sector 2
			netLoss = Deb2(1, j) - NW2(1, j);		// account closing balances
			BadDeb[ bank2[ j ] ] += netLoss * Deb20ratio;	// bank burden
			cExit += netLoss * ( 1 - Deb20ratio );	// shareholders burden
			
			if ( ! ( share( j ) >= exit2 ) )		// keep exit statistics
				nexit2MS++;
			else
				if ( ! ( NW2(1, j) > 0 ) )
					nexit2W++;
		}
	}

	if ( F2eff <= 0 )								// prevent killing all firms (keep largest)
	{
		LOG( "\n One firm kept in sector 2 (t=%d)", t );
		
		double bestK = -1;
		int bestFirm = 1;
		
		// find the largest dead firm
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			if ( K( j ) > bestK )
			{
				bestFirm = j;
				bestK = K( j );
			}
			
		ind_ee2( bestFirm ) = 0;					// "revive" largest firm found
		F2(1)++;		 							// update current number of firms in sector 2
		F2eff = 1;
		NW2( 1, bestFirm ) = NW20 * ppi( 1 );		// provide new capital and "forgive" debt
		f2( 1, bestFirm ) = 1;						// firm takes all market
		
		double newKcost = 0;
		if ( K( bestFirm ) < K0 * ppi( 1 ) )		// if too few machines, provide new machines
		{
			double newMach = floor( K0 * ppi( 1 ) / dim_mach );
			n_mach( bestFirm ) += min( newMach, 1000 );
			K( bestFirm ) = n_mach( bestFirm ) * dim_mach;
			i = fornit( bestFirm ) = DRAW_FIRM( 1, true );
			Match( bestFirm, i ) = 1;
			g[t - 1][i - 1][bestFirm - 1] = newMach;	
			gtemp[t - 1][i - 1][bestFirm - 1] = newMach;
			g_c[t - 1][i - 1][bestFirm - 1] = newMach;
			age[t - 1][i - 1][bestFirm - 1] = 1;
			LOG( "\n Last firm in sector 2 had no machine (t=%d)", t );
			newKcost = newMach * p1( 1, i );
		}
		Km += K( bestFirm );
		NW2m += NW2(1, bestFirm);
		double totInv = NW2( 1, bestFirm ) + newKcost;
		Deb2( 1, bestFirm ) = totInv * Deb20ratio;
		cEntry += totInv * ( 1 - Deb20ratio );		// revival equity
	}
	
	NW2m /= F2eff;
	Km /= F2eff;
	
	if ( ( double ) ( nexit1MS + nexit1W ) / ( nexit1MS + nexit1W + F1(1) ) > 0.3 || 
		 ( double ) ( nexit2MS + nexit2W ) / ( nexit2MS + nexit2W + F2(1) ) > 0.2 )
		LOG( "\n Too many exits (t=%d): nexit1=%d/%.0lf%%%% (MS=%d NW=%d)  nexit2=%d/%.0lf%%%% (MS=%d NW=%d)",
			 t, nexit1MS + nexit1W, 100 * ( nexit1MS + nexit1W ) / ( nexit1MS + nexit1W + F1(1) ), 
			 nexit1MS, nexit1W, nexit2MS + nexit2W, 
			 100 * ( nexit2MS + nexit2W ) / ( nexit2MS + nexit2W + F2(1) ), nexit2MS, nexit2W );
			 
	// compute the expected number of entrants and the probability of entry in both sectors
	// there is a random uniformly distributed probability component [-1,1] plus a market conditions
	// component [-1,1] (measured by the change of firms' liquid assets vs. debt ratio)
	MC1(1) = log( NWtot1 + 1 ) - log( Debtot1 + 1 );	// update market conditions indexes
	MC2(1) = log( NWtot2 + 1 ) - log( Debtot2 + 1 );

	b1 = ceil( F1(2) * ( ( 1 - omicron ) * ( x21inf + RND * ( x21sup - x21inf ) ) + 
						   omicron * min( max( MC1(1) - MC1(2), x21inf ), x21sup ) ) );
	b2 = ceil( F2(2) * ( ( 1 - omicron ) * ( x22inf + RND * ( x22sup - x22inf ) ) + 
						   omicron * min( max( MC2(1) - MC2(2), x22inf ), x22sup ) ) );
							   
	// apply the return-to-the-average stickness shocks to the number of firms
	double stick1, stick2;
	b1 -= stick1 = ( F1( 1 ) / F10 - 1 ) * F10 * flagFxStick * RND;
	b2 -= stick2 = ( F2( 1 ) / F20 - 1 ) * F20 * flagFxStick * RND;
	
	if ( F1(1) + b1 < F1min )						// ensure minimum floor is enforced
		b1 = F1min - F1(1);
	if ( F2(1) + b2 < F2min )
		b2 = F2min - F2(1);

//	PLOG( "\n t=%d:  F1=%.0lf E1=%d MC1=%.2lf d_mc1=%.2lf st1=%.2lf   F2=%.0lf E2=%d MC2=%.2lf d_mc2=%.2lf st2=%.2lf", 
//		  t, F1(1), b1, MC1(1), min( max( MC1(1) - MC1(2), -1 ), 1 ), stick1,
//		  F2(1), b2, MC2(1), min( max( MC2(1) - MC2(2), -1 ), 1 ), stick2 );

	if ( flagENTRY >= 2 )							// Se entry settore 2 non e random copy
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
			if ( Ke(j) > 0 && ! ind_ee2(j) )		// chi entra al tempo t-1, dovra avere
			{										// quota mercato e domanda attesa al tempo t+1
				f2(1, j) = Ke(j) / ( Km * F2eff );	// Per cui alla fine del tempo t, diamo
				if (f2(1, j) < exit2)				// quota di mercato proporzionale al K dei 
					f2(1, j) = exit2;				// sopravvissuti e mettiamo un flag per fare
				f2(2, j) = f2(1, j);				// che al tempo t+1 la domanda attesa coincida
				f2(3, j) = f2(1, j);				// con capacita produttiva desiderata
				Kexp(j) = 1;
			}

	Ke = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{												// Se fornitore impresa beni di consumo muore, l'impresa
		indforn = int(fornit(j));					// rimane senza fornitore e le macchine ordinate non
		if ( ind_ee1( indforn ) && ! ind_ee2(j) )	// vengono consegnate
		{
			for (i = 1; i <= F1max; i++)
				for ( tt = t0; tt <= t; ++tt )
					if ( A( tt, i ) > 0 )			// only if vintage was actually produced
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
			fornit(j) = 0;							// Fornitore assegnato turno successivo					
		}
	}

	// take firms in sector 1 out of the market (re-entering is decided later)
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); i = *it1 )	// operating firms only
		if ( ind_ee1(i) == 1 )						// Condizione di uscita
		{
			next1++;
			ind_op1( i ) = 0;						// firm not operating
			ind_ee1( i ) = 0;						// firm not entering (yet)
			it1 = op1.erase( it1 );					// remove from operating list (domestic)
			op1w.erase( find( op1w.begin(), op1w.end(), i ) );	// remove from worldwide list

			for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
				Match(j, i) = 0;					// Se impresa muore, cancello i suoi clienti
													// e la elimino dai fornitori delle imprese
													// che producono beni di consumo
			A(t, i) = 0;							// machines in this vintage are never delivered
			B1(i) = 0;
			A1(i) = 0;
			c1(i) = 0;
			NW1.Column(i) = 0;
			Deb1.Column(i) = 0;
			p1.Column(i) = 0;
			f1.Column(i) = 0;
			size1.Column(i) = 0;
			nclient.Column(i) = 0;
			bank1[ i ] = 0;
		}
		else
			it1++;

	// firms out of the market in sector 1 evaluate entering
	for ( i = 1; i <= F1max; ++i )					// check out of market firms for entering next period  
		if ( ind_op1( i ) == 0 && b1 > 0 )			// if non operational and there's space to enter in t
		{
			nent1++;
			b1--;									// adjust entrants missing
			ind_ee1( i ) = 1;						// firm is entering	
			ind_op1( i ) = 1;						// and is now operating
			
			if ( flagENTRY == 0 || flagENTRY == 2 )	// Random Copy (if possible)
			{										// Entrata: copia di un'impresa esistente (if any)
				iii = DRAW_FIRM( 1, true );			// Entrata: copia di un'impresa esistente (if any)
				
				A(t, i) = B1(iii);
				B1(i) = B1(iii);
				A1(i) = A1(iii);
				c1(i) = c1(iii);
				NW1.Column(i) = NW1.Column(iii);
				p1.Column(i) = p1.Column(iii);
				size1.Column(i) = size1.Column(iii);
			}
			else									// Entra impresa medio piccola
			{
				rnd = Phi3 + RND * ( Phi4 - Phi3 );	// Estraggo da U(Phi3,Phi4)
				NW1.Column(i) = rnd * NW1m;			// Impresa entra con frazione W media

				if ( flagFRONT == 1 && ( flagFRONTEX == 0 || flagFRONTEX == 2 ) )
				{									// Frontiera Esogena
					rnd = betadev(alpha2, beta2);	// Estraggo da Beta(b_a,b_b)
					B1(i) = rnd * B1front(2);			// Impresa entra con frazione
					rnd = betadev(alpha2, beta2);	// produttivita frontiera
					A1(i) = rnd * A1front(2);     
				}
				else								// Prod. agganciata a incumbent
				{									// e frontiera endogena
					rnd = betadev(alpha2, beta2);	// Estraggo da Beta(b_a,b_b)
					B1(i) = rnd * B1top(2) * (1 + x5);// Impresa entra con frazione
					rnd = betadev(alpha2, beta2);	// produttivita data da
					A1(i) = rnd * A1top(2) * (1 + x5);	// impresa miglore * (1+x5)
				}

				A(t, i) = B1(i);
				if (A1(i) > 0)
					c1(i) = w(2) / (A1(i) * a);
				else 
					PLOG( "\n ERROR: A1 == 0 (t=%d/firm1=%d)!", t, i );
				
				p1.Column(i) = (1 + mu1) * c1(i);

				if (B1(i) > B1max && A1(i) > A1max)
					contBentry++;
			}

			F1(1)++;								// update number of firms
			op1.push_back( i );						// add firm to the lists
			op1w.push_front( i );

			// fair client share (at least 1 if possible)										
			int clients = max( 1, F20 / F10 ), tclients = clients, tries = 2 * F2max;
			while ( clients > 0 && tries > 0 )		// Creazione lista clienti
			{
				rni = DRAW_FIRM( 2, true );			// random draw operating firms
				if ( Match( rni, i ) == 0 )
				{
					Match( rni, i ) = 1;
					clients--;
				}
				tries--;
			}
			
			nclient.Column( i ) = tclients - clients;	// # clienti = F2(1)/F1(1)
			S1.Column(i) = p1(1, i) * ( tclients - clients );// Se progr. tecn e endogeno, S1 determina quanto R&D
														// fa impresa appena entrata (1 machine/client)
			Deb1.Column( i ) = NW1(1, i) * Deb10ratio;	// borrow uncovered capital
			cEntry += NW1(1, i) * ( 1 - Deb10ratio );	// account entry equity
		}

	if (next1 > nextmax1)
		nextmax1 = next1;

	// take firms in sector 2 out of the market (re-entering is decided later)
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); j = *it2 )	// operating firms only
		if ( ind_ee2(j) == 1 )						// Condizione di uscita
		{
			next2++;
			ind_op2( j ) = 0;						// firm not operating
			ind_ee2( j ) = 0;						// firm not entering (yet)
			it2 = op2.erase( it2 );					// remove from operating list

			indforn = int( fornit(j) );				// Impresa macchinari perde cliente
			if ( indforn > 0 )
			{
				if ( flagdie == 1 )
					die(indforn) += p1(1, indforn) * I(1, j);
				Match(j, indforn) = 0;	
				fornit(j) = 0;
			}
			
			A2(j) = 0;
			K(j) = 0;
			Kexp(j) = 0;
			n_mach(j) = 0;
			l2(j) = 1;
			mol(j) = 0;
			EI.Column(j) = 0;						// Chi entra non ha investito...
			SI.Column(j) = 0;
			I.Column(j) = 0;
			Deb2.Column(j) = 0;						// ... e non ha debiti
			E2.Column(j) = 0;
			NW2.Column(j) = 0;
			D2.Column(j) = 0;
			D2pot.Column(j) = 0;
			De.Column(j) = 0;
			Q2.Column(j) = 0;
			S2.Column(j) = 0;
			N.Column(j) = 0;
			Nm.Column(j) = 0;
			c2.Column(j) = 0;
			p2.Column(j) = 0;
			mu2.Column(j) = 0;
			f2.Column(j) = 0;
			size2.Column(j) = 0;
			bank2[ j ] = 0;
				
			for ( i = 1; i <= F1max; ++i )			// run over vintages from firms operating or not  
				for ( tt = t0; tt <= t; ++tt )
					if ( A( tt, i ) > 0 )			// only if vintage was actually produced
					{
						g[tt - 1][i - 1][j - 1] = 0;
						gtemp[tt - 1][i - 1][j - 1] = 0;
						g_c[tt - 1][i - 1][j - 1] = 0;
						age[tt - 1][i - 1][j - 1] = 0;
					}
		}
		else
			it2++;
			
	// firms out of the market in sector 2 evaluate entering
	for ( j = 1; j <= F2max; ++j )					// check out of market firms for entering next period  
		if ( ind_op2( j ) == 0 && b2 > 0 )			// if non operational and there's space to enter in t
		{
			nent2++;
			b2--;									// adjust entrants missing
			ind_ee2( j ) = 1;						// firm is entering	
			ind_op2( j ) = 1;						// and is now operating
			
			rni = fornit(j) = DRAW_FIRM( 1, false );// fornitore casuale
			Match( j, rni ) = 1;
			
			if ( flagENTRY == 0 || flagENTRY == 1 )	// Entata Random Copy (if possible)
			{
				jjj = DRAW_FIRM( 2, true );			// Indice impresa da copiare

				A2(j) = A2(jjj);
				K(j) = K(jjj);
				n_mach(j) = n_mach(jjj);
				l2(j) = l2(jjj);
				mol(j) = mol(jjj);
				E2.Column(j) = E2.Column(jjj);
				NW2.Column(j) = NW2.Column(jjj);
				D2.Column(j) = D2.Column(jjj);
				D2pot.Column(j) = D2pot.Column(jjj);
				De.Column(j) = De.Column(jjj);
				Q2.Column(j) = Q2.Column(jjj);
				S2.Column(j) = S2.Column(jjj);		// Serve per avere limite massimo indebitamento
				N.Column(j) = N.Column(jjj);
				Nm.Column(j) = Nm.Column(jjj);
				c2.Column(j) = c2.Column(jjj);
				p2.Column(j) = p2.Column(jjj);
				mu2.Column(j) = mu2.Column(jjj);
				f2.Column(j) = f2.Column(jjj);
				size2.Column(j) = size2.Column(jjj);
				
				for ( i = 1; i <= F1max; ++i )		// run over vintages from firms operating or not  
					for ( tt = t0; tt <= t; ++tt )	// Non avendo investito lo stock di capitale
						if ( A( tt, i ) > 0 )		// e costante
						{
							g[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][jjj - 1];
							gtemp[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][jjj - 1];
							g_c[tt - 1][i - 1][j - 1] = g_c[tt - 1][i - 1][jjj - 1];
							age[tt - 1][i - 1][j - 1] = 0;	// Eta macchine e zero
						}
				
			
				double totInv = NW2( 1, j ) + n_mach( j ) * p1( 1, ( int ) fornit( jjj ) ) + Nm( 1, j );	// entry cost
				Deb2.Column( j ) = totInv * Deb20ratio;	// borrow uncovered capital
				cEntry += totInv * ( 1 - Deb20ratio );	// account entry equity
			}
			else									// Entra impresa medio piccola
			{
				rnd = Phi1 + RND * ( Phi2 - Phi1 );	// Estraggo da U(Kinf,Ksup)
				Ke(j) = rnd * Km;					// Impresa entra con frazione K medio
				Ke(j) = floor(Ke(j) / dim_mach) * dim_mach;	// Arrotondo per difetto
				if (Ke(j) <= 0)						// Impresa deve avere almeno 1 macchina
					Ke(j) = dim_mach;
					
				if (B1(rni) <= 0)
					PLOG( " \n ERROR: B1 == 0 (t=%d/firm1=%d)!", t, rni );
				// define entrant initial free cash (1 period opex or default minimum)
				double cash = max( u * Ke( j ) * ( 1 + iota ) * w( 1 ) / B1( rni ), NW20 * ppi( 1 ) );
				// NW2 deve permettere di finanziare K e produzione primi 2 periodi
				NW2.Column( j ) = Ke( j ) / dim_mach * p1( 1, rni ) + cash;
//				mu2.Column(j) = Mutot;
				mu2.Column(j) = mu20;
//				p2.Column(j) = cpi;
				p2.Column(j) = pmin;
				
				Deb2.Column( j ) = NW2( 1, j ) * Deb20ratio;// borrow uncovered capital
				cEntry += NW2( 1, j ) * ( 1 - Deb20ratio );	// account entry equity
			}
			
			F2(1)++;								// update number of firms
			op2.push_back( j );						// add firm to the lists
		}

	if (next2 > nextmax2)
		nextmax2 = next2;

	ColumnVector ftot(3);							// Somma market share
	ftot = 0;										// Riscaliamo quote mercato
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		ftot(1) += f2(1, j);
		ftot(2) += f2(2, j);
		ftot(3) += f2(3, j);
	}

	if ( ftot(1) > 1.2 )
		LOG( "\n Severe market share redistribution (>20%%%%) (t=%d)", t );
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		f2(1, j) = ftot(1) > 0 ? f2(1, j) / ftot(1) : 1 / ( double ) F2(1);
		f2(2, j) = ftot(2) > 0 ? f2(2, j) / ftot(2) : f2(1, j);
		f2(3, j) = ftot(3) > 0 ? f2(3, j) / ftot(3) : f2(2, j);
	}

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		// save orders history before shuffling customers lists again
		for ( int h = 10; h > 1; --h )
			nclient( h, i ) = nclient( h - 1, i );

		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			nclient(1, i) += Match(j, i);
	}
	
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
		if (nclient(1, i) == 0)
		{
			int clients = max( 1, F20 / F10 ), tries = 2 * F2max;
			while ( clients > 0 && tries > 0 )		// Creazione lista clienti
			{
				rni = DRAW_FIRM( 2, false );		// random draw operating firms
				if (Match( rni, i ) == 0)
				{
					Match( rni, i ) = 1;
					clients--;
				}
				tries--;
			}
		}

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			nclient(1, i) += Match(j, i);
	}

	double f2check = 0;
	Creal = ( cpi( 1 ) > 0 ) ? Cons / cpi( 1 ) : Cons / cpi( 2 );
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		// assess potential demand in the period (after entry)
		D2pot( 1, j ) = Creal * f2( 1, j );
		
		f2check += f2(1, j);
		
		machtemp = n_mach(j);
		contmach = 0;
		for ( i = 1; i <= F1max; ++i )				// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )
				if ( A( tt, i ) > 0 )				// only if vintage was actually produced
				{
					machtemp -= g[tt - 1][i - 1][j - 1];
					contmach += g[tt - 1][i - 1][j - 1];
				}

		machtemp = floor( machtemp );
		if ( machtemp != 0 )
		{
			LOG( "\n Adjusting K matrix (t=%d/firm2=%d): extra_mach=%d", t, j, ( int ) machtemp );
			
			contmach = round( contmach );
			if ( ! ( contmach >= 0 ) )				// test for negative and NaN
			{
				PLOG( "\n ERROR: invalid machine count (t=%d/firm2=%d): contmach=%d n_mach=%d", t, j , ( int ) contmach, ( int ) n_mach(j) );
			}
			else
			{
				n_mach(j) = contmach;
				K(j) = n_mach(j) * dim_mach;
			}
		}
	}
	
	if ( f2check < 0.999 || f2check > 1.001 )
		LOG( "\n Invalid m.s. sum (t=%d): f2tot=%.3lf", t, f2check );
}
