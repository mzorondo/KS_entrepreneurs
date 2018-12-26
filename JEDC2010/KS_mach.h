void MACH( void )	// Imprese consumption-good ricevono macchine e aggiornano quantita. Se non hanno soldi muoiono					

{
	DebRestTot2 = DebRestSup2 = 0;						// total and supply debt restriction accumulators
	
	double N2eff = F2(1);								// Numero imprese effettivo
	double skill = 1;									// skill level (default is 1)
	double newRestTot, newRestSup, newDeb;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
														// Ke puo essere > 0 solo se entry nel settore 2
		if ( Ke(j) > 0 )								// Se impresa e appena entrata non ha K e non e
			N2eff--;									// calcolata nel numero imprese effettivo

	if ( N2eff == 0 )
		PLOG( "\n ERROR: nessun sopravvissuto settore 2 (t=%d)!", t );

	flag = 0;
	p1m = 0;
	c1m = 0;
	S1m = 0;
	Bm = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{													// Costi unitari macchine esistenti
		S1(1, i) = 0;

		if ( A( t, i ) == 0 || B1( i ) == 0 )
		{
			A( t, i ) = Am2;
			B1( i ) = Am2;
			PLOG( "\n ERROR: A == 0 (t=%d/firm1=%d)!", t, i );
		}
		if (A1(i) <= 0)
		{
			A1(i) = 0.01;
			PLOG( "\n ERROR: A1 == 0 (t=%d/firm1=%d)!", t, i );
		}
		
		c1(i) = w1(i) / ( A1(i) * m1 );
		p1(1, i) = ( 1 + mu1 ) * c1(i);
		if (p1(1, i) < 0.01)
		{
			contppi1++;
			p1(1, i) = 0.01;
		}
		p1m += p1(2, i);
		c1m += c1(i);
		Bm += B1( i );
	}

	c1m /= F1(1);
	p1m /= F1(1);
	Bm /= F1(1);

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{				 									// Imprese ricevono macchine, 
		if ( K(j) >= 0 && EI(2, j) >= 0 )				// aggiornano stock di capitale e
			K(j) += EI(2, j);							// scrappano macchine che hanno costo produzione
		else											// superiore prezzo del periodo precedente
			PLOG( "\n ERROR: invalid expansion investment (t=%d/firm2=%d): EI=%.3g K=%.3g", t, j , EI(2, j), K(j) );
		
		for ( i = 1; i <= F1max; ++i )
			for ( tt = t0; tt <= t; ++tt )				// run over vintages from firms operating or not
				if ( A( tt, i ) > 0 )					// only if vintage was actually produced
				{
					g[tt - 1][i - 1][j - 1] = gtemp[tt - 1][i - 1][j - 1];
					g_c[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];
				}
				
		if ( ! ( K(j) >= 0 ) )							// test for negative and NaN
			PLOG( "\n ERROR: K < 0 (t=%d/firm2=%d): K=%.3g Ke=%.3g", t, j, K(j), Ke(j) );
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		c2(1, j) = 0;
		A2(j) = 0;
		
		if (Ke(j) == 0)									// Se impresa e incumbent,
		{												// calcolo nuova produttivita, costi
			n_mach(j) = round( K(j) / m2 );		// calcolo nuovo prezzo vendita e
														// costo totale macchine acquistate
			if (n_mach(j)>0)
				for ( i = 1; i <= F1max; ++i )			// run over vintages from firms operating or not  
					for ( tt = t0; tt <= t; ++tt )
						if ( A( tt, i ) > 0 )			// only if vintage was actually produced
						{
							// calculate costs using the real firm average wages
							c2(1, j) += ( 1 / skill ) * ( w2(j) / A(tt, i) )*g[tt - 1][i - 1][j - 1] / n_mach(j);
							A2(j) += skill * A(tt, i)*g[tt - 1][i - 1][j - 1] / n_mach(j);
						}
			
			if ( ! ( c2(1, j) > 0 ) || ! ( A2(j) > 0 ) )// test for positive and non-NAN
			{
				if ( n_mach(j) > 0 )
					LOG( "\n Invalid c2 or A2 (t=%d/firm2=%d)", t, j );
				c2(1, j) = c2tot;						// use average cost
				A2(j) = Am2;							// and average productivity
			}

			// update mark-up including return-to-the-average trend only if not exiting
			// and only under normal competition and operating conditions
			if ( ( f2( 2, j ) > f2min && f2( 3, j ) > f2min && Q2( 2, j ) > 0 && Q2( 3, j ) > 0 ) &&
				 ( ( f2( 2, j ) > f2( 3, j ) && Q2( 2, j ) > Q2( 3, j ) ) ||
					( f2( 2, j ) < f2( 3, j ) && Q2( 2, j ) < Q2( 3, j ) ) ) )
				mu2( 1, j ) = mu2( 2, j ) * ( 1 + upsilon * ( ( f2( 2, j ) - f2( 3, j ) ) / f2( 3, j ) ) );
			else 
				mu2( 1, j ) = mu2( 2, j );
			
			if ( ( mu2( 1, j ) <= 0 || mu2( 1, j ) >= 1 ) )
			{
				if ( mu2( 1, j ) < 10 )
				{
					LOG( "\n Mark-up out of 0-1 range (t=%d/firm2=%d): mu2=%.2lf", t, j, mu2(1, j) );
				}
				else
				{
					LOG( "\n Mark-up over 10, limited to 10 (t=%d/firm2=%d): mu2=%.2lf", t, j, mu2(1, j) );
					mu2( 1, j ) = 10;
				}
			}
			
			p2(1, j) = ( 1 + mu2(1, j) ) * c2(1, j) / s2(j);		// Nuovo prezzo (considering last period skills)
			if (p2(1, j) < 0.01)
			{
				contcpi1++;
				p2(1, j) = 0.01;
				LOG( "\n p2 < 0.01 (t=%d/firm2=%d)!!!", t, j );
			}
		}
	}
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{																		// Se impresa che produce beni di consumo non ha
		if ( ! ( fornit(j) >= 1 ) || fornit(j) > F1max )// il fornitore, perche e morto nel turno precedente
		{												// ne ottiene uno in maniera random
			if ( fornit( j ) != 0 )						// not a trivial exit?	
				LOG( "\n Invalid machine supplier (t=%d/firm2=%d): fornit=%.0lf", t, j, fornit( j ) );
			fornit(j) = rni = DRAW_FIRM( 1, false );	// random draw operating firms
			Match(j, rni) = 1;
		}

		indforn = ( int ) fornit(j);					// Indice fornitore
		if (I(2, j) > 0)
		{
			Cmach(j) = p1(2, indforn) * I(2, j) / m2;	// Costo totale macchine
			S1m += I(2, j) / m2;
		}
		else 
			Cmach(j) = 0;
		
		Debmax2(j) = Lambda * S2(2, j);					// Limite debito imprese
		if ( Lambda * NW2(2, j) > Debmax2(j) )
			Debmax2(j) = Lambda*NW2(2, j);
		
		// define an absolute floor to maximum debt prudential limit
		Debmax2( j ) = max( Debmax2( j ), LambdaMin * PPI( 1 ) / ppi0 );
		
		newRestTot = newRestSup = newDeb = 0;
		
		if ( bank2[ j ] < 1 || bank2[ j ] >= ( int ) TCfree2.size( ) )
			PLOG( "\n ERROR: invalid bank (t=%d/firm2=%d): bank=%d", t, j, bank2[ j ] );

		if ( Debmax2(j) > Deb2(2, j) )
		{
			debres2(j) = Debmax2(j) - Deb2(2, j);
			// limit credit to available money at the bank for sector 2
			if ( debres2( j ) > TCfree2[ bank2[ j ] ] && TCfree2[ bank2[ j ] ] > -0.1 )
			{
				newRestSup = debres2( j ) - TCfree2[ bank2[ j ] ];
				debres2( j ) = TCfree2[ bank2[ j ] ];
			}
		}
		else 
		{
			Debmax2(j) = Deb2(2, j);
			debres2(j) = 0;
		}
		
		if ( NW2(2, j) >= Cmach(j) )					// Ricchezza >= costo macchine
		{
			newRestSup = 0;								// credit supply restriction didn't affect
			NW2(1, j) = NW2(2, j) - Cmach(j);
			if ( indforn > 0 )
				S1(1, indforn) += Cmach(j);
		}
		else											// Ricchezza < costo macchine
		{
			if ( Cmach(j) <= NW2(2, j) - 1 + debres2(j) )	// Nuovo debito permette pagare 	
			{											// macchine
				newDeb = Cmach(j) - NW2(2, j) + 1;
				Deb2(1, j) += newDeb;					// adjust debt stock
				debres2(j) -= newDeb;
				newRestSup = 0;							// credit supply restriction didn't affect
				NW2(1, j) = 1;
				if (indforn > 0)
					S1(1, indforn) += Cmach(j);
			}
			else										// Debito non sufficiente a pagare
			{											// macchine
				if ( indforn > 0 )
				{
					// firm pay as much as possible
					double pay = max( NW2(2, j) + debres2(j), 0 );
					S1(1, indforn) += pay;
					newRestTot = Cmach(j) - pay;		// total credit restriction
					newRestSup = min( newRestSup, newRestTot );	// supply restriction component
					newDeb = debres2(j);
					Deb2(1, j) += newDeb;
				}
				else
					PLOG( "\n ERROR: No machine supplier assigned (t=%d/firm2=%d)!", t, j );
				
				NW2(1, j) = 0;							// Impresa manifatturiera muore
				debres2(j) = 0;
			}
		}
			
		if ( TCfree2[ bank2[ j ] ] > -0.1 )				// total credit limit active?
			TCfree2[ bank2[ j ] ] -= newDeb;			// adjust bank credit
		DebRestSup2 += newRestSup;						// global credit restriction accumulators
		DebRestTot2 += newRestTot;

		if ( Deb2(1, j) > Debmax2(j) + 1 )
			LOG( "\n Deb2 > Debmax2 (t=%d/firm2=%d): Deb2=%.0lf Debmax2=%.0lf", t, j, Deb2(1, j), Debmax2(j) );
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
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
				K(j) = n_mach(j) * m2;
			}
		}
	}
}
