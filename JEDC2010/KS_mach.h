void MACH(void)	// Imprese consumption-good ricevono macchine e aggiornano quantita. Se non hanno soldi muoiono					

{
	double N2eff = N2;							// Numero imprese effettivo
	double skill = 1;							// skill level (default is 1)

 	if (flagTCGEN == 1 && flagTC == 2 && t == 2)	// con progr. tecn. det. bisogna modficare
	{										// modello in modo che al tempo 2 la produttivita cresca
		plog("\n Error: flagTC=2 in Mach");
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			A(1, i) = A0*(1 + uu);
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{												// Ke puo essere > 0 solo se entry nel settore 2
		if (Ke(j)>0 && flagENTRY<2)					// non e random
			plog("\n ERRORE: entry settore 2 Ke!!!!");
		if (Ke(j)>0)												// Se impresa e appena entrata non ha K e non e
			N2eff--;											// calcolata nel numero imprese effettivo
	}

	if (N2eff == 0)
	{
		plog("\n ERRORE: nessun sopravvissuto settore 2!!!");
	}

	flag = 0;
	p1m = 0;
	c1m = 0;
	S1m = 0;
	A1m = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{												// Costi unitari macchine esistenti
		if (flagTCGEN != 2 && RD(2, i) != 0)
			plog("\n ERRORE: R&D > 0!!!");
		S1(1, i) = 0;
		for (tt = t0; tt <= t; tt++)
		{
			if (A(tt, i) == 0)
			{
				A(tt, i) = A(tt - 1, i);
				plog("\n ERRORE: A(tt,i) = 0!!!");
			}
		}
		if (A1p(i) <= 0)
		{
			A1p(i) = 0.01;
			plog("\n ERRORE: A1p(i) = 0!!!");
		}
		c1(i) = w1(i) / (A1p(i)*a);
		p1(1, i) = (1 + mi1)*c1(i);
		if (p1(1, i) < pmin)
		{
			contppi1++;
			p1(1, i) = pmin;
			if (p1(2, i) < pmin)
				p1(2, i) = pmin;
		}
		p1m += p1(2, i);
		c1m += c1(i);
		A1m += A1( i );
	}

	c1m /= N1;
	p1m /= N1;
	A1m /= N1;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{				 										// Imprese ricevono macchine, 
		flag = 0;											// aggiornano stock di capitale e
		K(j) += EI(2, j);									// scrappano macchine che hanno costo produzione superiore
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			for (tt = t0; tt <= t; tt++)					// prezzo del periodo precedente
			{
				g[tt - 1][i - 1][j - 1] = gtemp[tt - 1][i - 1][j - 1];
				g_c[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];

				if ( flagFirmLBU == 1 )					// only use skill if applicable
					skill = s2A2[tt - 1][i - 1][j - 1];	// current skill for that vintage

				if (g[tt - 1][i - 1][j - 1] > 0 && w2(j) / ( skill * A(tt, i) ) > p2(2, j) && flagPC == 1)
				{
					plog("\n ERRORE: c(j) > p2(2,j)!!!");
					K(j) -= g[tt - 1][i - 1][j - 1] * dim_mach;
					g[tt - 1][i - 1][j - 1] = 0;
					g_c[tt - 1][i - 1][j - 1] = 0;
					gtemp[tt - 1][i - 1][j - 1] = 0;
					if (K(j) <= 0 && Ke(j) <= 0)
						flag = 1;
				}
			}
	}

	if (flag == 1)
		plog("\n ERRORE: K <= 0!");

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{
		if (Ke(j) == 0)										// Se impresa e incumbent,
		{													// calcolo nuova produttivita, costi
			n_mach(j) = round( K(j) / dim_mach );			// calcolo nuovo prezzo vendita e
			c2(1, j) = 0;										// costo totale macchine acquistate
			A2(j) = 0;
			if (n_mach(j)>0)
				for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
					for (tt = t0; tt <= t; tt++)
					{
						if( flagFirmLBU == 1 )					// only use skill if applicable
							skill = s2A2[tt - 1][i - 1][j - 1];	// current skill for that vintage

						// calculate costs using the real firm average wages
						c2(1, j) += ( 1 / skill ) * ( w2(j) / A(tt, i) )*g[tt - 1][i - 1][j - 1] / n_mach(j);
						A2(j) += skill * A(tt, i)*g[tt - 1][i - 1][j - 1] / n_mach(j);
					}
			
			if ( c2(1, j) <= 0 || A2(j) <= 0 )
			{
				if ( n_mach(j) > 0 )
					LOG( "\n Warning: invalid unit cost c2 or productivity A2 (t=%d/firm2=%d)", t, j );
				c2(1, j) = c2tot;							// use average cost
				A2(j) = Am2;								// and average productivity
			}

			// define the return-to-the-average stickness factor for mark-up
			double stickness;
			if( flagMuStick == 0 || Mutot <= 0 )			// don't apply in first timestep
				stickness = 1;
			else
				stickness = pow( mi2 / Mutot, copysign( flagMuStick, f2( 2, j ) - f2( 3, j ) ) );

			// update mark-up including return-to-the-average trend
			if ( f2( 3, j ) > 0 )
				mu2( 1, j ) = mu2( 2, j ) * ( 1 + deltami2 * ( ( f2( 2, j ) - f2( 3, j ) ) / f2( 3, j ) ) * stickness );
			else 
				mu2( 1, j ) = mu2( 2, j );
			
			if ( ( mu2(1, j) <= 0 || mu2(1, j) >= 1 ) )
				LOG( "\n Mark-up fuori range 0-1 (t=%d/firm2=%d): mu2=%.2lf", t, j, mu2(1, j) );
			
			p2(1, j) = (1 + mu2(1, j))*c2(1, j);						// Nuovo prezzo
			if (p2(1, j) < pmin)
			{
				contcpi1++;
				p2(1, j) = pmin;
				if (p2(2, j) < pmin)
					p2(2, j) = pmin;
				LOG( "\n p2 = pmin (t=%d/firm2=%d)!!!", t, j );
			}
		}
	}
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{											// Se impresa che produce beni di consumo non ha
		if ( isnan( fornit( j ) ) || fornit(j) < 1 || fornit(j) > N1)	// il fornitore, perche e morto nel turno precedente
		{										// ne ottiene uno in maniera random
			fornit(j) = max( 1, min( N1, int(RND * 10000) % N1 + 1 ) );
			if( isnan( fornit( j ) ) )				// try to recover from some float point bugs
				fornit( j ) = 1;
			Match(j, fornit(j)) = 1;
		}

		indforn = int(fornit(j));									// Indice fornitore
		if (I(2, j) > 0)
		{
			Cmach(j) = p1(2, indforn)*I(2, j) / dim_mach;				// Costo totale macchine
			S1m += I(2, j) / dim_mach;
		}
		else Cmach(j) = 0;
		Debmax2(j) = phi1*S2(2, j);								// Limite debito imprese
		if (phi1*W2(2, j) > Debmax2(j))
			Debmax2(j) = phi1*W2(2, j);
		if (Debmax2(j) > Deb2(2, j))
			debres2(j) = Debmax2(j) - Deb2(2, j);
		else debres2(j) = 0;
		if (W2(2, j) >= Cmach(j))							// Ricchezza >= costo macchine
		{
			W2(1, j) = W2(2, j) - Cmach(j);
			Deb2(1, j) = Deb2(2, j);
			if (indforn > 0)
				S1(1, indforn) += Cmach(j);
		}
		else												// Ricchezza < costo macchine
		{
			if (Cmach(j) <= W2(2, j) + debres2(j))			// Nuovo debito permette pagare 	
			{												// macchine
				Deb2(1, j) = Deb2(2, j) + Cmach(j) - W2(2, j);
				debres2(j) -= Cmach(j) - W2(2, j);
				W2(1, j) = 1;
				if (indforn > 0)
					S1(1, indforn) += Cmach(j);
			}
			else											// Debito non sufficiente a pagare
			{
				if (indforn > 0)							// macchine
				{
					if (flagdie == 0)
						S1(1, indforn) += W2(2, j) + debres2(j);// Impresa beni capitali subisce perdite
					else
						S1(1, indforn) += Cmach(j);
				}
				W2(1, j) = 0;								// Impresa manifatturiera muore
				debres2(j) = 0;
				Deb2(1, j) = Debmax2(j);
			}
		}
		if (Deb2(1, j) > Debmax2(j) && Deb2(1, j) > Deb2(2, j))
		{
			plog("\n ERRORE: Deb > Debmax!!!");
		}
	}

	if (flagdie == 1)
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			if ( die( i ) > 0 )
			{
				S1(1, i) += die(i);  // Ricevono pagamento imprese morte fine periodo precedente
				cExit += die( i );
			}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
	{
		machtemp = n_mach(j);
		contmach = 0;
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			for (tt = t0; tt <= t; tt++)
			{
				machtemp -= g[tt - 1][i - 1][j - 1];
				contmach += g[tt - 1][i - 1][j - 1];
			}

		if ( ( int ) machtemp != 0)
		{
			LOG( "\n K != g[] (t=%d/firm2=%d): extra_mach=%.0lf", t, j, machtemp );
			n_mach(j) = round( contmach );
			K(j)=n_mach(j)*dim_mach;
		}
	}
}
