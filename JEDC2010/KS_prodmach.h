void PRODMACH(void)								// Produzione imprese macchinari
{
	Q1 = 0;
	D1 = 0;
	flag = 0;
	Itot = 0;
	D1tot = 0;
	double Q1tot = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if (NW1(1, i) < 0)
			PLOG( "\n ERRORE: NW1 < 0 prima Prodmach (t=%d/firm1=%d): NW1=%.3g", t, i, NW1(1, i) );

		Debmax1(i) = Lambda*S1(2, i);
		if (Lambda*NW1(2, i) > Debmax1(i))
			Debmax1(i) = Lambda*NW1(2, i);
		
		// define an absolute floor to maximum debt prudential limit
		Debmax1( i ) = max( Debmax1( i ), LambdaMin * ppi( 1 ) / ppi0 );
		
		if (Debmax1(i) > Deb1(2, i))
			debres1(i) = Debmax1(i) - Deb1(2, i);
		else 
			debres1(i) = 0;

		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{												// Calcolo domanda di ogni impresa
			Itot += I(1, j);
			if (Match(j, i) == 1)
			{
				D1(i) += I(1, j) / dim_mach;
				D1tot += I(1, j) / dim_mach;
			}
		}
		
		if (c1(i)*D1(i) <= NW1(2, i) + S1(1, i) - RD(2, i))	// Data situazione finanziaria, calcolo
		{												// produzione imprese macchinari
			Q1(i) = D1(i);
			NW1(1, i) = NW1(2, i) - c1(i)*D1(i) + S1(1, i) - RD(2, i);
			Deb1(1, i) = Deb1(2, i);
		}
		else
			if (c1(i)*D1(i) <= NW1(2, i) + S1(1, i) - RD(2, i) + debres1(i))
			{
				Q1(i) = D1(i);
				Deb1(1, i) += c1(i)*D1(i) - NW1(2, i) - S1(1, i) + RD(2, i);
				debres1(i) -= c1(i)*D1(i) - NW1(2, i) - S1(1, i) + RD(2, i);
				NW1(1, i) = 1;
			}
			else
			{
				if (flagdieP == 0)
				{
					if (c1(i)>0)						// Credit constrained
						Q1(i) = floor((NW1(2, i) + S1(1, i) - RD(2, i) + debres1(i)) / c1(i));
					else 
						PLOG("\n ERRORE: c1 == 0 (t=%d/firm1=%d)!", t, i );
				}
				else
					Q1(i) = D1(i);						// No credit constrain
				Deb1(1, i) += c1(i)*D1(i) - NW1(2, i) - S1(1, i) + RD(2, i);
				NW1(1, i) = 1;

				if (Q1(i) >= 1)
				{
					debres1(i) = 0;
					NW1(1, i) = 1;
				}
				else									// Impresa muore
				{
					Q1(i) = 0;
					if (D1(i)>0)
					{
						NW1(1, i) = 0;
						NW1(2, i) = 0;
					}
				}
			}
		
		Q1tot += Q1( i );

		if (D1(i) > Q1(i))								// Domanda > produzione
		{
			flag = 1;
			for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
														// Imprese beni di consumo sono razionate
				if (Match(j, i) == 1)
				{
					if (D1(i) > 0)
						I(1, j) = floor((I(1, j) / dim_mach)*Q1(i) / D1(i))*dim_mach;
					else 
						PLOG("\n ERRORE: D1 == 0 (t=%d/firm1=%d)!", t, i );
					if (I(1, j) < EI(1, j))				// Dato razionamento, ripartizione investimenti
						EI(1, j) = I(1, j);
					SI(1, j) = I(1, j) - EI(1, j);
					if (flagENTRY >= 2 && Ke(j)>0 && EI(1, j) == 0)	// se impresa appena entrata si compra
						EI(1, j) = dim_mach;						// 1 macchina
				}
		}
		
		if (A1(i)>0)
			Ld1(1, i) = Q1(i) / (A1(i)*a);				// Domanda lavoro
		else 
			PLOG("\n ERRORE: A1 == 0 (t=%d/firm1=%d)!", t, i );
		
		if (NW1(1, i) < 0)
			PLOG( "\n ERRORE: NW1 < 0 dopo Prodmach (t=%d/firm1=%d): NW1=%.3g", t, i , NW1(1, i));
	}

	double machGap = Q1tot / D1tot - 1;
	if ( flag == 1 && machGap < -0.1 )
		LOG( "\n Produzione macchinari razionata (t=%d): D1=%.0lf Q1=%.0lf (%.0lf%%%%)", 
			 t, D1tot, Q1tot, 100 * machGap );
}

//-----------------------------------------------------------------------------------------

void ADJMACH( void )						// adjust number of machines (capital stock)
											// in sector 2 according to the labor adjusted
											// investment and capital
{
	Itot /= dim_mach;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{										// Aggiorno matrice temporanea frequenze macchine
		if (SI(1, j) > 0)					// Cancellazione macchine scrappate
			CANCMACH();

		for ( i = 1; i <= F1max; ++i )		// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )
				if ( A( tt, i ) > 0 )		// only if vintage was actually produced
					if (gtemp[tt - 1][i - 1][j - 1] == 0)
						age[tt - 1][i - 1][j - 1] = 0;

		indforn = int(fornit(j));
		gtemp[t - 1][indforn - 1][j - 1] += I(1, j) / dim_mach;

		if (I(1, j) > 0)
			if (gtemp[t - 1][indforn - 1][j - 1] == I(1, j) / dim_mach)
				age[t - 1][indforn - 1][j - 1] = 0;
	}
}

//-----------------------------------------------------------------------------------------

void CANCMACH(void)

// Elimina dalla matrice delle frequenze assolute macchine effettivamente scrappate.
// Se l'impresa non ha abbastanza risorse finanziarie per sostituire tutte le 
// macchine; ci sara una sostituzione parziale: le macchine saranno sostituite in
// base al loro costo di produzione.

{
	scrapmax = floor( SI(1, j) / dim_mach );			// numero max di macchine che si possono scrappare

	for ( i = 1; i <= F1max; ++i )						// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t; ++tt )					// Con le due for trovo macchina con costo massimo,
			if ( A( tt, i ) > 0 )						// cioe quella che dovra essere sostituita per prima
				if (scrapmax > 0 && g_pb[tt - 1][i - 1][j - 1] > 0 && age[tt - 1][i - 1][j - 1]>eta)
				{
					if (g_pb[tt - 1][i - 1][j - 1] >= scrapmax)	// Frequenze assoluta macchina con costo 
					{											// max >= numero macchine che si possono sostituire
						gtemp[tt - 1][i - 1][j - 1] -= scrapmax;// Riduco frequenze assolute macchine sostituite
						g_pb[tt - 1][i - 1][j - 1] -= scrapmax;
						scrapmax = 0;							// Esco da ciclo while
					}
					else										// Frequenze assoluta macchina con costo max <
					{											// numero macchine che si possono sostituire
						scrapmax -= g_pb[tt - 1][i - 1][j - 1];	// Riduco contatore while
						gtemp[tt - 1][i - 1][j - 1] -= g_pb[tt - 1][i - 1][j - 1];// Azzero frequenza assoluta macchinario
						g_pb[tt - 1][i - 1][j - 1] = 0;
					}
				}

	// Posizione macchine nella matrice conta
	while ( floor ( scrapmax ) > 0 )					// sono scrappate prima macchine con indice basso
	{
		cmax = -1;
		for ( i = 1; i <= F1max; ++i )					// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )				// Con le due for trovo macchina con costo massimo,
				if ( A( tt, i ) > 0 )					// cioe quella che dovra essere sostituita per prima
					if (g_pb[tt - 1][i - 1][j - 1] > 0 && C_pb[tt - 1][i - 1][j - 1] > cmax)
					{
						ind_i = i;						// Memorizzo indici macchina con costo massimo
						ind_tt = tt;
						cmax = C_pb[tt - 1][i - 1][j - 1]; // Aggiorno costo massimo
					}

		if ( cmax == -1 )								// no machine found - avoid dead-lock
			break;

		if (g_pb[ind_tt - 1][ind_i - 1][j - 1] >= scrapmax)	// Frequenze assoluta macchina con costo 
		{												// max >= numero macchine che si possono sostituire
			gtemp[ind_tt - 1][ind_i - 1][j - 1] -= scrapmax;	// Riduco frequenze assolute macchine sostituite
			g_pb[ind_tt - 1][ind_i - 1][j - 1] -= scrapmax;
			scrapmax = 0;								// Esco da ciclo while
		}
		else											// Frequenze assoluta macchina con costo max <
		{												// numero macchine che si possono sostituire
			scrapmax -= g_pb[ind_tt - 1][ind_i - 1][j - 1];	// Riduco contatore while
			gtemp[ind_tt - 1][ind_i - 1][j - 1] = 0;	// Azzero frequenza assoluta macchinario
			g_pb[ind_tt - 1][ind_i - 1][j - 1] = 0;
		}
	}
	
	if ( cmax == -1 )
		LOG( "\n Excess substitution investment (SI), undone (t=%d/firm2=%d): scrapping=%.0lf)", t, j, scrapmax );
}
