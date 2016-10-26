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
		if (W1(1, i) < 0)
		{
			char out[256];
			sprintf(out, "\n ERRORE: W1 < 0 prima Prodmach %lf", W1(1, i));
			plog(out);
		}

		Debmax1(i) = Lambda*S1(2, i);
		if (Lambda*W1(2, i) > Debmax1(i))
			Debmax1(i) = Lambda*W1(2, i);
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
		
		if (c1(i)*D1(i) <= W1(2, i) + S1(1, i) - RD(2, i))	// Data situazione finanziaria, calcolo
		{												// produzione imprese macchinari
			Q1(i) = D1(i);
			W1(1, i) = W1(2, i) - c1(i)*D1(i) + S1(1, i) - RD(2, i);
			Deb1(1, i) = Deb1(2, i);
		}
		else
			if (c1(i)*D1(i) <= W1(2, i) + S1(1, i) - RD(2, i) + debres1(i))
			{
				Q1(i) = D1(i);
				Deb1(1, i) += c1(i)*D1(i) - W1(2, i) - S1(1, i) + RD(2, i);
				debres1(i) -= c1(i)*D1(i) - W1(2, i) - S1(1, i) + RD(2, i);
				W1(1, i) = 1;
			}
			else
			{
				if (flagdieP == 0)
				{
					if (c1(i)>0)						// Credit constrained
						Q1(i) = floor((W1(2, i) + S1(1, i) - RD(2, i) + debres1(i)) / c1(i));
					else 
						plog("\n ERRORE: c1(i) = 0 !!! ");
				}
				else
					Q1(i) = D1(i);						// No credit constrain
				Deb1(1, i) += c1(i)*D1(i) - W1(2, i) - S1(1, i) + RD(2, i);
				W1(1, i) = 1;

				if (Q1(i) >= 1)
				{
					debres1(i) = 0;
					W1(1, i) = 1;
				}
				else									// Impresa muore
				{
					Q1(i) = 0;
					if (D1(i)>0)
					{
						W1(1, i) = 0;
						W1(2, i) = 0;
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
						plog("\n ERRORE: D1(i) = 0!!!");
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
			plog("\n ERRORE: A1(i)=0!!!");
		
		if (W1(1, i) < 0)
		{
			char out[256];
			sprintf(out, "\n ERRORE: W1 < 0 dopo Prodmach %lf", W1(1, i));
			plog(out);
		}
	}

	double machGap = Q1tot / D1tot - 1;
	if ( flag == 1 && machGap < -0.1 )
		LOG( "\n Produzione macchinari razionata (t=%d): D1=%.0lf Q1=%.0lf (%.0lf%%)", 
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

void LABOR(void)							// Calcola domanda di lavoro nei 2 settori
{
	LD1dtot = LD2dtot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		LD1dtot += Ld1d( i ) = Ld1( 1, i );	// save desired labor demand (before shortage)
		Qd1( i ) = Q1( i );					// and desired production (before labor shortage & after financial constraint)
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		LD2dtot += Ld2d( j ) = Ld2( 1, j );
		Qd2( j ) = Q2( 1, j );
	}
	
	if (flagEXTRA == 1 && LD1rdtot + LD2dtot + LD1dtot>LS)
		LS *= 1.02;

	LSe = LS;

	if (LD1rdtot < LSe / 2 )
		LSe -= LD1rdtot;
	else
	{
		char out[256];
		sprintf(out, "\n ERRORE: LD1rdtot > 50% LS!!!   %lf", LD1rdtot);
		plog(out);
		LD1rdtot = 0;
	}

	if ( LD2dtot + LD1dtot > LSe )
	{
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

		if ( short1 < 0 || short1 > 1 || short2 < 0 || short2 > 1 )
			plog( " \n Error: invalid labor rationing!");

		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{
			Q2(1, j) = Q2(1, j) * short2;					// Riduco produzione imprese
			Ld2(1, j) = Ld2(1, j) * short2;					// Ricalcolo domanda lavoro	
		}

		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
			if (Qd1(i) > 0)
			{
				Q1(i) = floor( Q1(i) * short1 );
				Ld1(1, i) = Ld1(1, i) * short1 ;			// Domanda lavoro
				
				for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
					if (Match(j, i) == 1)
					{
						I(1, j) = floor((I(1, j) / dim_mach)*Q1(i) / Qd1(i))*dim_mach;
						if (flagENTRY >= 2 && Ke(j)>0 && I(1, j) == 0)	// E' necessario per evitare che chi entra rimanga senza K
						{
							I(1, j) = dim_mach;
							Q1(i)++;
							Ld1(1, i) += 1 / (A1(i)*a);		// aggiungo lavoratori per produrre macchina
							LOG( "\n Nuova impresa senza K per arrotondamento, forzato K=1 (t=%d/firm2=%d)", t, j );
						}
						
						if (I(1, j)<EI(1, j))				// Dato razionamento, ripartizione investimenti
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
	{
		char out[256];
		sprintf(out, "\n ERRORE: LD > LS dopo rescaling!!!\t\tLD: %lf\t\t LS: %lf", LD, LS);
		plog(out);
	}
}

//------------------------------------------------------------------------------------------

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
