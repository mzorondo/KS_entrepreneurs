void PRODMACH( void )							// Produzione imprese macchinari
{
	Q1 = 0;
	D1 = 0;
	flag = 0;
	D1tot = 0;
	DebRestTot1 = DebRestSup1 = 0;				// total and supply debt restriction accumulators
	
	double newRestTot, newRestSup, newDeb, Q1tot = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if (NW1(1, i) < 0)
			PLOG( "\n ERROR: NW1 < 0 prima Prodmach (t=%d/firm1=%d): NW1=%.3g", t, i, NW1(1, i) );

		Debmax1(i) = Lambda * S1(2, i);
		if ( Lambda * NW1(2, i) > Debmax1(i) )
			Debmax1(i) = Lambda * NW1(2, i);
		
		// define an absolute floor to maximum debt prudential limit
		Debmax1( i ) = max( Debmax1( i ), LambdaMin * ppi( 1 ) / ppi0 );
		
		newRestTot = newRestSup = newDeb = 0;
		
		if ( bank1[ i ] < 1 || bank1[ i ] >= TCfree1.size( ) )
			PLOG( "\n ERROR: invalid bank (t=%d/firm1=%d): bank=%d", t, j, bank1[ i ] );
		
		if ( Debmax1(i) > Deb1(2, i) )
		{
			debres1(i) = Debmax1(i) - Deb1(2, i);
			// limit credit to available money at the bank (all sectors)
			if ( debres1( i ) > TCfree1[ bank1[ i ] ] + TCfree2[ bank1[ i ] ] && TCfree1[ bank1[ i ] ] > -0.1 )
			{
				newRestSup = debres1( i ) - TCfree1[ bank1[ i ] ] - TCfree2[ bank1[ i ] ];
				debres1( i ) = TCfree1[ bank1[ i ] ] + TCfree2[ bank1[ i ] ];
			}
		}
		else 
		{
			Debmax1(i) = Deb1(2, i);
			debres1(i) = 0;
		}

		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			if ( Match(j, i) == 1 )						// Calcolo domanda di ogni impresa
			{
				D1(i) += I(1, j) / dim_mach;
				D1tot += I(1, j) / dim_mach;
			}
		
		if ( c1(i) * D1(i) <= NW1(2, i) + S1(1, i) - RD(2, i) )	// Data situazione finanziaria, calcolo
		{												// produzione imprese macchinari
			newRestSup = 0;								// credit supply restriction didn't affect
			Q1(i) = D1(i);
			NW1(1, i) = NW1(2, i) - c1(i)*D1(i) + S1(1, i) - RD(2, i);
		}
		else
		{
			if ( c1(i) * D1(i) <= NW1(2, i) - 1 + S1(1, i) - RD(2, i) + debres1(i) )
			{
				Q1(i) = D1(i);
				newDeb = c1(i) * Q1(i) - NW1(2, i) + 1 - S1(1, i) + RD(2, i);
				Deb1(1, i) += newDeb;					// adjust debt stock
				debres1(i) -= newDeb;
				newRestSup = 0;							// credit supply restriction didn't affect
				NW1(1, i) = 1;
			}
			else
			{
				if ( flagdieP == 0 )
				{
					if ( c1(i) > 0 )					// Credit constrained
					{									// shrink production
						Q1(i) = floor( ( NW1(2, i) - 1 + S1(1, i) - RD(2, i) + debres1(i) ) / c1(i) );
						if ( Q1(i) >= 1 )
						{							
							newDeb = c1(i) * Q1(i) - NW1(2, i) + 1 - S1(1, i) + RD(2, i);
							if ( newDeb > 0 )			// credit still needed?
							{
								Deb1(1, i) += newDeb;	// adjust debt stock
								debres1(i) -= newDeb;
								NW1(1, i) = 1;
							}
							else
							{							// credit no longer required
								NW1(1, i) = - newDeb ;	// save unused NW
								newDeb = 0;
							}
							newRestTot = ( D1(i) - Q1(i) ) * c1(i);		// total credit restriction
							newRestSup = min( newRestSup, newRestTot );	// supply restriction component
						}
					}
					else
					{
						PLOG("\n ERROR: c1 == 0 (t=%d/firm1=%d)!", t, i );
						Q1(i) = 0;
					}
				}
				else
				{
					Q1(i) = D1(i);						// No credit constrain
					Deb1(1, i) += c1(i) * Q1(i) - NW1(2, i) + 1 - S1(1, i) + RD(2, i);				// adjust debt stock
					debres1(i) = 0;
					newRestSup = 0;						// credit supply restriction didn't affect
					NW1(1, i) = 1;
				}
				

				if ( Q1(i) < 1 )
				{
					Q1(i) = 0;
					if ( D1(i) > 0 )					// don't kill firms without orders
					{
						Deb1(1, i) -= NW1(1, i);		// repay some debt (or save surplus)
						NW1(1, i) = 0;
						NW1(2, i) = 0;
					}
				}
			}
		}
		
		if ( TCfree1[ bank1[ i ] ] > -0.1 )				// total credit limit active?
		{
			if ( newDeb <= TCfree1[ bank1[ i ] ] )		// use just sector 1 pool?
				TCfree1[ bank1[ i ] ] -= newDeb;		// adjust bank credit
			else
			{
				TCfree2[ bank1[ i ] ] -= newDeb - TCfree1[ bank1[ i ] ]; // adjust sector 2 pool
				TCfree1[ bank1[ i ] ] = 0;				// and zero sector 1 pool
			}
		}
		DebRestSup1 += newRestSup;						// global credit restriction accumulators
		DebRestTot1 += newRestTot;
	
		if ( Deb1(1, i) > Debmax1(i) + 1 )
			LOG( "\n Deb1 > Debmax1 (t=%d/firm1=%d): Deb1=%.0lf Debmax1=%.0lf", t, i, Deb1(1, i), Debmax1(i) );

		Q1tot += Q1( i );

		if ( D1(i) > Q1(i) )							// Domanda > produzione
		{
			flag = ( newRestSup > 0 ) ? 2 : 1;			// shortage reason
			
			for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
														// Imprese beni di consumo sono razionate
				if ( Match(j, i) == 1 )
				{
					if (D1(i) > 0)
						I(1, j) = floor( ( I(1, j) / dim_mach ) * Q1(i) / D1(i) ) * dim_mach;
					else 
						PLOG("\n ERROR: D1 == 0 (t=%d/firm1=%d)!", t, i );
					if ( I(1, j) < EI(1, j) )			// Dato razionamento, ripartizione investimenti
						EI(1, j) = I(1, j);
					SI(1, j) = I(1, j) - EI(1, j);
					// if machine supplier is not exiting, try to preserve entrant minimum order
					if ( NW1(1, i) > 0 && flagENTRY >= 2 && Ke(j) > 0 && EI(1, j) == 0)
					{
						EI(1, j) = dim_mach;			// 1 macchina
						I(1, j) = dim_mach;
					}
				}
		}
		
		if ( A1(i) > 0 )
			Ld1(1, i) = round( Q1( i ) / ( A1( i ) * a ) );	// Domanda lavoro
		else 
			PLOG("\n ERROR: A1 == 0 (t=%d/firm1=%d)!", t, i );
		
		if ( NW1(1, i) < 0 )
			PLOG( "\n ERROR: NW1 < 0 dopo Prodmach (t=%d/firm1=%d): NW1=%.3g", t, i , NW1(1, i));
	}

	double machGap = Q1tot / D1tot - 1;
	if ( flag > 0 && machGap < -0.2 )
		LOG( "\n Q1 < D1 because of %s (t=%d): D1=%.0lf Q1=%.0lf (%.0lf%%%%)", flag == 1 ? "NW1" : "credit", t, D1tot, Q1tot, 100 * machGap );
}

//-----------------------------------------------------------------------------------------

void ADJMACH( void )						// adjust number of machines (capital stock)
											// in sector 2 according to the labor adjusted
											// investment and capital
{
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{										// Aggiorno matrice temporanea frequenze macchine
		if ( SI(1, j) > 0 )					// Cancellazione macchine scrappate
			CANCMACH( );

		for ( i = 1; i <= F1max; ++i )		// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )
				if ( A( tt, i ) > 0 )		// only if vintage was actually produced
					if ( gtemp[tt - 1][i - 1][j - 1] == 0 )
						age[tt - 1][i - 1][j - 1] = 0;

		// add the new machines to the temp g array to deliver in next period
		indforn = ( int ) fornit(j);
		gtemp[t - 1][indforn - 1][j - 1] += I(1, j) / dim_mach;

		if ( I(1, j) > 0 )
			if ( gtemp[t - 1][indforn - 1][j - 1] == I(1, j) / dim_mach )
				age[t - 1][indforn - 1][j - 1] = 0;
	}
}

//-----------------------------------------------------------------------------------------

void CANCMACH( void )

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
