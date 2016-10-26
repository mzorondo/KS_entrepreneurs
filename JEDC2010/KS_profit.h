void PROFIT(void)				// Calcolo domanda di lavoro, profitti e net worth imprese

{
	Pitot1 = 0;
	Wtot1 = 0;
	Pitot2 = 0;
	Wtot2 = 0;
	cpi(1) = 0;
	c2tot = 0;
	flag = 0;
	Qtot2 = 0;
	Stot2 = 0;
	Divtot(1) = 0;
	div1 = 0;
	div2 = 0;
	dNmtot = 0;
	Tax = 0;
	CF = 0;
	tax1 = 0;
	
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{																		// Industria macchinari
		Pi1(i) = S1(1, i) - c1(i)*Q1(i) - RD(2, i) + r*W1(2, i) - r*Deb1(2, i);
		if (Pi1(i) > 0)
		{
			div1(i) = d1*Pi1(i);
			Divtot(1) += div1(i);
			
			if (W1(1, i) <= 0)
			{
				char out[128];
				sprintf(out, "\n ERRORE: W1 < 0 Prima tasse %lf", W1(1, i));
				plog(out);
			}
			
			tax1 = tr*Pi1(i);
			W1(1, i) -= tax1;
				
			if (W1(1, i) < 0 && flagdieW == 1)			// imprese non possono morire x motivi finanziari
			{
				W1(1, i) += tax1;
				tax1 = 0;
			}
			
			Tax += tax1;								// tasse totali	*/
		}
		
		W1(1, i) += Pi1(i) - div1(i);					// consider revenue and op costs

		if (W1(1, i) >= 1 && W1(1, i) > W1(2, i) && Deb1(1, i) > 0)
		{
			if (Deb1(1, i) < W1(1, i) - W1(2, i))
			{
				W1(1, i) -= Deb1(1, i);
				Deb1(1, i) = 0;
			}
			else
			{
				Deb1(1, i) = Deb1(1, i) - (W1(1, i) - W1(2, i));
				W1(1, i) = W1(2, i);
			}
		}

		if (flagdieW == 0)  							// Se = 0, impresa puo morire per motivi finanziari
		{
			if (W1(1, i) <= 0 && debres1(i) + W1(1, i) >= 0)
			{
				Deb1(1, i) -= W1(1, i) - 1;
				debres1(i) = 0;
				W1(1, i) = 1;
			}
			if (W1(1, i) <= 0 && debres1(i) + W1(1, i) < 0)
			{
				Deb1(1, i) -= W1(1, i);
				debres1(i) = 0;
				W1(1, i) = 0;
			}
		}
		else											// firm should not die because of financial reason
			if (W1(1, i) <= 0)							// so adjust W1 and Deb1 if needed
			{
				cExit += - W1(1, i) + 0.1 + Deb1(1, i);	// account losses
				W1(1, i) = 0.1;
				Deb1(1, i) = 0;
			}

		Pitot1 += Pi1(i);								// Profitti industria 1
		Wtot1 += W1(1, i);								// Ricchezza industria 1
		size1(1, i) = Q1(i);
	}

	if (flagC == 0)
		G(1) = 0;
	else
		if (flagC == 1)
			G(1) = (1 + 0.005)*G(2);
		else
		{
			if (flagC == 2 && LS>LD)
				G(1) = (LS - LD)*(w(2)*phi);
			else 
				G(1) = 0;
			
			Gtot += G(1);
		}
	
	Cons = w(2)*LD + Divtot(2) + G(1);					// base consumption
	
	// temporal and stock-and-flow (SFC) consistent accounting of savings and entry and exit expenses
	Cpast *= 1 + r;										// update past period unfilled demand
	Scons *= 1 + r;										// update unfilled demand from older periods (forced savings)

	switch( flagCN )
	{
		case 3:											// recover all constrained consumption this period
			Cpast -= cEntry + cExit;					// considering entry/exit costs
		case 1:											// same but ignoring entry/exit costs (NOT SFC!)
			Cons += Cpast;
			break;
		case 4:
			// slow spend of unfulfilled past consumption is necessary to avoid economy overheating
			// so recover up to a limit of current consumption
			Cpast -= cEntry + cExit;					// considering entry/exit costs
		case 2:											// same but ignoring entry/exit costs (NOT SFC!)
			Cpast += Scons;								// past savings not spent yet
			
			if ( abs( Cpast ) <= ( Cons * Crec ) )		// fit in limit?
			{
				Cons += Cpast;							// yes: use all savings
				Scons = 0;
			}
			else
			{
				int sign = Cpast > 0 ? 1 : -1;
				Cons *= 1 + sign * Crec;				// no: spend the limit and save the rest
				Scons = Cpast - sign * Cons * Crec;
			}
			break;
		default:
			break;
	}

	if (flagTAX == 1)									// Tasse su consumi
	{
		Cons -= tr*w(2)*LD;								// consumi netti
		Tax += tr*w(2)*LD;								// tasso consumi
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{													// Industria manifatturiera
		if (Q2(1, j) > K(j))
			plog("\n ERRORE: Produzione > Capitale!");
		cpi(1) += p2(1, j)*f2(1, j);					// Consumer price index

		c2tot += c2e(j)*f2(1, j);						// Costi totali
		if (p2(1, j) <= 0 && Ke(j) == 0)
			plog("\n ERRORE: p2 = 0!");
	}
	
	if ( cpi(1) < 0.01 )								// cpi >=1 per non fare
		LOG( "\n CPI < 0.01 (t=%d): cpi=%.4lf", t, cpi(1)); // esploredere variabili reali

	ALLOC();											// Alloco consumi ad imprese

	Ntot = 0;
	dNtot = 0;
	dNmtot = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		if (flagENTRY >= 2 && Ke(j) > 0)
			ueff(j) = 0;
		else
			ueff(j) = Q2(1, j) / K(j);						// % utilizzo capacita produttiva
		
		Qtot2 += Q2(1, j);
		
		if (D2(1, j) >= Q2(1, j) + N(2, j))
		{
			S2(1, j) = p2(1, j)*(Q2(1, j) + N(2, j));
			size2(1, j) = Q2(1, j) + N(2, j);
		}
		else
		{
			S2(1, j) = p2(1, j)*D2(1, j);
			size2(1, j) = D2(1, j);
		}

		Stot2 += S2(1, j);									// updates total sales

		if (Ke(j) > 0 && size2(1, j)>0)
			plog("\n ERRORE: Ke>0 e Size>0!!!");

		mol(j) = S2(1, j) - ( c2(1, j) / s2(j) ) * Q2(1, j);	// use latest costs
		Pi2(j) = mol(j) - r*Deb2(2, j) + r*W2(2, j);
		if (Pi2(j) > 0)
		{
			div2(j) = d2*Pi2(j);
			Divtot(1) += div2(j);
			Tax += tr*Pi2(j);								// tasse
			CF(j) -= tr*Pi2(j);
		}

		N(1, j) = Q2(1, j) + N(2, j) - D2(1, j);			// Scorte impresa j
		Nm(1, j) = N(1, j)*p2(1, j);
		if (N(1, j)<0)
		{
			N(1, j) = 0;
			Nm(1, j) = 0;
		}
		
		Ntot += N(1, j);									// Scorte totali
		dN(j) = N(1, j) - N(2, j);
		dNm(j) = Nm(1, j) - Nm(2, j);
		dNtot += dN(j);
		dNmtot += dNm(j);

		CF(j) += Pi2(j) + c2e(j)*Qd(j) - div2(j);			// consider paid tax and planned wages

		if (Deb2(1, j) < 0)
			plog("\n ERRORE: debito negativo!");

		if (CF(j) < 0)										// Cash Flow Negativo:
		{
			if (W2(1, j) >= -CF(j))							// Riduco ricchezza
				W2(1, j) += CF(j);
			else
			{
				if (Debmax2(j) - Deb2(1, j) >= -CF(j) - W2(1, j))	// Mi indebito
				{
					Deb2(1, j) -= CF(j) + W2(1, j) + 1;
					W2(1, j) = 1;
				}
				else										// Muoio
					W2(1, j) += CF(j);
			}
		}
		else
		{
			if (Deb2(1, j) == 0)
				W2(1, j) += CF(j);
			else
			{
				if (CF(j) > Deb2(1, j))
				{
					W2(1, j) += CF(j) - Deb2(1, j);
					Deb2(1, j) = 0;
				}
				else
					Deb2(1, j) -= CF(j);
			}
		}

		Pitot2 += Pi2(j);									// Profitti industria 2
		Wtot2 += W2(1, j);									// Ricchezza industria 2
	}

	if (Wtot2 < 20000 || Wtot1 < 5000)
		LOG( "\n Ricchezza netta in esaurimento (t=%d): Wtot1=%.0lf Wtot2=%.0lf", t, Wtot1, Wtot2 );
}

//--------------------------------------------------------------------------------------------

void ALLOC(void)									// Alloca domanda beni di consumo
{
	RowVector f2temp( F2max );
	RowVector Q2temp( F2max );
	RowVector D2temp( F2max );
	
	double Cres, Q2res = 0, ftot = 0;
	
	if (cpi(1)>0)
		Cres = Cons / cpi(1);
	else
	{
		char out[128];
		sprintf(out, "\n ERRORE: cpi=0!!!     %lf", cpi(1));
		plog(out);
		Cres = Cons / cpi(2);
	}
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		D2(1, j) = 0;
		l2(j) = 1;									// l1=1 per via dei logaritmi

		if ( flagENTRY >= 2 && Ke( j ) > 0 )		// ignore non-producing firms
		{
			f2temp( j ) = 0;
			Q2temp( j ) = 0;
		}
		else
		{
			ftot += f2temp( j ) = f2( 1, j );
			Q2res += Q2temp( j ) = Q2( 1, j ) + N( 2, j );
		}
	}
	
	if ( ftot < 0.999 || ftot > 1.001 )
		LOG( "\n Invalid m.s. sum (t=%d): f2tot=%.3lf", t, ftot );

	double Cini = Cres, Q2ini = Q2res;

	while ( Cres >= 1 && Q2res >= 1 )				// Cicla finche tutta la domanda non e assegnata
	{												// (Cres=0) o finche tutte le imprese razionano 	
		ftot = 0;									// (se net worth insufficiente, ftot=0)
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			if ( Q2temp(j) > 0 )
			{
				D2temp(j) = Cres * f2temp(j);
				if (D2temp(j) <= Q2temp(j))			// Imprese soddisfano tutta la domanda
				{
					D2(1, j) += D2temp(j);
					Cres -= D2temp(j);
					Q2res -= D2temp(j);
					Q2temp(j) -= D2temp(j);
				}
				else								// Imprese razionano
				{
					D2(1, j) += Q2temp(j);			// assegnazione domanda residua
					Cres -= Q2temp(j);
					Q2res -= Q2temp(j);
					l2(j) += D2temp(j) - Q2temp(j);
					Q2temp(j) = 0;
					f2temp(j) = 0;
				}
				ftot += f2temp( j );				// remaining total shares
			}
			
		f2temp /= ftot;								// rescale remaining shares
	}
	Cpast = Cres;
	
	if ( Cres > 0.5 * Cini )
		LOG( "\n Unfilled demand (t=%d): Cpot=%.3g Q2tot=%.3g Ceff=%.3g (-%.0lf%%)", 
			 t, Cini, Q2ini, Cini - Cres, 100 * Cres / Cini );
}
