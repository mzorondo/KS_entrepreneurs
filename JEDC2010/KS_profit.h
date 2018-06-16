void PROFIT(void)				// Calcolo domanda di lavoro, profitti e net worth imprese

{
	Pitot1 = 0;
	NWtot1 = 0;
	Pitot2 = 0;
	NWtot2 = 0;
	c2tot = 0;
	flag = 0;
	Qtot2 = 0;
	Stot2 = 0;
	Divtot(1) = 0;
	B2 = 0;
	div1 = 0;
	div2 = 0;
	dNmtot = 0;
	CF = 0;
	Gbailout = 0;
	Tax( 1 ) = 0;
	iNet( 1 ) = 0;
	Ntot = dNtot = 0;
	
	double tax1, newDeb, payDeb;
	
	// Sector 1 profits, losses and wealth management
	
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{																		// Industria macchinari
		if ( flagFeedLaborMkt == 1 )
			Pi1(i) = S1(1, i) - W1(i) + rD * NW1(2, i) - rDeb * ( 1 + ( qc1[ i ] - 1 ) * kB ) * Deb1(2, i);
		else
			Pi1(i) = S1(1, i) - c1(i) * Q1(i) - RD(2, i) + rD * NW1(2, i) - rDeb * ( 1 + ( qc1[ i ] - 1 ) * kB ) * Deb1(2, i);

		iNet( 1 ) += rD * NW1( 2, i ) - rDeb * ( 1 + ( qc1[ i ] - 1 ) * kB ) * Deb1( 2, i );// net interest received

		if ( Pi1(i) > 0 )
		{
			div1( i ) = d1 * Pi1( i ) * ( 1 - tr );		// calculated over net profits
			Divtot(1) += div1(i);
			
			if ( NW1(1, i) < 0 )
				LOG( "\n NW1 < 0 (t=%d/firm1=%d): NW1=%.3g", t, i, NW1(1, i) );
			
			tax1 = tr*Pi1(i);
			NW1(1, i) -= tax1;
				
			if ( NW1(1, i) < 0 && flagdieW == 1 )		// imprese non possono morire x motivi finanziari
			{
				NW1(1, i) += tax1;
				tax1 = 0;
			}
			
			Tax( 1 ) += tax1;							// tasse totali	*/
		}
		
		NW1(1, i) += Pi1(i) - div1(i);					// consider revenue and op costs

		if ( Q1(i) > 1 && Deb1(1, i) < -1 )
		{
			LOG( "\n Negative debt (t=%d/firm1=%d): Deb1=%.3g", t, i, Deb1(1, i) );
			Deb1(1, i) = 0;
		}

		// repay debt only if net worth is growing 
		if ( NW1(2, i) > 1 && NW1(1, i) > NW1(2, i) && Deb1(1, i) > 0 )
		{
			if ( Deb1(1, i) <= NW1(1, i) - NW1(2, i) )
				payDeb = Deb1(1, i);
			else
				payDeb = NW1(1, i) - NW1(2, i);
			
			NW1(1, i) -= payDeb;
			Deb1(1, i) -= payDeb;						// adjust debt stock
			if ( TCfree1[ bank1[ i ] ] > -0.1 )			// total credit limit active?
				TCfree1[ bank1[ i ] ] += payDeb;		// adjust bank credit				
		}

		if ( NW1(1, i) <= 0 )
		{
			if ( flagdieW == 0 )  						// Se impresa puo morire per motivi finanziari
			{
				if ( debres1(i) >= - NW1(1, i) + 1 )
				{
					newDeb = - NW1(1, i) + 1;
					Deb1(1, i) += newDeb;
					debres1(i) -= newDeb;
					NW1(1, i) = 1;
				}
				else
				{
					Deb1(1, i) += debres1(i);
					debres1(i) = 0;
					NW1(1, i) = 0;
				}
			}
			else										// firm should not die because of financial reason
			{											// so adjust NW1 and Deb1 if needed
				newDeb = - NW1(1, i) + 1 + Deb1(1, i);	// account losses
				Deb1(1, i) = newDeb * Deb10ratio;
				NW1(1, i) = 1;
				cExit += newDeb * ( 1 - Deb10ratio );	// new equity required
			}
		}

		if ( is_inf( Deb1(1, i) ) || is_nan( Deb1(1, i) ) || Deb1(1, i) < -1 )
			PLOG( "\n ERROR: invalid debt (t=%d/firm1=%d): Deb1=%.3g", t, i, Deb1(1, i) );
		
		Pitot1 += Pi1(i);								// Profitti industria 1
		NWtot1 += NW1(1, i);							// Ricchezza industria 1
		size1(1, i) = Q1(i);
	}
	
	// Government spending

	if ( flagC == 0 || flagC == 4 )						// work-or-die with min income
		// minimum income plus training costs
		G(1) = ( LS - LD ) * ( w0min + w(2) * GammaCost * Gamma );	
	else
		if ( flagC == 1 || flagC == 5 )					// growing public expenditure
			// do fixed public spending or minimum to cover training
			G(1) = max( ( 1 + 0.005 ) * G(2),			
						( LS - LD ) * w(2) * GammaCost * Gamma );
		else											// unemployment benefit
			// pay unemployment benefit plus training costs
			G(1) = ( LS - LD ) * w(2) * ( phi + GammaCost * Gamma );

	G(1) = max( G(1), 0 );								// no negative gov spending
		
	// if government has an accumulated surplus, spend it 
	if ( Deb < 0 && ( flagC == 3 || flagC == 7 ) )
	{
		double maxGadd = max( 0, Tax( 2 ) - G( 2 ) );	// limit to current superavit
		if ( - Deb > maxGadd )
		{
			G( 1 ) += maxGadd;
			Deb += maxGadd;								// discount from accumulated
		}
		else
		{
			G( 1 ) += - Deb;
			Deb = 0;									// use all accumulated surpluses
		}
	}
			
	Gtot += G(1);
	
	// Workers consumption
		
	// base nominal consumption (purchase power created during the period)
	if ( flagFeedLaborMkt == 1 )
		Cons = Wtot1 + Wtot2 + Divtot(2) + B2tot + G(1);// use effective wages info
	else
		Cons = w(2) * LD + Divtot(2) + B2tot + G(1);
	
	// temporal and stock-and-flow (SFC) consistent accounting of savings and entry and exit expenses
	iNet( 1 ) += rD * SavAcc;							// net interest received
	SavAcc *= 1 + rD;									// update unfilled demand from older periods (forced savings)

	switch ( flagCN )
	{
		case 3:											// recover all constrained consumption this period (SFC)
			Sav -= cEntry + cExit;						// considering entry/exit costs
		case 1:											// same but ignoring entry/exit costs (NOT SFC!)
			Cons += Sav;
			break;
		case 4:
			// slow spend of unfulfilled past consumption is necessary to avoid economy overheating
			// so recover up to a limit of current consumption (SFC)
			Sav -= cEntry + cExit;						// considering entry/exit costs
														
			// if consumer savings would get negative, government assumes debt (bail-out)
			if ( SavAcc + Sav < 0 )
			{
				LOG( "\n Consumers bail-out (t=%d): SavAcc+Sav=%.2g  cEntry+cExit=%.2g", t, SavAcc + Sav, cEntry + cExit );
				Gbailout = - ( SavAcc + Sav );
				SavAcc = Sav = 0;
			}
														
		case 2:											// same but ignoring entry/exit costs (NOT SFC!)
			Sav += SavAcc;								// past savings not spent yet
			
			if ( fabs( Sav ) <= ( Cons * Crec ) )		// fit in limit?
			{
				SavAcc = 0;
				Cons += Sav;							// yes: use all savings
			}
			else
			{
				int sign = Sav > 0 ? 1 : -1;
				SavAcc = Sav - sign * Cons * Crec;
				Cons *= 1 + sign * Crec;				// no: spend the limit and save the rest
			}
			break;
		default:
			break;
	}
	
	if (flagTAX == 1)									// Tasse su consumi
	{
		if ( flagFeedLaborMkt == 1 )
		{
			Cons -= tr * ( Wtot1 + Wtot2 );				// consumi netti
			Tax( 1 ) += tr * ( Wtot1 + Wtot2 );			// tasso consumi
		}
		else
		{
			Cons -= tr * w( 2 ) * LD;					// consumi netti
			Tax( 1 ) += tr * w( 2 ) * LD;				// tasso consumi
		}
	}
	
	ALLOC();											// Alloco consumi ad imprese

	B2tot = 0;

	// Sector 2 profits, losses and wealth management
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		c2tot += c2e(j)*f2(1, j);						// Costi totali

		if (flagENTRY >= 2 && Ke(j) > 0)
			ueff(j) = 0;
		else
			ueff(j) = Q2(1, j) / K(j);					// % utilizzo capacita produttiva
		
		if ( Q2(1, j) > 1.01 * K(j) )
			PLOG( "\n ERROR: Q2 > K (t=%d/firm2=%d): Q2=%.3g K=%.3g", t, j, Q2(1, j), K(j) );

		Qtot2 += Q2(1, j);
		
		if ( p2(1, j) <= 0 && Ke(j) == 0 )
			PLOG( "\n ERROR: p2 <= 0 (t=%d/firm2=%d)!", t, j );

		if ( D2(1, j) >= Q2(1, j) + N(2, j) )
		{
			S2(1, j) = p2(1, j) * (Q2(1, j) + N(2, j));
			size2(1, j) = Q2(1, j) + N(2, j);
		}
		else
		{
			S2(1, j) = p2(1, j) * D2(1, j);
			size2(1, j) = D2(1, j);
		}

		if ( Ke(j) > 0 && size2(1, j) > 0 )
			PLOG( "\n ERROR: Ke > 0 e Size > 0 (t=%d/firm2=%d)!", t, j );

		Stot2 += S2(1, j);								// updates total sales

		N(1, j) = Q2(1, j) + N(2, j) - D2(1, j);		// Scorte impresa j
		Nm(1, j) = N(1, j) * p2(1, j);
		if ( N(1, j) < 0 )
		{
			// handle rounding errors when Q2/D2 are larger than 2^53
			if (  ( D2(1, j) < 9e+015 && N(1, j) < -1 ) || - N(1, j) > 1e-010 * D2(1, j) )
				PLOG( "\n ERROR: negative inventories (t=%d/firm2=%d): N=%.3g D2=%.3g", t, j, N(1, j), D2(1, j) );
			N(1, j) = 0;
			Nm(1, j) = 0;
		}
		
		Ntot += N(1, j);								// Scorte totali
		dN(j) = N(1, j) - N(2, j);
		dNm(j) = Nm(1, j) - Nm(2, j);
		dNtot += dN(j);
		dNmtot += dNm(j);

		if ( flagFeedLaborMkt == 1 )
			mol( j ) = S2( 1, j ) - W2( j );			// use latest costs
		else
			mol( j ) = S2( 1, j ) - c2e( j ) * Q2( 1, j );

		Pi2(j) = mol(j) + rD * NW2( 2, j ) - rDeb * ( 1 + ( qc2[ j ] - 1 ) * kB ) * Deb2( 2, j );
		iNet( 1 ) += rD * NW2( 2, j ) - rDeb * ( 1 + ( qc2[ j ] - 1 ) * kB ) * Deb2( 2, j );// net interest received

		if ( Pi2(j) > 0 )
		{			
			// check if above-average profits and pay bonus to workers
			if ( K( j ) > 0 && Pi2( j ) / K( j ) > Pi2rateAvg )
				B2tot += B2( j ) = psi6 * Pi2( j ) * ( 1 - tr );
			// limit dividents to net profits after bonus payments
			Divtot( 1 ) += div2( j ) = min( d2 * Pi2( j ) * ( 1 - tr ), Pi2( j ) * ( 1 - tr ) - B2( j ) );
			Tax( 1 ) += tr * Pi2 ( j );					// tasse
			CF(j) -= tr * Pi2(j);
		}
		
		// consider paid tax and "paid" planned wages (payment advancement in PRODORD)
		CF(j) += Pi2(j) + c2e(j)*Qd(j) - div2(j) - B2( j );

		if ( Deb2(1, j) < -1 )
		{
			LOG( "\n Negative debt (t=%d/firm2=%d): Deb2=%.3g", t, j, Deb2(1, j) );
			Deb2(1, j) = 0;
		}

		// limit credit to available money at the bank for sector 2
		if ( debres2( j ) > TCfree2[ bank2[ j ] ] && TCfree2[ bank2[ j ] ] > -0.1 )
			debres2( j ) = TCfree2[ bank2[ j ] ];
		
		if ( CF(j) < 0 )								// Cash Flow Negativo:
		{
			if ( NW2(1, j) > -CF(j) )					// Riduco ricchezza
				NW2(1, j) += CF(j);
			else
			{
				if ( debres2( j ) >= - CF(j) - NW2(1, j) + 1 )	// Mi indebito
				{
					newDeb = - CF(j) - NW2(1, j) + 1;
					Deb2(1, j) += newDeb;				// adjust debt stock
					if ( TCfree2[ bank2[ j ] ] > -0.1 )	// total credit limit active?
						TCfree2[ bank2[ j ] ] -= newDeb;	// adjust bank credit
					NW2(1, j) = 1;
				}
				else									// Muoio
					NW2(1, j) += CF(j);
			}
		}
		else
		{
			if ( Deb2(1, j) > 0 )
			{
				if ( CF(j) > Deb2(1, j) )
				{
					payDeb = Deb2(1, j);
					NW2(1, j) += CF(j) - payDeb;
				}
				else
					payDeb = CF(j);
				
				Deb2(1, j) -= payDeb;					// adjust debt stock
				if ( TCfree2[ bank2[ j ] ] > -0.1 )		// total credit limit active?
					TCfree2[ bank2[ j ] ] += payDeb;		// adjust bank credit				
			}
			else
				NW2(1, j) += CF(j);
		}

		Pitot2 += Pi2(j);								// Profitti industria 2
		NWtot2 += NW2(1, j);							// Ricchezza industria 2
	}

	if ( is_inf( Deb2(1, j) ) || is_nan( Deb2(1, j) ) || Deb2(1, j) < -1 )
		PLOG( "\n ERROR: invalid debt (t=%d/firm2=%d): Deb2=%.3g", t, j, Deb2(1, j) );
		
	if ( NWtot2 + NWtot1 < 10000 )
		LOG( "\n Net worth is very low (t=%d): NWtot1=%.0lf NWtot2=%.0lf", t, NWtot1, NWtot2 );
}

//--------------------------------------------------------------------------------------------

void ALLOC(void)								// Alloca domanda beni di consumo
{
	RowVector f2temp( F2max );
	RowVector Q2temp( F2max );
	RowVector D2temp( F2max );
	
	double Cres, Cini, Q2res, Q2ini = 0, ftot = 0, D2tot = 0;
	cpi( 1 ) = 0;
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		D2( 1, j ) = 0;
		l2( j ) = 1;							// l1=1 per via dei logaritmi

		if ( flagENTRY >= 2 && Ke( j ) > 0 )	// consider operating firms only
		{
			f2temp( j ) = 0;
			Q2temp( j ) = 0;
		}
		else
		{
			ftot += f2temp( j ) = f2( 1, j );
			Q2ini += Q2temp( j ) = Q2( 1, j ) + N( 2, j );
		}
		if ( f2temp( j ) == 0 && Q2temp( j ) > 0 )
			PLOG( "\n ERROR: operating firm with f2 == 0 (t=%d/firm2=%d): Q2=%.3lf E2=%.3lf", t, j, Q2( 1, j ), E2( 1, j ) );
		if ( f2temp( j ) < 0 )
			PLOG( "\n ERROR: operating firm with f2 < 0 (t=%d/firm2=%d): f2=%.3lf", t, j, f2( 1, j ) );
		if ( Q2temp( j ) < 0 )
			PLOG( "\n ERROR: operating firm with Q2 < 0 (t=%d/firm2=%d): Q2=%.3lf", t, j, Q2( 1, j ) );
		
		cpi( 1 ) += p2( 1, j ) * f2( 1, j );		// Consumer price index
	}
	Q2res = Q2ini;
	
	if ( ftot < 0.999 || ftot > 1.001 )
		LOG( "\n Invalid m.s. sum before alloc (t=%d): f2tot=%.3lf", t, ftot );

	if ( cpi( 1 ) < 0.01 )							// cpi >=1 per non fare esploredere
		LOG( "\n CPI < 0.01 (t=%d): cpi=%.4lf", t, cpi( 1 ) ); // variabili reali

	if ( cpi( 1 ) > 0 )
		Cres = Cini = Cons / cpi( 1 );
	else
	{
		PLOG( "\n ERROR: cpi == 0 (t=%d): cpi=%.3g", t, cpi( 1 ) );
		Cres = Cini = Cons / cpi( 2 );
	}

	while ( Cres >= 1 && Q2res >= 1 )				// Cicla finche tutta la domanda non e assegnata
	{												// (Cres=0) o finche tutte le imprese razionano 	
		ftot = 0;									// (se net worth insufficiente, ftot=0)
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{
			if ( f2temp( j ) == 0 )					// firm has no demand to supply
				continue;
			
			D2temp(j) = Cres * f2temp(j);

			if ( Q2temp(j) > 0 )					// is there available production?
			{
				if ( D2temp(j) < Q2temp(j) )		// Imprese soddisfano tutta la domanda
				{
					D2(1, j) += D2temp(j);
					D2tot += D2temp(j);
					Cres -= D2temp(j);
					Q2res -= D2temp(j);
					Q2temp(j) -= D2temp(j);
					ftot += f2temp( j );			// remaining total shares
				}
				else								// Imprese razionano
				{
					D2(1, j) += Q2temp(j);			// assegnazione domanda residua
					D2tot += Q2temp(j);
					Cres -= Q2temp(j);
					Q2res -= Q2temp(j);
					l2(j) += D2temp(j) - Q2temp(j);
					Q2temp(j) = 0;
					f2temp(j) = 0;
				}
			}
			else									// no production available
			{
				l2(j) += D2temp(j);					// register unfilled demand
				f2temp(j) = 0;
			}
		}
		if ( ftot > 0 )
			f2temp /= ftot;							// rescale remaining shares
		else
			break;									// avoid deadlocks
	}
	
	Sav = Cres;										// potential consumption residual
													// turns into forced savings
	if ( Cres > 0.5 * Cini )
		LOG( "\n Unfilled demand (t=%d): Cpot=%.3g Q2tot=%.3g Ceff=%.3g (-%.0lf%%%%)", 
			 t, Cini, Q2ini, Cini - Cres, 100 * Cres / Cini );
	
	if ( Cres >= 0.01 * Cini && Q2res >= 0.01 * Cini )
	{
		double Q2lost = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			Q2lost += Q2temp( j );
		LOG( "\n Lost production (t=%d): Cres=%.3g Q2res=%.3g Q2gap=%.3g", t, Cres, Q2res, Q2res - Q2lost );
	}
}
