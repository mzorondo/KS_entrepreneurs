int capQ2, capSI, capEI;							// production & investment cap counters

void INVEST(void)									// Investimenti

{
	EId = 0;
	flag = 0;
	agetop = 0;
	npayback = 0;
	capQ2 = capSI = capEI = 0;
	double Q2sum = 0, Qdsum = 0, EIsum = 0, EIdsum = 0, SIsum = 0, SIdsum = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		EXPECT();
		if (Kexp(j) == 1 && flagENTRY >= 2)			// Se impresa entra periodo t-2
		{
			De(1, j) = u*K(j);						// De = u*K
			if (De(1, j) <= 0)
			{
				char out[128];
				sprintf(out, "\n ERRORE: Kexp=1 & De=0!!! %lf %lf %d", De(1, j), K(j), j);
				plog(out);
				De(1, j) = u * I(1, j);				// use ordered capital as proxy
			}
		}
		Ne(j) = De(1, j)*iota;						// scorte attese

		Qd(j) = De(1, j) + Ne(j) - N(2, j);			// produzione desiderata

		if (Qd(j) < 0)
			Qd(j) = 0;

		if (t == 1)
			Kd(j) = Qd(j);							// capitale desiderato
		else
			Kd(j) = Qd(j) / u;
		
		SCRAP_OLD();					// if desired capital is less than current capital
										// then scrap old machines (without replacing them)

		Ktrig(j) = K(j)*(1 + ktrig);					// calcolo soglia per investimento
		Ktrig(j) = ROUND(Ktrig(j) / dim_mach)*dim_mach;	// arrotondamento K trigger
		Ktop(j) = K(j)*(1 + ktrigtop);					// calcolo limite superiore per investimento
		Ktop(j) = ROUND(Ktop(j) / dim_mach)*dim_mach;	// arrotondamento K top

		if (Kd(j) >= Ktrig(j))						// calcolo investimento espansione 
		{
			if (ktrig > 0)
				EId(j) = Ktrig(j) - K(j);			// desiderato
			else									// se non c'e trigger, comunque gli 
			{										// investimenti incontrano un limiter superiore
				if (ktrigtop > 0 && Kd(j) > Ktop(j))
				{
					EId(j) = Ktop(j) - K(j);
					contalfasup++;
				}
				else
					EId(j) = floor((Kd(j) - K(j)) / dim_mach)*dim_mach;
			}
		}
		else 
			EId(j) = 0;

		if (flagENTRY >= 2 && Ke(j)>0)				// Se impresa e entrata periodo t-1
		{											// si deve comprare il K
			Kd(j) = Ke(j);
			EId(j) = Kd(j);
		}

		if (Qd(j) > K(j))							// Se produzione desiderata > capacita
			Qd(j) = K(j);							// produttiva dopo investimento,
													// va ridotta!

		SCRAPPING();								// calcolo investimenti sostituzione

		if (Qd(j) > 0 && Qd(j) < K(j))				// Produzione minore capitale: uso
			COSTPROD();								// macchine piu produttive
		else
		{
			// if LSD labor market, use the productivity potential considering the labor skills
			// but data is only valid for t>2 and for incumbents (non entrants in period)
			if ( flagFeedLaborMkt == 1 && ind_ee2(j) == 0 && t > 2 )
				A2e(j) = A2p(j);
			else
				A2e(j) = A2(j);
			
			c2e(j) = c2(1, j) / s2(j);				// adjust cost to labor skills
		}

		PRODORD();						// calcolo investimenti totali domandati con credito
		
		Qdsum += Qd( j );							// total desired production
		Q2sum += Q2( 1, j );						// total intended production
		EIdsum += EId( j );							// total desired expansion investment
		EIsum += EI( 1, j );						// total expansion investment
		SIdsum += SId( j );							// total desired substitution investment
		SIsum += SI( 1, j );						// total substitution investment
		
	}

	double deltaQ = Q2sum / Qdsum - 1;
	double deltaI = ( EIsum + SIsum ) / ( EIdsum + SIdsum ) - 1;
	
	if (flag == 1 && deltaI < -0.1)
		LOG( "\n I < EId + SId because of W2 (t=%d): %.3g instead of %.3g (%.1lf%%)",
			 t, EIsum + SIsum, EIdsum + SIdsum, 100 * deltaI );
	if (flag == 2 && deltaQ < -0.1)
		LOG( "\n Q2 < Qd because of W2 (t=%d): %.3g instead of %.3g (%.1lf%%)",
			 t, Q2sum, Qdsum, 100 * deltaQ );
	if ( capQ2 / F2(1) > 0.1 || capEI / F2(1) > 0.1 || capSI / F2(1) > 0.1 )
		LOG( "\n Capped production or investment in sector 2 (t=%d): Q2=%.0lf%%, EI=%.0lf%%, SI=%.0lf%%",
			 t, 100 * capQ2 / F2(1), 100 * capEI / F2(1), 100 * capSI / F2(1) );

	Itot = 0;
	ninv = 0;
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		Itot += I(1, j);
		if (I(1, j) < 0 || EI(1, j) < 0 || SI(1, j) < 0)
			plog("\n ERRORE: I < 0 ");
		if (I(1, j) == 0)
			ninv++;
	}
	Itot /= dim_mach;

	if (agetop > eta + 1)
		LOG( "\n Old machines not scrapped (t=%d): max_age=%l.0f", t, agetop);
}

//------------------------------------------------------------------------------------------

void EXPECT(void)									// Aspettative domanda imprese industria 2

{
	double D2_2, D2_3, D2_4, D2_5;
	
	switch ( flagEXP2 )								// choode past data to use
	{
		default:
			plog( "\n Invalid flabExpect");
		case 0:										// effective past production data
			D2_2 = D2(2, j);
			D2_3 = D2(3, j); 
			D2_4 = D2(4, j);
			D2_5 = D2(5, j);
			break;
		case 1:										// effective past demand data
			D2_2 = D2pot(2, j);
			D2_3 = D2pot(3, j); 
			D2_4 = D2pot(4, j);
			D2_5 = D2pot(5, j);
			break;
		case 2:										// mean of past production and demand data
			D2_2 = ( D2(2, j) + D2pot(2, j) ) / 2; 
			D2_3 = ( D2(3, j) + D2pot(3, j) ) / 2; 
			D2_4 = ( D2(4, j) + D2pot(4, j) ) / 2; 
			D2_5 = ( D2(5, j) + D2pot(5, j) ) / 2;
			break;
	}
	
	switch (flagEXP)
	{
		default:
			plog("\n ERRORE aspettative!");
		case 0:										// Aspettative miopi
			De(1, j) = D2_2;
			break;
		case 1:										// Aspettative miopi con memoria 1-4
			De(1, j) = e1 * D2_2 + e2 * D2_3 + e3 * D2_4 + e4 * D2_5;
			break;
		case 2:										// Aspettative accelerative GD 
			if (D2_3 <= 0)
				D2_3 = 1;
			De(1, j) = ( 1 + e0 * ( D2_2 - D2_3 ) / D2_3 ) * D2_2;
			break;
		case 3:										// Aspettative adattive
			De(1, j) = De(2, j) + e11 * ( D2_2 - De(2, j) );
			break;
		case 4:										// Aspettative estrapolative - accelerative
			if (D2_3 <= 0)
				D2_3 = 1;
			if (GDP(3) <= 0)
				GDP(3) = 1;
			De(1, j) = ( 1 + e21 * ( D2_2 - D2_3 ) / D2_3 + e22 * ( GDP(2) - GDP(3) ) / GDP(3) ) * D2_2;
			break;
	}
}

//------------------------------------------------------------------------------------------

void SCRAP_OLD( void )								// scrap unused old machines
{
	int maxScrap, toScrap, effScrap = 0;			// max and effective number of machines to scrap / scrapped
	
	if ( flagSCRAP == 0 )							// mode of old machine scrapping
		return;										// 0: no scrapping w/o substitution
		
	if ( flagSCRAP == 1 )
	{												// 1: scrap old machines if unused
		if ( Kd( j ) >= K( j ) )
			return;									// increase in capital required: abort
		
		// max number of machines that can be scrapped
		maxScrap = toScrap = floor( ( K( j ) - Kd( j ) ) / dim_mach );
	}
	else
		maxScrap = toScrap = n_mach( j ) - 1;		// 2: scrap all old machines (except last one)

	for ( i = 1; i <= F1max && toScrap > 0; ++i )	// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t - eta && toScrap > 0; ++tt )	// scan all vintages
			if ( g[tt - 1][i - 1][j - 1] > 0 )		// only if at least one machine is used
				if ( g[tt - 1][i - 1][j - 1] >= toScrap )
				{
					effScrap += toScrap;
					g[tt - 1][i - 1][j - 1] -= toScrap;
					g_c[tt - 1][i - 1][j - 1] -= toScrap; 
					gtemp[tt - 1][i - 1][j - 1] -= toScrap; 
					toScrap = 0;
				}
				else
				{
					effScrap += g[tt - 1][i - 1][j - 1];
					toScrap -= g[tt - 1][i - 1][j - 1];
					g[tt - 1][i - 1][j - 1] = 0;
					g_c[tt - 1][i - 1][j - 1] = 0;
					gtemp[tt - 1][i - 1][j - 1] = 0;
				}

	if ( effScrap > 0 )
	{
		// adjust current capital according to the effective scrapping done
		n_mach( j ) -= round( effScrap );
		K( j ) = n_mach( j ) * dim_mach;
	}
}

//------------------------------------------------------------------------------------------

void SCRAPPING(void)								// Calcola investimenti di rimpiazzo desiderati

{
	SId(j) = 0;
	indforn = int(fornit(j));
	age_mach(j) = 0;								// average machine age
	double num_mach = 0;							// total firms machines
	double firmSkill = 1, pubSkill = 1;				// skill level (default is 1)

	for ( i = 1; i <= F1max; ++i )					// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t; ++tt )
			if ( A( tt, i ) > 0 )					// only if vintage was actually produced
			{
				if( flagFirmLBU == 1 )				// only use skill if applicable
				{
					firmSkill = s2A2[tt - 1][i - 1][j - 1];	// current firm skill for that vintage
					pubSkill = sigmaA2;						// current public skills for new vintage
				}

				num_mach += g[tt - 1][i - 1][j - 1];		// compute totals for calculating average
				age_mach(j) += age[tt - 1][i - 1][j - 1] * g[tt - 1][i - 1][j - 1];

				if (age[tt - 1][i - 1][j - 1] > agetop)
					agetop = age[tt - 1][i - 1][j - 1];
				C_pb[tt - 1][i - 1][j - 1] = 0;
				g_pb[tt - 1][i - 1][j - 1] = 0;								// Se macchina non deve essere
				if (g[tt - 1][i - 1][j - 1] > 0 && A(tt, i) < B(indforn))	// sostituita (>b) g_pb rimane 0
				{															// altrimenti memorizzo numero 
					if ( w2(j) > 0 && A(tt, i) > 0 && B(indforn) > 0 )
						payback = p1(1, indforn) / ( w2(j) / ( firmSkill * A(tt, i) ) - w2(j) / ( pubSkill * B(indforn) ) ) / dim_mach;
					else 
					{
						plog("\n ERRORE: payback divisione per zero!!!");
						payback = b + 1;			// disable scrapping
					}

					if (payback <= b)
					{
						npayback++;
						if (contSI == 0)
							LOG( "\n Primo Scrapping (t=%d)", t );
						contSI++;
						g_pb[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];
						C_pb[tt - 1][i - 1][j - 1] = ( 1 / firmSkill ) * w2(j) / A(tt, i);
													// costo produzione macchine sostituire
						SId(j) += dim_mach*g_pb[tt - 1][i - 1][j - 1];	
													// Invest. sostituz. desiderati					
					}
				}
				
				if (g[tt - 1][i - 1][j - 1] > 0 && g_pb[tt - 1][i - 1][j - 1] == 0 && age[tt - 1][i - 1][j - 1] > eta)
				{ 
					// Macchine scrappate anche se superano eta massima
					g_pb[tt - 1][i - 1][j - 1] = g[tt - 1][i - 1][j - 1];
					C_pb[tt - 1][i - 1][j - 1] = ( 1 / firmSkill ) * w2(j) / A(tt, i);	
													// costo produzione macchine sostituire
					SId(j) += dim_mach*g_pb[tt - 1][i - 1][j - 1];	
													// Invest. sostituz. desiderati
				}
			}
	
	if ( num_mach > 0 )
		age_mach(j) /= num_mach;					// weighted average machine age
}

//-------------------------------------------------------------------------------------------

void COSTPROD(void)  			// Calcola costo unitario investimenti di rimpiazzo desiderati
{
	A2e(j) = 0;
	c2e(j) = 0;
	nmachprod = ceil(Qd(j) / dim_mach);				// Numero di macchine necessarie per produzione
	nmp_temp = nmachprod;
	double skill = 1;								// skill level (default is 1)

	machtemp = K(j) / dim_mach;
	contmach = 0;
	for ( i = 1; i <= F1max; ++i )					// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t; ++tt )
			if ( A( tt, i ) > 0 )					// only if vintage was actually produced
			{
				machtemp -= g_c[tt - 1][i - 1][j - 1];
				contmach += g_c[tt - 1][i - 1][j - 1];
			}

	if ( ( int ) machtemp != 0 || ( int ) K(j) == 0)
	{
		LOG( "\n K != g[] (t=%d/firm2=%d): extra_mach=%.0lf", t, j, machtemp);
		n_mach(j) = round( contmach );
		K(j)=n_mach(j)*dim_mach;
	}

	while (nmp_temp > 0)							// Cicla finche non troviamo il mix di macchine
	{												// piu produttivo
		Amax = 0;
		imax = 0;
		jmax = 0;
		tmax = 0;

		for ( i = 1; i <= F1max; ++i )				// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )			// Trovo macchina con produttivita massima
				if ( A( tt, i ) > 0 )				// only if vintage was actually produced
				{
					if( flagFirmLBU == 1 )					// only use skill if applicable
						skill = s2A2[tt - 1][i - 1][j - 1];	// current skill for that vintage

					if (g_c[tt - 1][i - 1][j - 1] > 0 && ( skill * A(tt, i) ) > Amax)
					{
						Amax = skill * A(tt, i);
						imax = i;
						jmax = j;
						tmax = tt;
					}
				}

		if (nmachprod>0)
		{
			if( flagFirmLBU == 1 )							// only use skill if applicable
				skill = s2A2[tmax - 1][imax - 1][jmax - 1];	// current skill for best vintage

			if (g_c[tmax - 1][imax - 1][jmax - 1] >= nmp_temp)	// Produzione resid. <= dim. macchina
			{
				A2e(j) += skill * A(tmax, imax)*nmp_temp / nmachprod;
				c2e(j) += ( 1 / skill ) * ( w2(j) / A(tmax, imax) )*nmp_temp / nmachprod;
				g_c[tmax - 1][imax - 1][jmax - 1] -= nmp_temp;
				nmp_temp = 0;						// usciamo da while
			}
			else									// Produzione resid. > dim. macchina
			{
				A2e(j) += skill * A(tmax, imax)*g_c[tmax - 1][imax - 1][jmax - 1] / nmachprod;
				c2e(j) += ( 1 / skill ) * ( w2(j) / A(tmax, imax) )*g_c[tmax - 1][imax - 1][jmax - 1] / nmachprod;
				nmp_temp -= g_c[tmax - 1][imax - 1][jmax - 1];
				g_c[tmax - 1][imax - 1][jmax - 1] = 0;	// Eliminiamo macchina + produttiva
			}											// in modo che non sia scelta
		}
		else 
			plog("\n ERRORE: nmachprod = 0!!!");
	}
	
	// if LSD labor market, use the productivity potential considering the labor market
	// but data is only valid for t>2 and for incumbents (non entrants in period)
	if ( flagFeedLaborMkt == 1 && ind_ee2(j) == 0 && t > 2 )
		A2e(j) = A2p(j);							// effective productivity considering labor

	c2e(j) /= s2(j);								// adjust costs to labor skills

	if ( c2e(j) <= 0 || A2e(j) <= 0 )
	{
		if ( n_mach(j) > 0 )
			LOG( "\n Invalid unit cost c2e or productivity A2 (t=%d/firm2=%d)", t, j );
		c2e(j) = c2(1, j);							// use nominal cost
		A2e(j) = A2(j);								// and nominal productivity
	}
}

//-------------------------------------------------------------------------------------------

void PRODORD(void)						// Calcola produzione effettiva e ordini investimenti				
{
	EI(1, j) = 0;				// Nota: l'impresa ha uscite effettive per la produzione, mentre 					
	SI(1, j) = 0;				// per gli investimenti effettua calcoli prudenziali				
	I(1, j) = 0;

	if (Deb2(1, j) > Debmax2(j) && Deb2(1, j) > Deb2(2, j))
		plog("\n ERRORE: Deb > Debmax!!! +++");

	if (c2e(j)*Qd(j) <= W2(1, j))					// Determina produzione
	{
		Q2(1, j) = Qd(j);
		W2(1, j) -= c2e(j)*Qd(j);
	}
	else
		if (c2e(j)*Qd(j) <= W2(1, j) + debres2(j))
		{
			Deb2(1, j) += c2e(j)*Qd(j) - W2(1, j);
			debres2(j) -= c2e(j)*Qd(j) - W2(1, j);
			Q2(1, j) = Qd(j);
			W2(1, j) = 1;
		}
		else
		{
			if (c2e(j) > 0)
				Q2(1, j) = (W2(1, j) + debres2(j)) / c2e(j);
			else 
				plog("\n ERRORE: c2e(j) == 0!!!");
			
			W2(1, j) = 1;
			Deb2(1, j) += debres2(j);
			debres2(j) = 0;
			if (Q2(1, j) < 1)						// Se impresa non riesce a produrre, muore
				W2(1, j) = 0;
				
			flag = 2;
			if (I(2, j) > 0)  // conto quante imprese che hanno pagate macchine non riescono a produrre
				contQI++;
				
			if (flagENTRY >= 2 && Kexp(j) == 1)
				LOG( "\n Kexp=1 e Debito x Prod. (t=%d/firm2=%d)", t, j );
			
			capQ2++;
		}
	
	if (flagENTRY >= 2 && Ke(j)>0)
		Ld2(1, j) = 0;
	else
	{
		if (A2e(j) > 0)
			Ld2(1, j) = Q2(1, j) / A2e(j);			// Domanda lavoro
		else 
			plog("\n ERRORE: A2e(j) == 0!!!");
	}

	NW = W2(1, j);							// Calcoli teorici e prudenziali per determinare investimenti
	prestmax = Lambda*mol(j);				// Limite max a nuovi prestiti (ratio: prudenza)
	if (prestmax < 0)
		prestmax = 0;
	if (debres2(j) > prestmax)
		prestmax = debres2(j);
	
	indforn = int(fornit(j));
	if ((EId(j) / dim_mach)*p1(1, indforn) < NW)
	{
		EI(1, j) = EId(j);
		NW -= (EId(j) / dim_mach)*p1(1, indforn);
	}
	else
	{
		p1prova = p1(1, indforn);					// Necessario altrimenti mi crea function p1!
		if (p1prova <= 0)
			plog("\n ERRORE p1 <=0!!!");
		
		if ((EId(j) / dim_mach)*p1prova - NW <= prestmax)
		{
			EI(1, j) = EId(j);
			prestmax -= (EId(j) / dim_mach)*p1(1, indforn) - NW;
			NW = 0;
		}
		else
		{
			EI(1, j) = floor((NW + prestmax) / p1(1, indforn))*dim_mach;
			if (flagENTRY >= 2 && Ke(j)>0 && EI(1, j) == 0)		// Impresa appena entrata..
			{
				if (NW + prestmax >= p1(1, indforn))			// ... compra 1 macchina
					EI(1, j) = dim_mach;
				else											// ... o muore
				{
					Ke(j) = 0;
					f2(1, j) = 0;
					f2(2, j) = 0;
					f2(3, j) = 0;
					LOG( "\n Imprese entrate non riescono ad investire (t=%d/firm2=%d)", t, j );
				}
			}
			prestmax = 0;
			NW = 0;
			capEI++;
		}
	}

	if (flagENTRY >= 2 && Ke(j)>0 && EI(1, j) <= 0)
		plog("\n ERRORE: imprese entrate non investono!!!");

	indforn = int(fornit(j));
	p1prova = p1(1, indforn);						// Necessario altrimenti mi crea function p1!
	if (p1prova <= 0)
		plog("\n ERRORE: p1 <=0!!!");
	
	if ((SId(j) / dim_mach)*p1prova < NW)
		SI(1, j) = SId(j);
	else
	{
		if ((SId(j) / dim_mach)*p1prova - NW <= prestmax)
			SI(1, j) = SId(j);
		else
		{
			SI(1, j) = floor((NW + prestmax) / p1(1, indforn))*dim_mach;
			capSI++;
		}
	}

	I(1, j) = EI(1, j) + SI(1, j);					// Investimenti domandati totali impresa
	
	if (flag != 2)
		if (EI(1, j) < EId(j) || SI(1, j) < SId(j))
			flag = 1;
}
