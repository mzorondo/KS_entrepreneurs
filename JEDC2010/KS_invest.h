int capQ2, capSI, capEI;							// production & investment cap counters

void INVEST( void )									// Investimenti
{
	EId = 0;
	flag = 0;
	agetop = 0;
	npayback = 0;
	capQ2 = capSI = capEI = 0;
	double Q2sum = 0, Qdsum = 0, EIsum = 0, EIdsum = 0, SIsum = 0, SIdsum = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		if ( flagENTRY >= 2 && Ke( j ) > 0 )		// Se impresa e entrata periodo t-1
		{											// si deve comprare il K
			Ne( j ) = 0;
			Qd( j ) = 0;
			Kd( j ) = ceil( Ke( j ) / dim_mach ) * dim_mach;
			EId( j ) = Kd( j );
		}
		else
		{
			if ( ! ( K( j ) >= 0 ) )				// test for negative and NaN
			{
				PLOG( "\n ERROR: invalid K (t=%d/firm2=%d): K=%.3g", t, j , K( j ) );
				K( j ) = 0;
			}
			
			if ( Kexp( j ) == 1 && flagENTRY >= 2 )	// Se impresa entra periodo t-2
			{
				De( 1, j ) = u * K( j );			// De = u*K
				if ( De( 1, j ) <= 0 )
					LOG( "\n Entrant without capital, supplier exited (t=%d/firm2=%d): K=%.3g", t, j , K( j ) );
			}
			else
				EXPECT();
			
			Ne(j) = De(1, j)*iota;					// scorte attese
			Qd(j) = max( De(1, j) + Ne(j) - N(2, j), 0);// produzione desiderata

			if (t == 1)
				Kd(j) = Qd(j);						// capitale desiderato
			else
				Kd(j) = Qd(j) / u;

			if ( Qd(j) > K(j) )						// Se produzione desiderata > existing capacita 
				Qd(j) = K(j);						// produttiva dopo investimento, va ridotta!
			
			SCRAP_OLD();							// if desired capital is less than current capital
													// then scrap old machines (without replacing them)

			Ktrig(j) = K(j) * ( 1 + ktrig );					// calcolo soglia per investimento
			Ktrig(j) = ceil( Ktrig(j) / dim_mach ) * dim_mach;	// arrotondamento K trigger
			Ktop(j) = K(j) * ( 1 + ktrigtop );					// calcolo limite superiore per investimento
			Ktop(j) = ceil( Ktop(j) / dim_mach ) * dim_mach;	// arrotondamento K top

			if ( Kd(j) >= Ktrig(j) )							// calcolo investimento espansione 
			{
				if ( ktrig > 0 )
					EId(j) = ceil( ( Ktrig(j) - K(j) ) / dim_mach ) * dim_mach;	// desiderato
				else											// se non c'e trigger, comunque gli 
				{												// investimenti incontrano un limiter superiore
					if ( ktrigtop > 0 && Kd(j) > Ktop(j) )
					{
						EId(j) = ceil( ( Ktop(j) - K(j) ) / dim_mach ) * dim_mach;
						contalfasup++;
					}
					else
						EId(j) = ceil( ( Kd(j) - K(j) ) / dim_mach ) * dim_mach;
				}
			}
			else 
				EId(j) = 0;
			
			EId(j) = max( EId(j), 0 );
		}
			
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
			{
				if ( A2(j) > 0 )
					A2e(j) = A2(j);
				else
					A2e(j) = Am2;
			}
			
			c2e(j) = c2(1, j) / s2(j);				// adjust cost to labor skills
		}

		PRODORD();									// calcolo investimenti totali domandati con credito
		
		Qdsum += Qd( j );							// total desired production
		Q2sum += Q2( 1, j );						// total intended production
		EIdsum += EId( j );							// total desired expansion investment
		EIsum += EI( 1, j );						// total expansion investment
		SIdsum += SId( j );							// total desired substitution investment
		SIsum += SI( 1, j );						// total substitution investment
	}
	
/*	if ( t >= 34 && t <= 36 )
	{
		double S2sum = 0, NW2sum = 0, Deb2sum = 0, debres2sum = 0;
		LOG( "\n\n Qd (t=%d)", t );
		for ( Qdsum = 0, Q2sum = 0, it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
		{
			LOG( "\n  j=%d: Qd=%.0lf Q2=%.0lf S2=%.0lf NW2=%.0lf Deb2=%.0lf res2=%.0lf", j, Qd( j ), Q2( 1, j ), S2( 2, j ), NW2( 1, j ), Deb2( 1, j ), debres2( j ) );
			Qdsum += Qd( j );
			Q2sum += Q2( 1, j );
			S2sum += S2( 2, j );
			NW2sum += NW2( 1, j );
			Deb2sum += Deb2( 1, j );
			debres2sum += debres2( j );
		}
		LOG( "\n Qdsum=%.0lf Q2sum=%.0lf S2sum=%.0lf NW2sum=%.0lf Deb2sum=%.0lf res2sum=%.0lf\n", Qdsum, Q2sum, S2sum, NW2sum, Deb2sum, debres2sum );
	}*/

	double deltaQ = Q2sum / Qdsum - 1;
	double deltaI = ( EIsum + SIsum ) / ( EIdsum + SIdsum ) - 1;
	
	if ( flag > 0 )
	{
		if ( flag == 1 && deltaI < -0.2 )
			LOG( "\n I < EId + SId because of NW2 (t=%d): %.3g instead of %.3g (%.1lf%%%%)",
				 t, EIsum + SIsum, EIdsum + SIdsum, 100 * deltaI );
		if ( flag >= 2 && deltaQ < -0.2 )
			LOG( "\n Q2 < Qd because of %s (t=%d): Q2=%.3g Qd=%.3g (%.1lf%%%%)",
				 flag == 2 ? "NW2" : "credit", t, Q2sum, Qdsum, 100 * deltaQ );
	}
	else
		if ( capQ2 / F2(1) > 0.2 || capEI / F2(1) > 0.2 || capSI / F2(1) > 0.2 )
			LOG( "\n Capped production or investment in sector 2 (t=%d): Q2=%.0lf%%%%, EI=%.0lf%%%%, SI=%.0lf%%%%",
				 t, 100 * capQ2 / F2(1), 100 * capEI / F2(1), 100 * capSI / F2(1) );
	if ( agetop > eta + 1 && ( int ) agetop % 10 == 0 )
		LOG( "\n Old machines not scrapped (t=%d): max_age=%.0lf", t, agetop);
}

//------------------------------------------------------------------------------------------

void EXPECT( void )									// Aspettative domanda imprese industria 2

{
	int lag;
	double D2sum, eSum;
	ColumnVector D2exp( 4 ),  e( 4 );
	
	// weight effective and potential demand to form firm expectation
	for ( lag = 1; lag <= 4; ++lag )
		D2exp( lag ) = ( 1 - e0 ) * D2( lag + 1, j ) + e0 * D2pot( lag + 1, j );
	
	switch (flagEXP)
	{
		default:
		case 0:										// Aspettative miopi
			De(1, j) = D2exp( 1 );
			break;
		case 1:										// Aspettative miopi con memoria 1-4
			e( 1 ) = e1; e( 2 ) = e2; e( 3 ) = e3; e( 4 ) = e4;
			for ( D2sum = 0, eSum = 0, lag = 1; lag <= 4; ++lag )
				if ( D2exp( lag ) > 0 )				// consider only periods with demand
				{
					D2sum += e( lag ) * D2exp( lag );
					eSum +=  e( lag );
				}
			De( 1, j ) = eSum > 0 ? D2sum / eSum : 0;// rescale
			break;
		case 2:										// Aspettative accelerative GD 
			if ( D2exp( 2 ) <= 0 )
				D2exp( 2 ) = 1;
			De( 1, j ) = ( 1 + e5 * ( D2exp( 1 ) - D2exp( 2 ) ) / D2exp( 2 ) ) * D2exp( 1 );
			break;
		case 3:										// Aspettative adattive
			De( 1, j ) = De( 2, j ) + e11 * ( D2exp( 1 ) - De( 2, j ) );
			break;
		case 4:										// Aspettative estrapolative - accelerative
			if ( D2exp( 2 ) <= 0 )
				D2exp( 2 ) = 1;
			if ( GDP( 3 ) <= 0 )
				GDP( 3 ) = 1;
			De( 1, j ) = ( 1 + e21 * ( D2exp( 1 ) - D2exp( 2 ) ) / D2exp( 2 ) + e22 * ( GDP( 2 ) - GDP( 3 ) ) / GDP( 3 ) ) * D2exp( 1 );
			break;
	}
}

//------------------------------------------------------------------------------------------

void SCRAP_OLD( void )								// scrap unused old machines
{
	int toScrap, effScrap = 0;						// max and effective number of machines to scrap / scrapped
	
	if ( flagSCRAP == 0 )							// mode of old machine scrapping
		return;										// 0: no scrapping w/o substitution
		
	if ( flagSCRAP == 1 )
	{												// 1: scrap old machines if unused
		if ( Kd( j ) >= K( j ) )
			return;									// increase in capital required: abort
		
		// max number of machines that can be scrapped
		toScrap = floor( ( K( j ) - Kd( j ) ) / dim_mach );
	}
	else
		toScrap = n_mach( j ) - 1;					// 2: scrap all old machines (except last one)

	for ( i = 1; i <= F1max && toScrap > 0; ++i )	// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t - eta && toScrap > 0; ++tt )	// scan all vintages
			if ( g[tt - 1][i - 1][j - 1] > 0 )		// only if at least one machine is used
			{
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
			}

	effScrap = round( effScrap );
	if ( effScrap > 0 )
	{
		// adjust current capital according to the effective scrapping done
		if ( ! ( n_mach( j ) >= effScrap ) )		// test valid scrap and non-NaN
		{
			PLOG( "\n ERROR: invalid scrapping (t=%d/firm2=%d): effScrap=%.3g n_mach=%.3g", t, j , effScrap, n_mach( j ) );
			n_mach( j ) = 0;
		}
		else
			n_mach( j ) -= effScrap;
		
		K( j ) = n_mach( j ) * dim_mach;
	}
}

//------------------------------------------------------------------------------------------

void SCRAPPING( void )								// Calcola investimenti di rimpiazzo desiderati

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
					// if firm has no wage reference, use average market wage
					double wage = ( w2(j) > 0 ) ? w2(j) : w(1);
					if ( wage > 0 && A(tt, i) > 0 && B(indforn) > 0 )
						payback = p1(1, indforn) / ( wage / ( firmSkill * A(tt, i) ) - wage / ( pubSkill * B(indforn) ) ) / dim_mach;
					else 
					{
						PLOG( "\n ERROR: payback divisione per zero (t=%d/firm2=%d)!", t, j );
						payback = b + 1;			// disable scrapping
					}

					if (payback <= b)
					{
						npayback++;
						if (contSI == 0)
							LOG( "\n First scrapping done (t=%d)", t );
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
	
	SId(j) = max( SId(j), 0 );
	
	if ( num_mach > 0 )
		age_mach(j) /= num_mach;					// weighted average machine age
}

//-------------------------------------------------------------------------------------------

void COSTPROD( void )  			// Calcola costo unitario investimenti di rimpiazzo desiderati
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

	machtemp = floor( machtemp );
	if ( machtemp != 0 )
	{
		LOG( "\n Adjusting K matrix (t=%d/firm2=%d): extra_mach=%d", t, j, ( int ) machtemp );
		
		contmach = round( contmach );
		if ( ! ( contmach >= 0 ) )					// test for negative and NaN
		{
			PLOG( "\n ERROR: invalid machine count (t=%d/firm2=%d): contmach=%d n_mach=%d", t, j , ( int ) contmach, ( int ) n_mach(j) );
		}
		else
		{
			n_mach(j) = contmach;
			K(j) = n_mach(j) * dim_mach;
		}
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
			PLOG( "\n ERROR: nmachprod == 0 (t=%d/firm2=%d)!", t, j );
	}
	
	// if LSD labor market, use the productivity potential considering the labor market
	// but data is only valid for t>2 and for incumbents (non entrants in period)
	if ( flagFeedLaborMkt == 1 && ind_ee2(j) == 0 && t > 2 )
		A2e(j) = A2p(j);							// effective productivity considering labor

	c2e(j) /= s2(j);								// adjust costs to labor skills

	if ( c2e(j) <= 0 || A2e(j) <= 0 )
	{
		if ( n_mach(j) > 0 )
			LOG( "\n Invalid c2e or A2 (t=%d/firm2=%d)", t, j );
		c2e(j) = c2(1, j);							// use nominal cost
		A2e(j) = A2(j);								// and nominal productivity
	}
}

//-------------------------------------------------------------------------------------------

void PRODORD( void )					// Calcola produzione effettiva e ordini investimenti				
{
	double newRestTot = 0, newRestSup = 0, newDeb = 0;
	
	EI(1, j) = 0;						// Nota: l'impresa ha uscite effettive per la produzione, mentre 					
	SI(1, j) = 0;						// per gli investimenti effettua calcoli prudenziali				
	I(1, j) = 0;

	// limit credit to available money at the bank for sector 2
	if ( debres2( j ) > TCfree2[ bank2[ j ] ] && TCfree2[ bank2[ j ] ] > -0.1 )
	{
		newRestSup = debres2( j ) - TCfree2[ bank2[ j ] ];
		debres2( j ) = TCfree2[ bank2[ j ] ];
	}
			
	if ( c2e(j) * Qd(j) <= NW2(1, j) )				// Determina produzione
	{												// but no new debt required
		Q2(1, j) = Qd(j);
		newRestSup = 0;								// credit supply restriction didn't affect
		NW2(1, j) -= c2e(j) * Qd(j);				// pay planned wages in advance
	}
	else
	{
		if ( c2e(j) * Qd(j) <= NW2(1, j) - 1 + debres2(j) )
		{											// enough credit to desired production
			Q2(1, j) = Qd(j);
			newDeb = c2e(j) * Qd(j) - NW2(1, j) + 1;
			newRestSup = 0;							// credit supply restriction didn't affect
			NW2(1, j) = 1;
		}
		else
		{											// credit constrained
			if ( c2e(j) > 0 )
				// adjust production to available resources
				Q2(1, j) = max( ( NW2(1, j) - 1 + debres2(j) ) / c2e(j), 0 );
			else 
			{
				PLOG( "\n ERROR: c2e == 0 (t=%d/firm2=%d)!", t, j );
				Q2(1, j) = 0;
			}

			newRestTot = ( Qd(j) - Q2(1, j) ) * c2e(j);	// total credit restriction
			newRestSup = min( newRestSup, newRestTot );	// supply restriction component
			NW2(1, j) = 1;
			newDeb = debres2(j);

			if ( Q2(1, j) < 1 )						// Se impresa non riesce a produrre, muore
				NW2(1, j) = 0;
				
			flag = ( newRestSup > 0 ) ? 3 : 2;			// shortage reason
			
			if ( I(2, j) > 0 )  // conto quante imprese che hanno pagate macchine non riescono a produrre
				contQI++;
				
			if ( flagENTRY >= 2 && Kexp(j) == 1 )
				LOG( "\n Firm exit in 1st period by credit constraint (t=%d/firm2=%d)", t, j );
			
			capQ2++;
		}
	}
		
	Deb2(1, j) += newDeb;							// adjust debt stock
	debres2(j) -= newDeb;
	if ( TCfree2[ bank2[ j ] ] > -0.1 )				// total credit limit active?
		TCfree2[ bank2[ j ] ] -= newDeb;			// adjust bank credit
	DebRestSup2 += newRestSup;						// global credit restriction accumulators
	DebRestTot2 += newRestTot;
	
	if (flagENTRY >= 2 && Ke(j)>0)
		Ld2(1, j) = 0;
	else
	{
		if (A2e(j) > 0)
			Ld2(1, j) = round( Q2(1, j) / A2e(j) );	// Domanda lavoro
		else 
			PLOG( "\n ERROR: A2e == 0 (t=%d/firm2=%d)!", t, j );
	}

	NW = NW2(1, j);							// Calcoli teorici e prudenziali per determinare investimenti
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
			PLOG( "\n ERRORE p1 <= 0 (t=%d/firm1=%d)!", t, indforn );
		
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
					LOG( "\n Entrant fails to invest (t=%d/firm2=%d)", t, j );
				}
			}
			prestmax = 0;
			NW = 0;
			capEI++;
		}
	}

	if (flagENTRY >= 2 && Ke(j)>0 && EI(1, j) <= 0)
		PLOG( "\n ERROR: imprese entrate non investono (t=%d/firm2=%d)!", t, j );

	indforn = int(fornit(j));
	p1prova = p1(1, indforn);						// Necessario altrimenti mi crea function p1!
	if (p1prova <= 0)
		PLOG( "\n ERROR: p1 <= 0 (t=%d/firm1=%d)!", t, indforn );
	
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
	
	EI(1, j) = max( EI(1, j), 0 );					// round up to make sure is positive
	SI(1, j) = max( SI(1, j), 0 );
	I(1, j) = EI(1, j) + SI(1, j);					// Investimenti domandati totali impresa

	if (flag < 2)
		if (EI(1, j) < EId(j) || SI(1, j) < SId(j))
			flag = 1;
}
