void TECHANGE( void )
{
	// do technical change according to the regime
	if ( flagTCGEN == 1 )
		TECHANGEX();							// Technical change exogenous
	else
		TECHANGEND();					 		// Technical change endogenous
}

//--------------------------------------------------------------------------------------------

void TECHANGEX(void)							// Progresso Tecnico settore macchinari
{
	B1new = 0;
	
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if (flagTC == 2)  						// Progresso tecnico deterministico
			epss = x0;
		else
		{
			epss = 100;
			while (epss < -x7 || epss > x7)
				epss = gasdev();
		}
		
		B1new(i) = B1(i)*(1 + epss);			// Produttivita nuovo macchinario

		if (flagTC == 1 || flagTC == 2)
		{
			if (B1new(i) > B1(i))
			{
				B1(i) = B1new(i);				// Aggiorno produttivita macchinario impresa i
				if ( t < Tmax )					// Aggiorno matrice macchine esistenti
					A(t + 1, i) = B1new(i);
			}
			else
				if ( t < Tmax )
					A(t + 1, i) = A(t, i);
		}

		if (flagTC == 2)
			epss = x0;
		else
		{
			epss = 100;
			while (epss < -x6 || epss > x6)		// Innovazione processo
				epss = gasdev();
		}

		if ((flagTC == 1 || flagTC == 2))
			if (A1(i)*(1 + epss) > A1(i))
				A1(i) *= (1 + epss);			// Aggiorno produttivita macchinario impresa i
	}
}

//--------------------------------------------------------------------------------------------

void TECHANGEND(void) // Cambiamento Tecnico Endogeno
{
	if (flagFRONT == 1)
	{
		B1front(1) = B1front(2)*(1 + x3);
		A1front(1) = A1front(2)*(1 + x4);
	}
	
	if (flagFRONT == 1 && flagFRONTEX == 3)				// Espansione frontiera esogena
	{													// formata da imprese stilizzate
		for ( i = 1; i <= F1max; ++i )					// run over vintages from firms operating or not  
		{
			B1w(i) = B1(i);
			A1w(i) = A1(i);
		}
		for (i = 1; i <= F1f; i++)
		{

			rnd = betadev(alpha3, beta3);				// Estraggo da Beta(alpha3,beta3);
			rnd = uinf + rnd*(usup - uinf);				// Riscalo su supporto (uinf,usup)
			if (rnd>0)
			{
				B1f(i) = B1f(i)*(1 + rnd);
				if (flagPAT >= 1)						// Se ci sono patent, inizializzo durata
					Patw(F1max + i) = patdur + 1;
			}
			rnd = betadev(alpha3, beta3);				// Estraggo da Bet(alpha3,beta3);
			rnd = uinf + rnd*(usup - uinf);				// Riscalo su supporto (uinf,usup)	
			if (rnd>0)
			{
				A1f(i) = A1f(i)*(1 + rnd);
				if (flagPAT >= 1)						// Se ci sono patent, inizializzo durata
					Patw(F1max + i) = patdur + 1;
			}
			B1w(F1max + i) = B1f(i);						// Creo unico vettore con imprese nazionaoi e straniere
			A1w(F1max + i) = A1f(i);
			if (flagPAT >= 1 && Pat( i ) >= 1)
				Patw(F1max + i)--;
		}
	}

	LD1rdtot = 0;
	Inn = 0;
	Imm = 0;
	B1inn = 0.00001;									// Inizializzo in modo che se
	A1inn = 0.00001;									// non innovo o imito scelgo
	B1imm = 0.00001;									// macchina corrente
	A1imm = 0.00001;
	Inntot1 = 0;
	Inntot2 = 0;
	Immtot1 = 0;
	Immtot2 = 0;
	parbertot = 0;
	parbertot1 = 0;
	B1max = 0;
	A1max = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		RD(1, i) = nu*S1(1, i);							// Allocazione risorse R&D				
		if (S1(1, i) == 0)								// Se nel periodo precedente clienti non hanno investito,
		{												// impresa investe in RD come nel periodo precedente
			RD(1, i) = RD(2, i);						// Ci accade anche nel periodo t+1 alle imprese
			if (nclient(1, i) < exit1)					// entrate al tempo t (perche c'e time-to-build)
				LOG( "\n nclient < exit1 (t=%d/firm1=%d)!", t, i );
		}
		if (w1(i)>0)
			Ld1rd(i) = round( RD(1, i) / w1(i) );		// Domanda lavoratori R&D
		else 
		{
			LOG( "\n w1 == 0 (t=%d/firm1=%d)!", t, i );
			Ld1rd(i) = round( RD(1, i) / w(1) );
		}
		
		LD1rdtot += Ld1rd( i );							// Domanda lavoro aggregata R&D
	}
	
	double shortage = 1;								// no shortage scaling
	if ( LD1rdtot > LD1max * LS )						// hard limit in sector 1
	{
		shortage = LD1max * LS / LD1rdtot;				// shortage factor
		LOG( "\n R&D labor shortage (t=%d): shortage=%.3lf", t, shortage );
	}

	LD1rdtot = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{ 	// adjust to labor shortage
		double laborShort = ceil( ( 1 - shortage ) * Ld1rd( i ) );
		Ld1rd( i ) -= laborShort;						// adjust firm R&D labor
		RD( 1, i ) -= laborShort * w1( i ); 			// adjust R&D expense
		
		if ( flagRD == 0 )								// R&D nominale (utilizza fatturato)
		{
			RDin(i) = RD(1, i) * xi;
			RDim(i) = RD(1, i) * ( 1 - xi );
			if ( t == 1 )
				LOG( "\n Innovation driven by sales (success rate -> 100%%%%)" );
		}
		else											// R&D reale (utilizza lavoratori)
		{
			double LSgrowth = ( LS - LS0 ) / LS0;		// labor supply historical growth
			double adjustedLdRd = round( Ld1rd(i) / ( 1 + LSgrowth ) );	// normalized R&D labor demand
			RDin(i) = adjustedLdRd * xi;				// use normalized R&D
			RDim(i) = adjustedLdRd * ( 1 - xi );		// to avoid Inn/Imm -> 1
		}

		LD1rdtot += Ld1rd( i );							// Domanda lavoro aggregata R&D

		parber = 1 - exp(-zeta1*RDin(i));				// Primo stadio innovazione
		parbertot += parber;							// Parametro Bernulli
		Inn(i) = bnldev(parber, 1);						// Estraggo da Binomiale con n=1 e p=parber

		parber = 1 - exp(-zeta2*RDim(i));				// Primo stadio imitazione
		parbertot1 += parber;							// Parametro Bernulli
		Imm(i) = bnldev(parber, 1);						// Estraggo da Binomiale con n=1 e p=parber

		if (Inn(i) == 1)								// Impresa innova
		{
			Inntot1++;
			if (flagFRONT == 1)							// Frontiera Esogena
			{
				if (flagFRONTEX == 0 || flagFRONTEX == 3)	// Innovation local
				{
					rnd = betadev(alpha1, beta1);		// Estraggo da Beta(alpha1,beta1);
					rnd = x1inf + rnd*(x1sup - x1inf);	// Riscalo su supporto (x1inf,x1sup)
					B1inn(i) = B1(i)*(1 + rnd);
					if (B1inn(i) > B1front(1) && flagFRONTEX == 1)
					{
						B1inn(i) = B1front(1);
						contfront++;
					}
					rnd = betadev(alpha1, beta1);		// Estraggo da Beta(alpha1,beta1);
					rnd = x1inf + rnd*(x1sup - x1inf);	// Riscalo su supporto (x1inf,x1sup)
					A1inn(i) = A1(i)*(1 + rnd);
					if (A1inn(i) > A1front(1) && flagFRONTEX == 1)
					{
						A1inn(i) = A1front(1);
						contfront++;
					}
				}
				if (flagFRONTEX == 1 || flagFRONTEX == 2)	// Innovazione agganciata frontiera
				{
					rnd = betadev(alpha1, beta1);		// Estraggo da Beta(alpha1,beta1);
					B1inn(i) = rnd*B1front(1);
					rnd = betadev(alpha1, beta1);		// Estraggo da Beta(alpha1,beta1);
					A1inn(i) = rnd*A1front(1);
				}
			}

			if (flagFRONT == 2)							// Frontiera Endogena
			{
				rnd = betadev(alpha1, beta1);			// Estraggo da Beta(alpha1,beta1);
				rnd = x1inf + rnd*(x1sup - x1inf);		// Riscalo su supporto (x1inf,x1sup)
				B1inn(i) = B1(i)*(1 + rnd);
				rnd = betadev(alpha1, beta1);			// Estraggo da Bet(alpha1,beta1);
				rnd = x1inf + rnd*(x1sup - x1inf);		// Riscalo su supporto (x1inf,x1sup)	
				A1inn(i) = A1(i)*(1 + rnd);
			}

			if (flagFRONT == 1 && flagFRONTEX < 3 && B1inn(i) > B1front(1))
			{
				LOG( "\n Oltre la frontiera (t=%d/firm1=%d): B1=%.3g B1front=%.3g", t, i, B1inn(i), B1front(1) );
				B1inn(i) = B1front(1);
				contfront++;
			}

			if (flagFRONT == 1 && flagFRONTEX < 3 && A1inn(i) > A1front(1))
			{
				LOG( "\n Oltre la frontiera (t=%d/firm1=%d): A1=%.3g A1front=%.3g", t, i, A1inn(i), A1front(1) );
				A1inn(i) = A1front(1);
				contfront2++;
			}

			if (flagPAT == 2)							// Patent breadth
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{
					if (B1inn(i) >= B1(ii)*(1 - patbre) && B1inn(i) <= B1(ii)*(1 + patbre))
					{
						B1inn(i) = 0.00001;				// Non innovo
						A1inn(i) = 0.00001;
					}
					if (A1inn(i) >= A1(ii)*(1 - patbre) && A1inn(i) <= A1(ii)*(1 + patbre))
					{
						B1inn(i) = 0.00001;
						A1inn(i) = 0.00001;				// Non innovo
					}
				}
				if (flagFRONT == 1 && flagFRONTEX == 3)	// Se c'e frontiera esogena stilizzata
				{										// non si possono copiare neanche quest'ultime
					for (ii = 1; ii <= F1f; ii++)
					{
						if (B1inn(i) >= B1f(ii)*(1 - patbre) && B1inn(i) <= B1f(ii)*(1 + patbre))
						{
							B1inn(i) = 0.00001;			// Non innovo
							A1inn(i) = 0.00001;
						}
						if (A1inn(i) >= A1f(ii)*(1 - patbre) && A1inn(i) <= A1f(ii)*(1 + patbre))
						{
							B1inn(i) = 0.00001;
							A1inn(i) = 0.00001;			// Non innovo
						}
					}
				}
			}
			if (A1inn(i) == 0 || B1inn(i) == 0 || A1(i) == 0 || B1(i) == 0)
				PLOG( "\n ERROR: B1 == 0 (t=%d/firm1=%d)!", t, i );
		}

		if (Imm(i) == 1)								// Impresa imita
		{
			if (Imm(i) == 1 && xi == 1)
				PLOG( "\n ERROR: imitazione non richiesta (t=%d/firm1=%d)!", t, i );
			Immtot1++;
			Tdtot = 0;
			if (flagFRONT == 1 && flagFRONTEX == 3)		// Imito imprese nazionali e imprese paese sviluppato
			{											// su frontiera esogena
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
				{										// Calcolo distanza tecnologica con imprese frontiera
					Tdw(ii) = sqrt(((B1w(ii) - B1(i))*(B1w(ii) - B1(i))) + ((A1w(ii) - A1(i))*(A1w(ii) - A1(i))));
					if (Tdw(ii)>0)
						Tdw(ii) = 1 / Tdw(ii);
					else 
						Tdw(ii) = 1 / 0.01;
					Tdtot += Tdw(ii);
				}
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
				{										// Normalizzo e ordino su segmento (0,1)
					Tdw(ii) = Tdw(ii) / Tdtot;
					Tdw(ii) = ( ii == 1 ) ? Tdw(ii) : Tdw(ii) + Tdw(ii - 1);
				}
				rnd = RND;								// Estraggo da uniforme tra 0 e 1
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
														// Scelgo impresa da imitare
					if (rnd <= Tdw(ii) && rnd > ( ( ii == 1 ) ? 0 : Tdw(ii - 1) ) && Patw(ii) == 0)
					{
						B1imm(i) = B1w(ii);
						A1imm(i) = A1w(ii);
						if (ii <= F1max)
							contIMMnaz++;
						else
							contIMMfor++;
					}
			}
			else										// Imito solo imprese local
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{										// Calcolo distanza tecnologica con altre imprese
					Td(ii) = sqrt(((B1(ii) - B1(i))*(B1(ii) - B1(i))) + ((A1(ii) - A1(i))*(A1(ii) - A1(i))));
					if (Td(ii)>0)
						Td(ii) = 1 / Td(ii);
					else 
						Td(ii) = 0;
					Tdtot += Td(ii);
				}
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{										// Normalizzo e ordino su segmento (0,1)
					Td(ii) = Td(ii) / Tdtot;
					Td(ii) = ( ii == 1 ) ? Td(ii) : Td(ii) + Td(ii - 1);
				}
				rnd = RND;								// Estraggo da uniforme tra 0 e 1
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
														// Scelgo impresa da imitare
					if (rnd <= Td(ii) && rnd > ( ( ii == 1 ) ? 0 : Td(ii - 1) ) && Pat(ii) == 0)
					{
						B1imm(i) = B1(ii);
						A1imm(i) = A1(ii);
					}
			}

			if (flagPAT == 2)							// Patent breadth
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{
					if (B1imm(i) >= B1(ii)*(1 - patbre) && B1imm(i) <= B1(ii)*(1 + patbre))
					{
						B1imm(i) = 0.00001;				// Non innovo
						A1imm(i) = 0.00001;
					}
					if (A1imm(i) >= A1(ii)*(1 - patbre) && A1imm(i) <= A1(ii)*(1 + patbre))
					{
						B1imm(i) = 0.00001;
						A1imm(i) = 0.00001;				// Non innovo
					}
				}
				if (flagFRONT == 1 && flagFRONTEX == 3)	// Se c'e frontiera esogena stilizzata
				{										// non si possono copiare neanche quest'ultime
					for (ii = 1; ii <= F1f; ii++)
					{
						if (B1imm(i) >= B1f(ii)*(1 - patbre) && B1imm(i) <= B1f(ii)*(1 + patbre))
						{
							B1imm(i) = 0.00001;			// Non innovo
							A1imm(i) = 0.00001;
						}
						if (A1inn(i) >= A1f(ii)*(1 - patbre) && A1inn(i) <= A1f(ii)*(1 + patbre))
						{
							B1imm(i) = 0.00001;
							A1imm(i) = 0.00001;			// Non innovo
						}
					}
				}
			}

			if (A1imm(i) == 0 || B1imm(i) == 0 || A1(i) == 0 || B1(i) == 0)
				PLOG( "\n ERROR: A1 == 0 o B1 == 0 (t=%d/firm1=%d)!", t, i );
		}

		if ( 1 / ( A1imm(i) * B1imm(i) ) < 1 / ( A1(i) * B1(i) ) )
		{												// Scelgo macchina con minore c
			B1(i) = B1imm(i);							// Aggiorno produttivita macchinario impresa i
			A1(i) = A1imm(i);							// Aggiorno produttivita processo impresa i
			Immtot2++;
			contIMM++;
			if (flagPAT >= 1)							// Se ci sono patent, non posso brevettare
			{											// perche sto copiando
				Pat(i) = 0;
				Patw(i) = 0;
			}
		}

		if ( 1 / ( A1inn(i) * B1inn(i) ) < 1 / ( A1(i) * B1(i) ) )
		{												// Scelgo macchina con minore c				
			B1(i) = B1inn(i);							// Aggiorno produttivita macchinario impresa i
			A1(i) = A1inn(i);							// Aggiorno produttivita processo impresa i
			Inntot2++;
			contINN++;
			if (flagPAT >= 1)							// Se ci sono patent, inizializzo durata
			{
				Pat(i) = patdur + 1;
				Patw(i) = patdur + 1;
			}
		}

		if (t < Tmax)
			A(t + 1, i) = B1(i);						// Aggiorno produttivita matrice macchine

		if (flagPAT >= 1 && Pat(i) >= 1)
		{
			Pat(i)--;									// Riduco durata patent
			Patw(i)--;
		}
	}

	parbertot /= F1(1);									// Parametro medio Bernulli (tienen conto anche imprese con RD=0)
	parbertot1 /= F1(1);
	Inntot1 /= F1(1);									// Percentuale imprese innovano
	Inntot2 /= F1(1);									// Percentuale imprese innovano e scelgono nuova macchina
	Immtot1 /= F1(1);									// Percentuale imprese imitano
	Immtot2 /= F1(1);									// Percentuale imprese imitano macchina migliore

	B1top(1) = 1;										// Calcolo top incumbent
	A1top(1) = 1;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if (B1(i) > B1top(1))
			B1top(1) = B1(i);
		if (A1(i) > A1top(1))
			A1top(1) = A1(i);
		if (B1(i)>B1max)									// Calcolo max produttivita imprese esistenti
			B1max = B1(i);
		if (A1(i)>A1max)
			A1max = A1(i);
	}
	if ( ( B1top(1) == 1 || A1top(1) == 1 ) && t > 2 )
		LOG( "\n B1top or A1top == 1 (t=%d)", t );
		
	// record maximum Bernulli parameter (technical change process)
	if ( parbertot > parbermax )						// innovation parameter
	{
		parbermax = parbertot;
		tbermax = t;
	}
	if ( parbertot1 > parbermax1 )						// imitation parameter
	{
		parbermax1 = parbertot1;
		tbermax1 = t;
	}
}

//--------------------------------------------------------------------------------------

void LEARNINGBYUSING(void)								// calculate learning-by-using skills of firm in sector 2
														// using the model defined in Chiaromonte & Dosi 1993
{
	double Qj;											// production of a machine vintage in t for firm j
	double nA2tot;										// total number of machines of vintage installed

	if ( flagFirmLBU != 1 )								// only execute if required, to save time
		return;

	// First update the private skills of firms in sector 2
	for ( i = 1; i <= F1max; ++i )						// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t; ++tt )					// and all active vintages
			if ( A( tt, i ) > 0 )						// only if vintage was actually produced
			{
				sm2A2l( tt, i ) = sm2A2c( tt, i );		// save previous value
				sm2A2c( tt, i ) = 0;					// reset current vintage average private skills
				nA2tot = 0;								// count the total number of machines in the vintage

				for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
														// look for sector 2 firms
					if ( g[tt - 1][i - 1][j - 1] != 0 )	// that have at least 1 machine of such vintage
					{
						nA2tot += g[tt - 1][i - 1][j - 1];	
														// accumulate number of machines of that vintage
						Qj = Q2(1, j) * g[tt - 1][i - 1][j - 1] / n_mach(j);
														// calculate the produced quantity (approx.) in period
						CQ2A2[tt - 1][i - 1][j - 1] += Qj;	
														// and accumulate the total per vintage and firm

						if ( CQ2A2[tt - 1][i - 1][j - 1] == 0 ) // if no production is accumulated yet
							s2A2[tt - 1][i - 1][j - 1] = s2A2[tt - 1][i - 1][j - 1] + alpha1A2 * alpha2A2 * 
														 ( s2A2[tt - 1][i - 1][j - 1] * 
															( 1 - s2A2[tt - 1][i - 1][j - 1] ) );
						else
							s2A2[tt - 1][i - 1][j - 1] = s2A2[tt - 1][i - 1][j - 1] + alpha1A2 *
														 ( Qj / CQ2A2[tt - 1][i - 1][j - 1] + alpha2A2 ) *
														 ( s2A2[tt - 1][i - 1][j - 1] * 
														   ( 1 - s2A2[tt - 1][i - 1][j - 1] ) );
														// updates the using skills (eq. 8.12)

						if ( s2A2[tt - 1][i - 1][j - 1] < sp2A2( tt, i ) )
														// if private skills are lower than public skills
							s2A2[tt - 1][i - 1][j - 1] = sp2A2( tt, i );
														// then adopt public skills

						sm2A2c( tt, i ) = sm2A2c( tt, i ) + s2A2[tt - 1][i - 1][j - 1] * g[tt - 1][i - 1][j - 1];
														// updates average private skill, weighted
														// by the share in the user base of machine A2
					}

				if ( nA2tot != 0 )
					sm2A2c( tt, i ) /= nA2tot;			// normalize between 0 and 1
				else
					sm2A2c( tt, i ) = 0;				// no machine installed, no private skill
			}

	// Then updates the public skills for each machine vintage
	for ( i = 1; i <= F1max; ++i )						// run over vintages from firms operating or not  
		for ( tt = t0; tt <= t; ++tt )					// and all active vintages
			if ( A( tt, i ) > 0 )						// only if vintage was actually produced
			{
				double sp2A2Last = sp2A2( tt, i );
				sp2A2( tt, i ) = sp2A2Last + beta1A2 * ( sm2A2l( tt, i ) - sp2A2Last );
														// calculate the new public skills (eq. 8.13)

				if ( sp2A2( tt, i ) < sp2A2Last )		// if public skills would be reduced
					sp2A2( tt, i ) = sp2A2Last;			// then preserve existing skills
			}
}

