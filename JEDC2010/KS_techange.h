void TECHANGEX(void)						// Progresso Tecnico settore macchinari
{

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{
		epss = 100;
		while (epss < -uu2 || epss > uu2)
			epss = gasdev();

		if (flagTC == 2)  // Progresso tecnico deterministico
			epss = uu;

		Anew(i) = A1(i)*(1 + epss);			// Produttivita nuovo macchinario

		if (flagTC == 1 || flagTC == 2)
		{
			if (Anew(i) > A1(i))
			{
				tao(i)++;						// Incremento generazione macchinari
				A1(i) = Anew(i);					// Aggiorno produttivita macchinario impresa i
				//A(tao(i),i)=Anew(i);			// Aggiorno matrice macchine esistenti
				if (flagTC == 2 && t<T)			// Aggiorno matrice macchine esistenti
					A(t + 1, i) = Anew(i);
				else							// NOTA: ci potrebbe essere un errore: A(t+1,i) invece che A(t,i)
					A(t, i) = Anew(i);
			}
			else
			{
				if (t>1)
					A(t, i) = A(t - 1, i);
			}
		}
		else
			if (t>1)
				A(t, i) = A(t - 1, i);

		epss = 100;
		while (epss < -uu1 || epss > uu1)		// Innovazione processo
			epss = gasdev();

		if (flagTC == 2)
			epss = uu;

		if ((flagTC == 1 || flagTC == 2))
			if (A1p(i)*(1 + epss) > A1p(i))// && i==1)
				A1p(i) *= (1 + epss);					// Aggiorno produttivita macchinario impresa i
	}
}

//--------------------------------------------------------------------------------------------

void TECHANGEND(void) // Cambiamento Tecnico Endogeno
{
	if (flagFRONT == 1)
	{
		A1front(1) = A1front(2)*(1 + uu3);
		A1pfront(1) = A1pfront(2)*(1 + uu4);
	}
	
	if (flagFRONT == 1 && flagFRONTEX == 3)		// Espansione frontiera esogena
	{											// formata da imprese stilizzate
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
		{
			A1w(i) = A1(i);
			A1pw(i) = A1p(i);
		}
		for (i = 1; i <= N1f; i++)
		{

			rnd = betadev(b_a3, b_b3);					// Estraggo da Beta(b_a3,b_b3);
			rnd = uinf + rnd*(usup - uinf);						// Riscalo su supporto (uinf,usup)
			if (rnd>0)
			{
				A1f(i) = A1f(i)*(1 + rnd);
				if (flagPAT >= 1)									// Se ci sono patent, inizializzo durata
					Patw(N1 + i) = patdur + 1;
			}
			rnd = betadev(b_a3, b_b3);					// Estraggo da Bet(b_a3,b_b3);
			rnd = uinf + rnd*(usup - uinf);							// Riscalo su supporto (uinf,usup)	
			if (rnd>0)
			{
				A1pf(i) = A1pf(i)*(1 + rnd);
				if (flagPAT >= 1)									// Se ci sono patent, inizializzo durata
					Patw(N1 + i) = patdur + 1;
			}
			A1w(N1 + i) = A1f(i);									// Creo unico vettore con imprese nazionaoi e straniere
			A1pw(N1 + i) = A1pf(i);
			if (flagPAT >= 1 && Pat(N1 + i) >= 1)
				Patw(N1 + i)--;
		}
	}

	LD1rdtot = 0;
	Inn = 0;
	Imm = 0;
	A1inn = 0.00001;								// Inizializzo in modo che se
	A1pinn = 0.00001;								// non innovo o imito scelgo
	A1imm = 0.00001;								// macchina corrente
	A1pimm = 0.00001;
	Inntot1 = 0;
	Inntot2 = 0;
	Immtot1 = 0;
	Immtot2 = 0;
	parbertot = 0;
	parbertot1 = 0;
	A1max = 0;
	A1pmax = 0;
	//A1fmax=0;
	//A1pfmax=0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{
		RD(1, i) = nu*S1(1, i);							// Allocazione risorse R&D				
		if (S1(1, i) == 0)								// Se nel periodo precedente clienti non hanno investito,
		{												// impresa investe in RD come nel periodo precedente
			RD(1, i) = RD(2, i);						// Ci accade anche nel periodo t+1 alle imprese
			if (nclient(1, i) < exit1)					// entrate al tempo t (perche c'e time-to-build)
				plog("\n ERRORE: nclient < min!!!");
		}
		if (w1(i)>0)
			Ld1rd(i) = RD(1, i) / w1(i);				// Domanda lavoratori R&D
		else 
		{
			plog("\n Error: w1=0!!!");
			Ld1rd(i) = 1;
		}
		
		LD1rdtot += Ld1rd( i );							// Domanda lavoro aggregata R&D
	}
	
	double shortage = 1;								// no shortage scaling
	#define RD_LIMIT 0.2
	if ( LD1rdtot > RD_LIMIT * LS )						// hard limit in R&D (20% of total labor supply)
	{
		shortage = RD_LIMIT * LS / LD1rdtot;			// shortage factor
		LOG( "\n R&D labor shortage (t=%d): shortage=%.3lf", t, shortage );
	}

	LD1rdtot = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{
		int laborShort = ( 1 - shortage ) * Ld1rd( i ); // adjust to labor shortage
		Ld1rd( i ) -= laborShort;						// adjust firm R&D labor
		RD( 1, i ) -= laborShort * w1( i ); 			// adjust R&D expense
		
		if (flagRD == 0)											// R&D nominale (utilizza fatturato)
		{
			RDin(i) = RD(1, i)*xi;
			RDim(i) = RD(1, i)*(1 - xi);
			if ( t == 1 )
				LOG( "\n Innovation driven by sales (success rate -> 100%)" );
		}
		else													// R&D reale (utilizza lavoratori)
		{
			double LSgrowth = ( LS - LS0 ) / LS0;				// labor supply historical growth
			int adjustedLdRd = Ld1rd(i) / ( 1 + LSgrowth );		// normalized R&D labor demand
			RDin(i) = adjustedLdRd*xi;							// use normalized R&D
			RDim(i) = adjustedLdRd*(1 - xi);					// to avoid Inn/Imm -> 1
		}

		LD1rdtot += Ld1rd( i );									// Domanda lavoro aggregata R&D

		parber = 1 - exp(-o1*RDin(i));							// Primo stadio innovazione
		parbertot += parber;									// Parametro Bernulli
		Inn(i) = bnldev(parber, 1);						// Estraggo da Binomiale con n=1 e p=parber

		parber = 1 - exp(-o2*RDim(i));							// Primo stadio imitazione
		parbertot1 += parber;									// Parametro Bernulli
		Imm(i) = bnldev(parber, 1);						// Estraggo da Binomiale con n=1 e p=parber

		if (Inn(i) == 1)									// Impresa innova
		{
			Inntot1++;
			if (flagFRONT == 1)								// Frontiera Esogena
			{
				if (flagFRONTEX == 0 || flagFRONTEX == 3)		// Innovation local
				{
					rnd = betadev(b_a1, b_b1);			// Estraggo da Beta(b_a1,b_b1);
					rnd = uu5 + rnd*(uu6 - uu5);					// Riscalo su supporto (uu5,uu6)
					A1inn(i) = A1(i)*(1 + rnd);
					if (A1inn(i) > A1front(1) && flagFRONTEX == 1)
					{
						A1inn(i) = A1front(1);
						contfront++;
					}
					rnd = betadev(b_a1, b_b1);			// Estraggo da Beta(b_a1,b_b1);
					rnd = uu5 + rnd*(uu6 - uu5);					// Riscalo su supporto (uu5,uu6)
					A1pinn(i) = A1p(i)*(1 + rnd);
					if (A1pinn(i) > A1pfront(1) && flagFRONTEX == 1)
					{
						A1pinn(i) = A1pfront(1);
						contfront++;
					}
				}
				if (flagFRONTEX == 1 || flagFRONTEX == 2)		// Innovazione agganciata frontiera
				{
					rnd = betadev(b_a1, b_b1);					// Estraggo da Beta(b_a1,b_b1);
					A1inn(i) = rnd*A1front(1);
					rnd = betadev(b_a1, b_b1);					// Estraggo da Beta(b_a1,b_b1);
					A1pinn(i) = rnd*A1pfront(1);
				}
			}

			if (flagFRONT == 2)								// Frontiera Endogena
			{
				rnd = betadev(b_a1, b_b1);					// Estraggo da Beta(b_a1,b_b1);
				rnd = uu5 + rnd*(uu6 - uu5);						// Riscalo su supporto (uu5,uu6)
				A1inn(i) = A1(i)*(1 + rnd);
				rnd = betadev(b_a1, b_b1);					// Estraggo da Bet(b_a1,b_b1);
				rnd = uu5 + rnd*(uu6 - uu5);							// Riscalo su supporto (uu5,uu6)	
				A1pinn(i) = A1p(i)*(1 + rnd);
			}

			if (flagFRONT == 1 && flagFRONTEX < 3 && A1inn(i) > A1front(1))
			{
				char out[128];
				sprintf(out, "\n ERRORE: oltre la frontiera!!!! A1: %lf  A1front: %lf", A1inn(i), A1front(1));
				plog(out);
				A1inn(i) = A1front(1);
				contfront++;
			}

			if (flagFRONT == 1 && flagFRONTEX < 3 && A1pinn(i) > A1pfront(1))
			{
				char out[128];
				sprintf(out, "\n ERRORE: oltre la frontiera!!!! A1p: %lf  A1pfront: %lf", A1pinn(i), A1pfront(1));
				plog(out);
				A1pinn(i) = A1pfront(1);
				contfront2++;
			}

			if (flagPAT == 2)									// Patent breadth
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{
					if (A1inn(i) >= A1(ii)*(1 - patbre) && A1inn(i) <= A1(ii)*(1 + patbre))
					{
						A1inn(i) = 0.00001;					// Non innovo
						A1pinn(i) = 0.00001;
					}
					if (A1pinn(i) >= A1p(ii)*(1 - patbre) && A1pinn(i) <= A1p(ii)*(1 + patbre))
					{
						A1inn(i) = 0.00001;
						A1pinn(i) = 0.00001;					// Non innovo
					}
				}
				if (flagFRONT == 1 && flagFRONTEX == 3)	// Se c'è frontiera esogena stilizzata
				{									// non si possono copiare neanche quest'ultime
					for (ii = 1; ii <= N1f; ii++)
					{
						if (A1inn(i) >= A1f(ii)*(1 - patbre) && A1inn(i) <= A1f(ii)*(1 + patbre))
						{
							A1inn(i) = 0.00001;					// Non innovo
							A1pinn(i) = 0.00001;
						}
						if (A1pinn(i) >= A1pf(ii)*(1 - patbre) && A1pinn(i) <= A1pf(ii)*(1 + patbre))
						{
							A1inn(i) = 0.00001;
							A1pinn(i) = 0.00001;					// Non innovo
						}
					}
				}
			}
			if (A1pinn(i) == 0 || A1inn(i) == 0 || A1p(i) == 0 || A1(i) == 0)
				plog("\n ERRORE: A1=0!!!");
		}

		if (Imm(i) == 1)									// Impresa imita
		{
			if (Imm(i) == 1 && xi == 1)
				plog("\n ERRORE: imitazione non richiesta!!!");
			Immtot1++;
			Tdtot = 0;
			if (flagFRONT == 1 && flagFRONTEX == 3)			// Imito imprese nazionali e imprese paese sviluppato
			{												// su frontiera esogena
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
				{											// Calcolo distanza tecnologica con imprese frontiera
					Tdw(ii) = sqrt(((A1w(ii) - A1(i))*(A1w(ii) - A1(i))) + ((A1pw(ii) - A1p(i))*(A1pw(ii) - A1p(i))));
					if (Tdw(ii)>0)
						Tdw(ii) = 1 / Tdw(ii);
					else 
						Tdw(ii) = 1 / 0.01;
					Tdtot += Tdw(ii);
				}
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
				{											// Normalizzo e ordino su segmento (0,1)
					Tdw(ii) = Tdw(ii) / Tdtot;
					Tdw(ii) = ( ii == 1 ) ? Tdw(ii) : Tdw(ii) + Tdw(ii - 1);
				}
				rnd = RND;									// Estraggo da uniforme tra 0 e 1
				for ( it3 = op1w.begin(), ii = *it3; it3 != op1w.end(); ++it3, ii = *it3 )
				{											// Scelgo impresa da imitare
					if (rnd <= Tdw(ii) && rnd > ( ( ii == 1 ) ? 0 : Tdw(ii - 1) ) && Patw(ii) == 0)
					{
						A1imm(i) = A1w(ii);
						A1pimm(i) = A1pw(ii);
						if (ii <= N1)
							contIMMnaz++;
						else
							contIMMfor++;
					}
				}
			}
			else												// Imito solo imprese local
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{										// Calcolo distanza tecnologica con altre imprese
					Td(ii) = sqrt(((A1(ii) - A1(i))*(A1(ii) - A1(i))) + ((A1p(ii) - A1p(i))*(A1p(ii) - A1p(i))));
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
						A1imm(i) = A1(ii);
						A1pimm(i) = A1p(ii);
					}
			}

			if (flagPAT == 2)									// Patent breadth
			{
				for ( it3 = op1.begin(), ii = *it3; it3 != op1.end(); ++it3, ii = *it3 )
				{
					if (A1imm(i) >= A1(ii)*(1 - patbre) && A1imm(i) <= A1(ii)*(1 + patbre))
					{
						A1imm(i) = 0.00001;					// Non innovo
						A1pimm(i) = 0.00001;
					}
					if (A1pimm(i) >= A1p(ii)*(1 - patbre) && A1pimm(i) <= A1p(ii)*(1 + patbre))
					{
						A1imm(i) = 0.00001;
						A1pimm(i) = 0.00001;					// Non innovo
					}
				}
				if (flagFRONT == 1 && flagFRONTEX == 3)	// Se c'è frontiera esogena stilizzata
				{									// non si possono copiare neanche quest'ultime
					for (ii = 1; ii <= N1f; ii++)
					{
						if (A1imm(i) >= A1f(ii)*(1 - patbre) && A1imm(i) <= A1f(ii)*(1 + patbre))
						{
							A1imm(i) = 0.00001;					// Non innovo
							A1pimm(i) = 0.00001;
						}
						if (A1pinn(i) >= A1pf(ii)*(1 - patbre) && A1pinn(i) <= A1pf(ii)*(1 + patbre))
						{
							A1imm(i) = 0.00001;
							A1pimm(i) = 0.00001;					// Non innovo
						}
					}
				}
			}

			if (A1pimm(i) == 0 || A1imm(i) == 0 || A1p(i) == 0 || A1(i) == 0)
				plog("\n ERRORE: A1=0!!!");
		}

		if ( 1 / ( A1pimm(i) * A1imm(i) ) < 1 / ( A1p(i) * A1(i) ) )
		{													// Scelgo macchina con minore c
			A1(i) = A1imm(i);									// Aggiorno produttivita macchinario impresa i
			A1p(i) = A1pimm(i);								// Aggiorno produttivita processo impresa i
			Immtot2++;
			contIMM++;
			if (flagPAT >= 1)									// Se ci sono patent, non posso brevettare
			{												// perchè sto copiando
				Pat(i) = 0;
				Patw(i) = 0;
			}
		}

		if ( 1 / ( A1pinn(i) * A1inn(i) ) < 1 / ( A1p(i) * A1(i) ) )
		{													// Scelgo macchina con minore c				
			tao(i)++;										// Incremento generazione macchinari
			A1(i) = A1inn(i);									// Aggiorno produttivita macchinario impresa i
			A1p(i) = A1pinn(i);								// Aggiorno produttivita processo impresa i
			Inntot2++;
			contINN++;
			if (flagPAT >= 1)									// Se ci sono patent, inizializzo durata
			{
				Pat(i) = patdur + 1;
				Patw(i) = patdur + 1;
			}
		}

		if (t < T)
			A(t + 1, i) = A1(i);									// Aggiorno produttività matrice macchine

		if (flagPAT >= 1 && Pat(i) >= 1)
		{
			Pat(i)--;										// Riduco durata patent
			Patw(i)--;
		}

		if (flagPAT>2)
			plog("\n ERRORE: Patent!!!");
	}

	parbertot /= N1;										// Parametro medio Bernulli (tienen conto anche imprese con RD=0)
	parbertot1 /= N1;
	Inntot1 /= N1;											// Percentuale imprese innovano
	Inntot2 /= N1;											// Percentuale imprese innovano e scelgono nuova macchina
	Immtot1 /= N1;											// Percentuale imprese imitano
	Immtot2 /= N1;											// Percentuale imprese imitano macchina migliore

	A1top(1) = 1;											// Calcolo top incumbent
	A1ptop(1) = 1;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{
		if (A1(i) > A1top(1))
			A1top(1) = A1(i);
		if (A1p(i) > A1ptop(1))
			A1ptop(1) = A1p(i);
	}
	if ((A1top(1) == 1 || A1ptop(1) == 1) && t>1)
		LOG( "\n A1top or A1ptop == 1 (t=%d)", t );

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{														// Calcolo max produttivita imprese esistenti
		if (A1(i)>A1max)
			A1max = A1(i);
		if (A1p(i)>A1pmax)
			A1pmax = A1p(i);
	}

	//	A1favg=0;
	//	A1pfavg=0;
	//	if (flagFRONT==1 && flagFRONTEX==3)
	//	{
	//		for (i=1; i<=N1f; i++)
	//		{
	//			if (A1f(i)>A1fmax)
	//				A1fmax=A1f(i);
	//			if (A1pf(i)>A1pfmax)
	//				A1pfmax=A1pf(i);
	//			A1favg+=A1f(i)/N1f;
	//			A1pfavg+=A1pf(i)/N1f;
	//		}
	//		A1fmin=A1fmax;
	//		A1pfmin=A1pfmax;
	//		A1fstd=0;
	//		A1pfstd=0;
	//		for (i=1; i<=N1f; i++)
	//		{
	//			if (A1f(i)<A1fmin)
	//				A1fmin=A1f(i);
	//			if (A1pf(i)<A1pfmin)
	//				A1pfmin=A1pf(i);
	//			A1fstd+=(A1f(i)-A1favg)*(A1f(i)-A1favg)/N1f;
	//			A1pfstd+=(A1pf(i)-A1pfavg)*(A1pf(i)-A1pfavg)/N1f;
	//		}
	//		A1fstd=sqrt(A1fstd);
	//		A1pfstd=sqrt(A1pfstd);
	//	}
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
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
														// for all possible sector 1 firms
		for ( tt = t0; tt <= t; ++tt )					// and all of their active vintages
		{
			sm2A2l( tt, i ) = sm2A2c( tt, i );			// save previous value
			sm2A2c( tt, i ) = 0;						// reset current vintage average private skills
			nA2tot = 0;									// count the total number of machines in the vintage

			for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
														// look for all sector 2 firms
				if ( g[tt - 1][i - 1][j - 1] != 0 )		// that have at least 1 machine of such vintage
				{
					nA2tot += g[tt - 1][i - 1][j - 1];	// accumulate number of machines of that vintage
					Qj = Q2(1, j) * g[tt - 1][i - 1][j - 1] / n_mach(j);
														// calculate the produced quantity (approx.) in period
					CQ2A2[tt - 1][i - 1][j - 1] += Qj;	// and accumulate the total per vintage and firm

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
				sm2A2c( tt, i ) /= nA2tot;				// normalize between 0 and 1
			else
				sm2A2c( tt, i ) = 0;					// no machine installed, no private skill
		}

	// Then updates the public skills for each machine vintage
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
														// form all possible sector 1 firms
		for ( tt = t0; tt <= t; ++tt )					// and all of their active vintages
		{
			double sp2A2Last = sp2A2( tt, i );
			sp2A2( tt, i ) = sp2A2Last + beta1A2 * ( sm2A2l( tt, i ) - sp2A2Last );
														// calculate the new public skills (eq. 8.13)

			if ( sp2A2( tt, i ) < sp2A2Last )			// if public skills would be reduced
				sp2A2( tt, i ) = sp2A2Last;				// then preserve existing skills
		}
}

