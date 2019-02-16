void TECHANGE( void )
{
	TECHANGEND();					 		// Technical change endogenous
}

//--------------------------------------------------------------------------------------------

void TECHANGEND(void) // Cambiamento Tecnico Endogeno
{
	L1rdTot = 0;
	Inn = 0;
	Imm = 0;
	B1inn = 0.00001;									// Inizializzo in modo che se
	A1inn = 0.00001;									// non innovo o imito scelgo
	B1imm = 0.00001;									// macchina corrente
	A1imm = 0.00001;
	Inntot1 = 0;
	InnTot = 0;
	Immtot1 = 0;
	ImiTot = 0;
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
			if (nclient(1, i) < f1min)					// entrate al tempo t (perche c'e time-to-build)
				LOG( "\n nclient < f1min (t=%d/firm1=%d)!", t, i );
		}
		if (w1(i)>0)
			Ld1rd(i) = round( RD(1, i) / w1(i) );		// Domanda lavoratori R&D
		else 
		{
			LOG( "\n w1 == 0 (t=%d/firm1=%d)!", t, i );
			Ld1rd(i) = round( RD(1, i) / w(1) );
		}
		
		L1rdTot += Ld1rd( i );							// Domanda lavoro aggregata R&D
	}
	
	double shortage = 1;								// no shortage scaling
	if ( L1rdTot > LD1max * LS )						// hard limit in sector 1
	{
		shortage = LD1max * LS / L1rdTot;				// shortage factor
		LOG( "\n R&D labor shortage (t=%d): shortage=%.3lf", t, shortage );
	}

	L1rdTot = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{ 	// adjust to labor shortage
		double laborShort = ceil( ( 1 - shortage ) * Ld1rd( i ) );
		Ld1rd( i ) -= laborShort;						// adjust firm R&D labor
		RD( 1, i ) -= laborShort * w1( i ); 			// adjust R&D expense
		
		// R&D reale (utilizza lavoratori)
		double LSgrowth = ( LS - LS0 ) / LS0;			// labor supply historical growth
		double adjustedLdRd = round( Ld1rd(i) / ( 1 + LSgrowth ) );	// normalized R&D labor demand
		RDin(i) = adjustedLdRd * xi;					// use normalized R&D
		RDim(i) = adjustedLdRd * ( 1 - xi );			// to avoid Inn/Imm -> 1

		L1rdTot += Ld1rd( i );							// Domanda lavoro aggregata R&D

		parber = 1 - exp(-zeta1*RDin(i));				// Primo stadio innovazione
		parbertot += parber;							// Parametro Bernulli
		Inn(i) = binomial(parber, 1);					// Estraggo da Binomiale con n=1 e p=parber

		parber = 1 - exp(-zeta2*RDim(i));				// Primo stadio imitazione
		parbertot1 += parber;							// Parametro Bernulli
		Imm(i) = binomial(parber, 1);					// Estraggo da Binomiale con n=1 e p=parber

		if (Inn(i) == 1)								// Impresa innova
		{
			Inntot1++;
			rnd = beta(alpha1, beta1);					// Estraggo da Beta(alpha1,beta1);
			rnd = x1inf + rnd*(x1sup - x1inf);			// Riscalo su supporto (x1inf,x1sup)
			B1inn(i) = B1(i)*(1 + rnd);
			rnd = beta(alpha1, beta1);					// Estraggo da Bet(alpha1,beta1);
			rnd = x1inf + rnd*(x1sup - x1inf);			// Riscalo su supporto (x1inf,x1sup)	
			A1inn(i) = A1(i)*(1 + rnd);

			if (A1inn(i) == 0 || B1inn(i) == 0 || A1(i) == 0 || B1(i) == 0)
				PLOG( "\n ERROR: B1 == 0 (t=%d/firm1=%d)!", t, i );
		}

		if (Imm(i) == 1)								// Impresa imita
		{
			if (Imm(i) == 1 && xi == 1)
				PLOG( "\n ERROR: imitazione non richiesta (t=%d/firm1=%d)!", t, i );
			Immtot1++;
			Tdtot = 0;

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
				if ( rnd <= Td(ii) && rnd > ( ( ii == 1 ) ? 0 : Td(ii - 1) ) )
				{
					B1imm(i) = B1(ii);
					A1imm(i) = A1(ii);
				}

			if ( A1imm(i) == 0 || B1imm(i) == 0 || A1(i) == 0 || B1(i) == 0 )
				PLOG( "\n ERROR: A1 == 0 o B1 == 0 (t=%d/firm1=%d)!", t, i );
		}
		
		if ( 1 / ( A1imm(i) * B1imm(i) ) < 1 / ( A1(i) * B1(i) ) )
		{												// Scelgo macchina con minore c
			B1(i) = B1imm(i);							// Aggiorno produttivita macchinario impresa i
			A1(i) = A1imm(i);							// Aggiorno produttivita processo impresa i
			ImiTot++;
			contIMM++;
		}

		if ( 1 / ( A1inn(i) * B1inn(i) ) < 1 / ( A1(i) * B1(i) ) )
		{												// Scelgo macchina con minore c				
			B1(i) = B1inn(i);							// Aggiorno produttivita macchinario impresa i
			A1(i) = A1inn(i);							// Aggiorno produttivita processo impresa i
			InnTot++;
			contINN++;
		}

		if ( t < Tmax )
		{
			A(t + 1, i) = B1(i);						// Aggiorno produttivita matrice macchine
			
			if ( B1( i ) <= 0 )
				PLOG( "\n ERROR: B1/A <= 0 (t=%d firm1=%d)", t, i );
		}
	}

	parbertot /= F1(1);									// Parametro medio Bernulli (tienen conto anche imprese con RD=0)
	parbertot1 /= F1(1);
	Inntot1 /= F1(1);									// Percentuale imprese innovano
	InnTot /= F1(1);									// Percentuale imprese innovano e scelgono nuova macchina
	Immtot1 /= F1(1);									// Percentuale imprese imitano
	ImiTot /= F1(1);									// Percentuale imprese imitano macchina migliore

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
