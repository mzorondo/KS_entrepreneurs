void BROCHURE(void)				// Calcolo competitivita industria macchinari + invio brochure
{
	ColumnVector ftot(3);			// Somma market share
	ftot = flag = 0;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// Per ogni impresa che produce macchinari, determinano quali
	{																		// potenziali clienti riceveranno la brochure
		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
			nclient(1, i) += Match(j, i);							// Numero clienti
		if (nclient(1, i) <= 0)
			flag = 1;
		//newbroch=int(nclient(1, i) + ROUND(nclient(1, i)*Gamma));		// Numero potenziali clienti
		newbroch = int(ROUND(nclient(1, i)*Gamma));
		if (newbroch == 0)
			newbroch++;
		//if (nclient(1, i) + newbroch >= N2)						// Limite max brochure
		//	newbroch=N2-nclient(1, i);
		if (f1(2, i)>f1max)										// Se f1max < 1 c'e antitrust
			newbroch = 0;
		while (newbroch > 0)
		{
			rni = int(RND * 10000) % N2 + 1;
			Match(rni, i) = 1;
			newbroch--;
		}
	}
	if (flag == 1)
		plog("\n ERRORE: Numero clienti pari a zero!!!");

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// Ogni impresa che produce beni di consumo sceglie
	{																		// fornitore di fiducia
		indforn = int(fornit(j));
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			if (A1(i) > 0)
			{
				if (Match(j, i) == 1 && p1(1, i) / A1(i) < p1(1, indforn) / A1(indforn) ) //Impresa sceglie fornitore con minore p*c
					indforn = i;
			}
			else 
				plog("\n ERRORE: A1(i) = 0!!!");
			
		fornit(j) = indforn;
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
			if (i != indforn)
				Match(j, i) = 0;
	}

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )
	{
		nclient(1, i) = 0;
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )
			if (Match(j, i) == 1)
				nclient(1, i)++;
	}

	nclientmax = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 ) // calcolo numero di clienti massimi che ha impresa beni capitali
		if (nclient(1, i) > nclientmax)
			nclientmax = nclient(1, i);
	
	if ( nclientmax / N2 >= 0.99 )
		contMONOP++;
}
