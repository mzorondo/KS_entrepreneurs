void BROCHURE(void)				// Calcolo competitivita industria macchinari + invio brochure
{
	ftot = 0;
	flag = 0;
	nclient = 0;

	for (j = 1; j <= N2; j++)							// Se impresa che produce beni di consumo non ha 
	{												// il fornitore, perche e morto nel turno precedente
		// ne ottiene uno in maniera random
		if (fornit(j) < 1 || fornit(j) > N1)
		{
			fornit(j) = int(RND * 10000) % N1 + 1;
			Match(j, fornit(j)) = 1;
		}
	}

	for (i = 1; i <= N1; i++)		// Per ogni impresa che produce macchinari, determinano quali
	{							// potenziali clienti riceveranno la brochure
		for (j = 1; j <= N2; j++)
			nclient(i) += Match(j, i);								// Numero clienti
		if (nclient(i) <= 0)
			flag = 1;
		//newbroch=int(nclient(i) + ROUND(nclient(i)*Gamma));		// Numero potenziali clienti
		newbroch = int(ROUND(nclient(i)*Gamma));
		if (newbroch == 0)
			newbroch++;
		//if (nclient(i) + newbroch >= N2)						// Limite max brochure
		//	newbroch=N2-nclient(i);
		if (f1(2, i)>f1max)										// Se f1max < 1 c'è antitrust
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

	for (j = 1; j <= N2; j++)				// Ogni impresa che produce beni di consumo sceglie
	{									// fornitore di fiducia
		indforn = int(fornit(j));
		for (i = 1; i <= N1; i++)
		{
			if (A1(i) > 0)
			{
				//if (Match(j,i)==1 && A1(i)/p1(1,i) > A1(indforn)/p1(1,indforn)) // Impresa sceglie fornitore con max A/p
				if (Match(j, i) == 1 && p1(1, i)*(w1(i) / A1(i))*b < p1(1, indforn)*(w1(i) / A1(indforn))*b) //Impresa sceglie fornitore con minore p*c*b 
					indforn = i;
			}
			else 
				plog("\n ERRORE: A1(i) = 0!!!");
		}
		fornit(j) = indforn;
		for (i = 1; i <= N1; i++)
		{
			if (i != indforn)
				Match(j, i) = 0;
		}
	}

	nclient = 0;
	for (i = 1; i <= N1; i++)
	{
		for (j = 1; j <= N2; j++)
		{
			if (Match(j, i) == 1)
				nclient(i)++;
		}
	}

	for (j = 1; j <= N2; j++)
	{
		if (dt(j) != Deb2(1, j))
			plog("\n ERRORE: Debito cambiato BROCH!!!");
	}

	nclientmax = 0;
	for (i = 1; i <= N1; i++) // calcolo numero di clienti massimi che ha impresa beni capitali
	{
		if (nclient(i) > nclientmax)
			nclientmax = nclient(i);
	}
	if (nclientmax / N2r >= 0.99)
	{
		contMONOP++;
	}
}
