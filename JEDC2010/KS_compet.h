void COMPET2(void)				// Calcolo competitivita e market share industria manifatturiera 

{
	ColumnVector ftot(3);							// Somma market share
	double N2eff = 0;								// Numero imprese effettivo
	double p2m = 0, l2m = 0;						// Medie
	
	Em2(1) = 0;

	if (flagENTRY < 2)								// Random Copy
	{
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{											// appena entrate
			p2m += p2(1, j);
			l2m += l2(j);
		}
		
		p2m /= F2(1);
		l2m /= F2(1);
	}
	else											// Chi entra compra beni capitali
	{
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
			if (Ke(j) == 0)							// Calcolo media escludendo imprese 
			{										// appena entrate
				p2m += p2(1, j);
				l2m += l2(j);
				N2eff++;
			}
			
		if (N2eff>0)
		{
			p2m /= N2eff;
			l2m /= N2eff;
		}
		else 
			PLOG( "\n ERRORE: N2eff == 0 (t=%d)!", t );
	}

	ftot = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		E2(1, j) = -omega1*p2(1, j) / p2m - omega2*l2(j) / l2m;
		ftot(1) += f2(1, j);
		ftot(2) += f2(2, j);
		ftot(3) += f2(3, j);
	}

	if (ftot(1)>0)
		for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		{											// Riscalo competitivita tenendo conto imprese morte
			f2(1, j) /= ftot(1);
			f2(2, j) /= ftot(2);
			f2(3, j) /= ftot(3);
			Em2(1) += E2(1, j)*f2(2, j);
		}
	else
	{
		PLOG( "\n ERRORE: f2 == 0 per tutte le imprese (t=%d)!", t );
		Em2(1) = Em2(2);
	}

	ftot = 0;
	if (Em2(1) == 0)
		PLOG( "\n ERRORE: Em2 == 0 (t=%d)!", t );

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		if (flagENTRY >= 2 && Ke(j)>0)				// Imprese appena entrate non producono
		{											// e hanno market share nulla
			f2(1, j) = 0;
			f2(2, j) = 0;
			f2(3, j) = 0;
		}
		else
		{
			f2(1, j) = f2(2, j)*(1 - chi*(E2(1, j) - Em2(1)) / Em2(1));	// aggiorno market share
			if (f2(1, j) < exit2)
			{
				f2(1, j) = 0;
				f2(2, j) = 0;
				f2(3, j) = 0;
			}
		}
		ftot(1) += f2(1, j);
		ftot(2) += f2(2, j);
		ftot(3) += f2(3, j);
	}

	if (ftot(1) == 0 || ftot(2) == 0 || ftot(3) == 0)
		PLOG( "\n ERRORE: ftot == 0 (t=%d)!", t );
	
	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		f2(1, j) /= ftot(1);
		f2(2, j) /= ftot(2);
		f2(3, j) /= ftot(3);
	}
}
