void MACRO(void)									// Calcolo variabili macro

{
	double N2eff = 0;								// Numero imprese effettivo
	
	Deb2tot = 0;
	Deb1tot = 0;
	BadDebTot = 0;
	Am(1) = 0;
	EItot = 0;
	SItot = 0;
	Ireal = 0;
	Imon = 0;
	Cmon = 0;
	PPI(1) = 0;
	Am1 = 0;
	Am2 = 0;
	Am1bis = 0;
	D2tot = 0;
	Netot = 0;
	Nt2tot = 0;
	Nt1tot = 0;
	ageAvg = 0;
	A2logm = 0;
	A1logm = 0;
	Am2sd = 0;
	H1 = 0;
	H2 = 0;
	HI = 0;
	HIn = 0;
	dF1 = 0;
	dF2 = 0;
	IxHI = 0;
	IxHIn = 0;
	S1tot = 0;
	N2lI = 0;
	N2hI = 0;
	N2lEI = 0;
	N2hEI = 0;
	DivB = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		D2tot += D2(1, j);
		Netot += Ne(j);
		Nt2tot += N(2, j);
		Nt1tot += N(1, j);
		Deb2tot += Deb2(1, j);
		EItot += EI(1, j);
		SItot += SI(1, j);
		Am2 += A2e(j)*f2(1, j);
		
		if ( isnormal( age_mach( j ) ) )
			ageAvg += age_mach( j ) / F2(1);		// average machine age
		
		if (LDprod>0)
			Am(1) += L2d(1, j) / LDprod*A2e(j);		// Dividere per LD per conteggiare anche lavoratori R&D
		else 
		{
			LOG( "\n No worker in production (t=%d/firm2=%d)", t, j );
			Am(1) += 0.5 * A2e(j) * f2(1, j);		// "proxy" measure when labor market collapse
		}
			
		dF2 += fabs(f2(1, j) - f2(2, j));			// Calcolo indice variabilita quote mercato
		
		if ( Ke(j) == 0 )
		{
			A2logm += log(A2(j));
			H2 += f2(1, j)*f2(1, j);				// Herfindahl index
			N2eff++;
			
			if (I(1, j) / K(j)<0.02)
				N2lI++;
			if (I(1, j) / K(j)>0.35)
				N2hI++;
			if (EI(1, j) / K(j)<0.02)
				N2lEI++;
			if (EI(1, j) / K(j)>0.35)
				N2hEI++;
		}

		Cmon += p2(1, j)*Q2(1, j);
	}

	A2logm /= N2eff;
	H2 = (H2 - 1 / N2eff) / (1 - 1 / N2eff);	// Riscalo Herfindahl
	N2lI /= N2eff;
	N2hI /= N2eff;
	N2lEI /= N2eff;
	N2hEI /= N2eff;

	EItot /= m;
	SItot /= m;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		if ( Ke(j) == 0 )
			Am2sd += (log(A2(j)) - A2logm)*(log(A2(j)) - A2logm);

	Am2sd = sqrt(Am2sd / N2eff);

	Q1tot = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
		Q1tot += Q1( i );
		
	if ( Q1tot == 0 )
		contQtot1++;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if ( Q1tot >= 1 )
		{
			f1(1, i) = Q1(i) / Q1tot;
			PPI(1) += p1(1, i)*Q1(i) / Q1tot;
			Am1 += A1(i)*Q1(i) / Q1tot;
			Am1bis += B1(i)*Q1(i) / Q1tot;
		}
		else 
		{
			f1(1, i) = f1(2, i);
			PPI(1) = PPI(2);
			Am1 += A1(i) * f1(2, i);
			Am1bis += B1(i) * f1(2, i);
		}
		
		H1 += f1(1, i)*f1(1, i);					// Herfindahl
		dF1 += fabs(f1(1, i) - f1(2, i));			// Indice variabilita quote mercato
		A1logm += log(A1(i));
		Deb1tot += Deb1(1, i);
		Imon += p1(1, i)*Q1(i);
		S1tot += S1(1, i);							// updates total sales
		
		if (LDprod > 0)
			Am(1) += Ld1(1, i) / LDprod*A1(i);		// Dividere per LD per conteggiare anche lavoratori R&D
		else 										// Dividere per LDprod per non conteggiare lavoratori R&D
			Am(1) += 0.5 * A1(i) * f1( 1, i );		// "proxy" measure when labor market collapse
	}
	
	// update bank balance sheet (all deposits are kept as reserves in the CB)
	Depo = NW1tot + NW2tot + SavAcc;
	Loans = Deb1tot + Deb2tot;
	for ( k = 1; k <= B; ++k )
		BadDebTot += BadDeb[ k ];
	
	PiB = - iNet( 1 ) + rRes * Depo - BadDebTot;	// bank profits on period
	
	if ( PiB > 0 )									// if there are profits
	{
		DivTot( 1 ) += DivB = dB * PiB * ( 1 - tr );// pay dividends
		Tax( 1 ) += tr * PiB;						// pay tax on bank profits
		NWb += ( 1 - tr ) * PiB - DivB;				// current equity after net profits
	}
	else
		NWb += PiB;									// current equity after losses
	
	// government rescue bank when equity is below minimum
	if ( GbailB > 0 )
	{
		LOG( "\n Bank bail-out (t=%d): NWb=%.2g  bail-out=%.2g", t, NWb, GbailB );
		// cover negative equity and restore minimum equity + some margin
		Gbail += GbailB;
		NWb += GbailB;
	}

	if ( PPI(1) < 0.01 )
		LOG( "\n PPI < 0.01 (t=%d): PPI=%.4lf", t, PPI(1) );

	if ( F1(1) <= 1 )
		H1 = 1;											// monopoly
	else
		H1 = ( H1 - 1 / F1(1) ) / ( 1 - 1 / F1(1) );	// Riscalo Herfindahl
	
	if ( F1(1) > 0 )
		A1logm /= F1(1);
	
	if (Am(1) <= 0)
		Am(1) = Am(2);

	// National accounts roundup

	Ireal = Q1tot;

	if ( CPI(1) <= 0 )
	{
		PLOG( "\n ERROR: CPI <= 0 (t=%d): CPI=%.3g", t, CPI(1) );
		CPI(1) = 0.01;
	}

	dCPIlim = (CPI(1) - CPI(2)) / CPI(2);
	dCPI(1) = log(CPI(1)) - log(CPI(2));
	
	Creal = C / CPI(1);
	
	GDP(1) = Creal + Ireal + dNtot;
	
	if ( GDP(1) < 0 )
	{
		PLOG( "\n ERROR: GDP < 0 (t=%d): GDP=%.3g", t, GDP(1) );
		GDP(1) = 0;
	}
	
	if ( LD > 0 )
		TFP = GDP(1) / LD;
	else 
		TFP = GDP(1);

	GDP1 = Q1tot + Q2tot;
	GDPnom = Cmon + Imon + dNmtot;

	// government budget includes interest paid on bank reserves & shareholders (consumers) & bank bailouts
	Def = G( 1 ) + rRes * Depo + Gbail - Tax( 1 );
	Deb += Def;
	
	if ( Deb >= GDP( 1 ) )
	{
		if ( ++countDeb % 20 == 0 ) 
			LOG( "\n Public debt > 100%%%% GDP (t=%d): Deb=%.2g (%.0lf%%%%)", t, Deb, 100 * Deb / GDP( 1 ) );
	}
	else
		countDeb = -1;
	
	Pitot = Pi1tot + Pi2tot + PiB;					// Profitti totali
	NWtot = NW1tot + NW2tot + NWb;					// Ricchezza netta totale
	
	U(1) = (LS - LD) / LS;							// Disoccupazione 
	
	if (U(1)<0)
	{
		if ( U(1) < -0.001 )
			LOG( "\n U < 0 (t=%d): U=%.1lf%%%%", t, 100 * U(1) );
		U(1) = 0;
	}
	
	d_U = (U(1) - U(2)) / U(2);
	Ushort = max( U( 1 ) - U( 2 ), 0 );				// proxy for short term unemployment
	
	if ( U(2) < 0.01 )
		U(2) = 0.01;
	
	if ( t > 100 )
		Umean += U(1);
	
	if ( t == 1 )
		LOG( "\n Initial unemployment: %.1lf%%%%", 100 * U(1) );
	
	if ( c2tot > 0 )
		Mu2avg = (CPI(1) - c2tot) / c2tot;			// Mark-up globale
	else 
		PLOG( "\n ERROR: c2tot <= 0 (t=%d)!", t );
	
	GDPonPi2 = Pi2tot / GDP(1);
	GDPonPi1 = Pi1tot / GDP(1);
	GDPonPi = Pitot / GDP(1);
	dNonGDP = dNtot / GDP(1);
	IonK = ( Pi2tot - (Ir2 * PPI(1) ) ) / ( Ir2 * PPI(1) );
	
	if ( GDPnom > 1 )									// Rapporto tra GDP
	{												// nominale e deficit
		DefGDP = Def / GDPnom;						// debito
		DebGDP = Deb / GDPnom;
		GonGDP = Gtot / GDPnom;
	}
	else
	{
		DefGDP = Def;
		DebGDP = Deb;
		GonGDP = Gtot;
	}

	if ( Am(2) > 0 )
		dAm = (Am(1) - Am(2)) / Am(2);
	else 
		PLOG( "\n ERROR: Am <= 0 (t=%d)!", t );

	if ( dCPIlim > CPI(2) * mLim )						// Limito variabilita componenti salario ed evito
		dCPIlim = CPI(2) * mLim;						// divisioni per zero!
	if ( dAm > Am(2) * mLim )
		dAm = Am(2) * mLim;
	if ( d_U > U(2) * mLim )
		d_U = U(2) * mLim;
	if ( dCPIlim < - CPI(2) * mLim )
		dCPIlim = - CPI(2) * mLim;
	if ( dAm < - Am(2) * mLim )
		dAm = - Am(2) * mLim;
	if ( d_U < - U(2) * mLim )
		d_U = - U(2) * mLim;

	dwLim = psi1 * dCPIlim + psi2 * dAm - psi3 * d_U;	// Salario nominale
	
	// if LSD labor market is generating heterogeneous wages, stop here
	if ( flagHeterWage == 0 )
	{
		w(1) = w(2) * ( 1 + dwLim );

		if ( w(1) < w0min - 0.001 )
		{
			PLOG( "\n ERROR: salario inferiore a livello sussistenza (t=%d): w=%.3g", t, w(1) );
			w(1) = w0min;							// Salario sussistenza
		}
	
		// set next period firm level wages (all the same)
		w1 = w(1);
		w2 = w(1);
	}
	
	dw(1) = log( w(1) ) - log( w(2) );
	wReal = w(1) / CPI(1);								// Salario reale
	
	LS *= (1 + delta);								// Offerta lavoro
}
