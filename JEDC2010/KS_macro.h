void MACRO(void)									// Calcolo variabili macro

{
	double N2eff = 0;								// Numero imprese effettivo
	
	Debtot2 = 0;
	Debtot1 = 0;
	BadDebTot = 0;
	Am(1) = 0;
	EItot = 0;
	SItot = 0;
	Ir = 0;
	Imon = 0;
	Cmon = 0;
	ppi(1) = 0;
	Am1 = 0;
	Am2 = 0;
	Am1bis = 0;
	Q2tot = 0;
	D2tot = 0;
	Netot = 0;
	Nt2tot = 0;
	Nt1tot = 0;
	ageavg = 0;
	A2logm = 0;
	A1logm = 0;
	A2sd = 0;
	H1 = 0;
	H2 = 0;
	HI = 0;
	HIn = 0;
	DF1 = 0;
	DF2 = 0;
	IxHI = 0;
	IxHIn = 0;
	Stot1 = 0;
	N2lI = 0;
	N2hI = 0;
	N2lEI = 0;
	N2hEI = 0;
	DivB = 0;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		Q2tot += Q2(1, j);
		D2tot += D2(1, j);
		Netot += Ne(j);
		Nt2tot += N(2, j);
		Nt1tot += N(1, j);
		Debtot2 += Deb2(1, j);
		EItot += EI(1, j);
		SItot += SI(1, j);
		Am2 += A2e(j)*f2(1, j);
		
		if ( isnormal( age_mach( j ) ) )
			ageavg += age_mach( j ) / F2(1);		// average machine age
		
		if (LDprod>0)
			Am(1) += Ld2(1, j) / LDprod*A2e(j);		// Dividere per LD per conteggiare anche lavoratori R&D
		else 
		{
			LOG( "\n No worker in production (t=%d/firm2=%d)", t, j );
			Am(1) += 0.5 * A2e(j) * f2(1, j);		// "proxy" measure when labor market collapse
		}
			
		DF2 += fabs(f2(1, j) - f2(2, j));			// Calcolo indice variabilita quote mercato
		
		if (flagENTRY< 2)
		{
			A2logm += log(A2(j));
			H2 += f2(1, j)*f2(1, j);				// Herfindahl index
		}
		else
			if (Ke(j) == 0)
			{
				A2logm += log(A2(j));
				H2 += f2(1, j)*f2(1, j);			// Herfindahl index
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

	if (flagENTRY<2)
	{
		A2logm /= F2(1);
		H2 = (H2 - 1 / F2(1)) / (1 - 1 / F2(1));	// Riscalo Herfindahl
	}
	else
	{
		A2logm /= N2eff;
		H2 = (H2 - 1 / N2eff) / (1 - 1 / N2eff);	// Riscalo Herfindahl
		N2lI /= N2eff;
		N2hI /= N2eff;
		N2lEI /= N2eff;
		N2hEI /= N2eff;
	}

	EItot /= dim_mach;
	SItot /= dim_mach;

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
		if (flagENTRY < 2)
			A2sd += (log(A2(j)) - A2logm)*(log(A2(j)) - A2logm);
		else
			if (Ke(j) == 0)
				A2sd += (log(A2(j)) - A2logm)*(log(A2(j)) - A2logm);

	if (flagENTRY < 2)
		A2sd = sqrt(A2sd / F2(1));					// Varianza produttivita
	else
		A2sd = sqrt(A2sd / N2eff);

	Qtot1 = 0;
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
		Qtot1 += Q1( i );
		
	if ( Qtot1 == 0 )
		contQtot1++;

	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		if ( Qtot1 >= 1 )
		{
			f1(1, i) = Q1(i) / Qtot1;
			ppi(1) += p1(1, i)*Q1(i) / Qtot1;
			Am1 += A1(i)*Q1(i) / Qtot1;
			Am1bis += B1(i)*Q1(i) / Qtot1;
		}
		else 
		{
			f1(1, i) = f1(2, i);
			ppi(1) = ppi(2);
			Am1 += A1(i) * f1(2, i);
			Am1bis += B1(i) * f1(2, i);
		}
		
		H1 += f1(1, i)*f1(1, i);					// Herfindahl
		DF1 += fabs(f1(1, i) - f1(2, i));			// Indice variabilita quote mercato
		A1logm += log(A1(i));
		Debtot1 += Deb1(1, i);
		Imon += p1(1, i)*Q1(i);
		Stot1 += S1(1, i);							// updates total sales
		
		if (LDprod > 0)
			Am(1) += Ld1(1, i) / LDprod*A1(i);		// Dividere per LD per conteggiare anche lavoratori R&D
		else 										// Dividere per LDprod per non conteggiare lavoratori R&D
			Am(1) += 0.5 * A1(i) * f1( 1, i );		// "proxy" measure when labor market collapse
	}
	
	// update bank balance sheet (all deposits are kept as reserves in the CB)
	Depo = NWtot1 + NWtot2 + SavAcc;
	Loans = Debtot1 + Debtot2;
	for ( k = 1; k <= B; ++k )
		BadDebTot += BadDeb[ k ];
	
	PiB = - iNet( 1 ) + rRes * Depo - BadDebTot;	// bank profits on period
	
	if ( PiB > 0 )									// if there are profits
	{
		Divtot( 1 ) += DivB = dB * PiB * ( 1 - tr );// pay dividends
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
		Gbailout += GbailB;
		NWb += GbailB;
	}

	if ( flagFRONT == 1 && flagFRONTEX == 3 )
	{
		B1avg = 0;
		A1avg = 0;
		B1favg = 0;
		A1favg = 0;
		B1fmax = 0;
		A1fmax = 0;
		
		for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
		{
			B1avg += B1(i) / F1(1);
			A1avg += A1(i) / F1(1);
		}
		
		for (i = 1; i <= F1f; i++)
		{
			if (B1f(i) > B1fmax)
				B1fmax = B1f(i);
			if (A1f(i) > A1fmax)
				A1fmax = A1f(i);
			
			B1favg += B1f(i) / F1f;
			A1favg += A1f(i) / F1f;
		}
		
		B1fmin = B1fmax;
		A1fmin = A1fmax;
		B1fsd = 0;
		A1fsd = 0;
		
		for (i = 1; i <= F1f; i++)
		{
			if (B1f(i) < B1fmin)
				B1fmin = B1f(i);
			if (A1f(i) < A1fmin)
				A1fmin = A1f(i);
			
			B1fsd += (B1f(i) - B1favg)*(B1f(i) - B1favg) / F1f;
			A1fsd += (A1f(i) - A1favg)*(A1f(i) - A1favg) / F1f;
		}
		
		B1fsd = sqrt(B1fsd);
		A1fsd = sqrt(A1fsd);
	}

	if ( ppi(1) < 0.01 )
		LOG( "\n ppi < 0.01 (t=%d): ppi=%.4lf", t, ppi(1) );

	if ( F1(1) <= 1 )
		H1 = 1;											// monopoly
	else
		H1 = ( H1 - 1 / F1(1) ) / ( 1 - 1 / F1(1) );	// Riscalo Herfindahl
	
	if ( F1(1) > 0 )
		A1logm /= F1(1);
	
	if (Am(1) <= 0)
		Am(1) = Am(2);

	// National accounts roundup

	Ir = Qtot1;

	if ( cpi(1) <= 0 )
	{
		PLOG( "\n ERROR: cpi <= 0 (t=%d): cpi=%.3g", t, cpi(1) );
		cpi(1) = 0.01;
	}

	d_cpi = (cpi(1) - cpi(2)) / cpi(2);
	diff_cpi(1) = log(cpi(1)) - log(cpi(2));
	
	Creal = Cons / cpi(1);
	
	GDP(1) = Creal + Ir + dNtot;
	
	if ( GDP(1) < 0 )
	{
		PLOG( "\n ERROR: GDP < 0 (t=%d): GDP=%.3g", t, GDP(1) );
		GDP(1) = 0;
	}
	
	if ( LD > 0 )
		TFP = GDP(1) / LD;
	else 
		TFP = GDP(1);

	GDP1 = Qtot1 + Qtot2;
	GDPm = Cmon + Imon + dNmtot;

	if ( flagGDP == 1 )
	{
		GDP1 = Qtot1 * Imon / GDPm + Qtot2 * ( Cmon + dNmtot ) / GDPm;	// calcolo PIL reale alla GD, dando peso a I
		Creal = Creal * Cmon / GDPm;
		Ir = Ir * Imon / GDPm;
		dNtot = dNtot * dNmtot / GDPm;
		GDP(1) = Creal + Ir + dNtot;
	}

	if ( flagC >= 4 )
		// government budget includes interest paid on bank reserves & shareholders (consumers) & bank bailouts
		Def = G( 1 ) + rRes * Depo + Gbailout - Tax( 1 );
	else
		Def = G( 1 ) - Tax( 1 );
		
	Deb += Def;
	
	if ( Deb >= GDP( 1 ) )
	{
		if ( ++countDeb % 20 == 0 ) 
			LOG( "\n Public debt > 100%%%% GDP (t=%d): Deb=%.2g (%.0lf%%%%)", t, Deb, 100 * Deb / GDP( 1 ) );
	}
	else
		countDeb = -1;
	
	Pitot = Pitot1 + Pitot2 + PiB;					// Profitti totali
	NWtot = NWtot1 + NWtot2 + NWb;					// Ricchezza netta totale
	
	U(1) = (LS - LD) / LS;							// Disoccupazione 
	
	if (U(1)<0)
	{
		if ( U(1) < -0.001 )
			LOG( "\n U < 0 (t=%d): U=%.1lf%%%%", t, 100 * U(1) );
		U(1) = 0;
	}
	
	d_U = (U(1) - U(2)) / U(2);
	Ushort = max( U( 1 ) - U( 2 ), 0 );				// proxy for short term unemployment
	
	if ( U(2) < ustar )
		U(2) = ustar;
	
	if ( t > 100 )
		Umean += U(1);
	
	if ( t == 1 )
		LOG( "\n Initial unemployment: %.1lf%%%%", 100 * U(1) );
	
	if ( c2tot > 0 )
		Mutot = (cpi(1) - c2tot) / c2tot;			// Mark-up globale
	else 
		PLOG( "\n ERROR: c2tot <= 0 (t=%d)!", t );
	
	GDPonPi2 = Pitot2 / GDP(1);
	GDPonPi1 = Pitot1 / GDP(1);
	GDPonPi = Pitot / GDP(1);
	dNonGDP = dNtot / GDP(1);
	IonK = ( Pitot2 - (Ir2 * ppi(1) ) ) / ( Ir2 * ppi(1) );
	
	if ( GDPm > 1 )									// Rapporto tra GDP
	{												// nominale e deficit
		DefonGDP = Def / GDPm;						// debito
		DebonGDP = Deb / GDPm;
		GonGDP = Gtot / GDPm;
	}
	else
	{
		DefonGDP = Def;
		DebonGDP = Deb;
		GonGDP = Gtot;
	}

	if ( Am(2) > 0 )
		d_Am = (Am(1) - Am(2)) / Am(2);
	else 
		PLOG( "\n ERROR: Am <= 0 (t=%d)!", t );

	if ( d_cpi > cpi(2) * mdw )						// Limito variabilita componenti salario ed evito
		d_cpi = cpi(2) * mdw;						// divisioni per zero!
	if ( d_Am > Am(2) * mdw )
		d_Am = Am(2) * mdw;
	if ( d_U > U(2) * mdw )
		d_U = U(2) * mdw;
	if ( d_cpi < - cpi(2) * mdw )
		d_cpi = - cpi(2) * mdw;
	if ( d_Am < - Am(2) * mdw )
		d_Am = - Am(2) * mdw;
	if ( d_U < - U(2) * mdw )
		d_U = - U(2) * mdw;

	dw = psi1 * d_cpi + psi2 * d_Am - psi3 * d_U;	// Salario nominale
	
	// if LSD labor market is generating heterogeneous wages, stop here
	if ( flagFeedLaborMkt == 0 || flagHeterWage == 0 )
	{
		if ( flagSticky == 0 )
			w(1) = w(2) * ( 1 + dw );
		else
		{
			wstar(1) = wstar(2) * ( 1 + dw );
			rnd = RND;
			if ( rnd > sticky )
				w(1) = wstar(1);
			else 
				w(1) = w(2);
		}

		if ( w(1) < w0min - 0.001 )
		{
			PLOG( "\n ERROR: salario inferiore a livello sussistenza (t=%d): w=%.3g", t, w(1) );
			w(1) = w0min;							// Salario sussistenza
		}
	
		// set next period firm level wages (all the same)
		w1 = w(1);
		w2 = w(1);
	}
	
	diff_w(1) = log( w(1) ) - log( w(2) );
	rw = w(1) / cpi(1);								// Salario reale
	
	LS *= (1 + delta);								// Offerta lavoro
}
