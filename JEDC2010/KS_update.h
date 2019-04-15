void UPDATE(void)									// Aggiorno variabili per prossimo turno
{
	// set initial references after t=1 period
	if ( t == 2 ) 
	{
		GDP0 = GDP1( 1 );
		Am0 = Am( 1 );
		LD0 = LD;
		Pi20 = Pi2tot;
		Pi10 = Pi1tot;
	}

	Em2(2) = Em2(1);
	Am(2) = Am(1);
	CPI(2) = CPI(1);
	PPI(2) = PPI(1);
	dCPI(2) = dCPI(1);
	U(2) = U(1);
	w(3) = w(2);
	w(2) = w(1);
	wstar(2) = wstar(1);
	dw(2) = dw(1);
	GDP(3) = GDP(2);
	GDP(2) = GDP(1);
	GDP1(3) = GDP1(2);
	GDP1(2) = GDP1(1);
	G(2) = G(1);
	Tax( 2 ) = Tax( 1 );
	DivTot(2) = DivTot(1);
	iNet( 2 ) = iNet( 1 );
	Ir2 = Ireal;
	B1front(2) = B1front(1);
	A1front(2) = A1front(1);
	B1top(2) = B1top(1);
	A1top(2) = A1top(1);
	F1(2) = F1(1);
	F2(2) = F2(1);
	MC1(2) = MC1(1);
	MC2(2) = MC2(1);
	
	for ( it1 = op1.begin(), i = *it1; it1 != op1.end(); ++it1, i = *it1 )	// operating firms only
	{
		NW1(2, i) = NW1(1, i);
		S1(2, i) = S1(1, i);
		Deb1(2, i) = Deb1(1, i);
		p1(2, i) = p1(1, i);
		RD(2, i) = RD(1, i);
		size1(2, i) = size1(1, i);
		f1(2, i) = f1(1, i);
		Ld1(2, i) = Ld1(1, i);
	}

	for ( it2 = op2.begin(), j = *it2; it2 != op2.end(); ++it2, j = *it2 )	// operating firms only
	{
		// save variables with long memory
		for ( int h = 5; h > 1; --h )
		{
			f2( h, j ) = f2( h - 1, j );
			D2( h, j ) = D2( h - 1, j );
			D2pot( h, j ) = D2pot( h - 1, j );
			De( h, j ) = De( h - 1, j );
			Q2( h, j ) = Q2( h - 1, j );
		}

		E2(2, j) = E2(1, j);
		NW2(2, j) = NW2(1, j);
		c2(2, j) = c2(1, j);
		N(2, j) = N(1, j);
		Nm(2, j) = Nm(1, j);
		I(2, j) = I(1, j);
		EI(2, j) = EI(1, j);
		SI(2, j) = SI(1, j);
		S2(2, j) = S2(1, j);
		Deb2(2, j) = Deb2(1, j);
		p2(2, j) = p2(1, j);
		mu2(2, j) = mu2(1, j);
		size2(2, j) = size2(1, j);
		Ld2(2, j) = Ld2(1, j);

		for ( i = 1; i <= F1max; ++i )					// run over vintages from firms operating or not  
			for ( tt = t0; tt <= t; ++tt )				// Aumento eta macchine
				if ( A( tt, i ) > 0 )					// only if vintage was actually produced
					if (gtemp[tt - 1][i - 1][j - 1] > 0)
						age[tt - 1][i - 1][j - 1]++;
	}
}

//--------------------------------------------------------------------------------------------

void OVERBOOST(void)

{
	t00 = t0;
	flag = 0;
	
	for (tt = t00; tt <= t && flag == 0; tt++)
	{
		for ( i = 1; i <= F1max && flag == 0; ++i )		// run over vintages from firms operating or not  
			if ( A( tt, i ) > 0 )						// only if vintage was actually produced
				for ( it2 = op2.begin(), j = *it2; it2 != op2.end() && flag == 0; ++it2, j = *it2 )	// operating firms only
					if (g[tt - 1][i - 1][j - 1] > 0 || gtemp[tt - 1][i - 1][j - 1] > 0)
						flag = 1;

		if (flag == 0)
			t0++;
	}
}
