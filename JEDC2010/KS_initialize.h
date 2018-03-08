void INITIALIZE(void)
{
	srand(::seed);						// use LSD global seed value

	// reset legacy K+S internal counters (not used in LSD)
	contQI = 0;
	contalfasup = 0;
	contQtot1 = 0;
	contINN = 0;
	contIMM = 0;
	contfront = 0;
	contfront2 = 0;
	contBentry = 0;
	contFE = 0;
	DebonGDPm1 = 0;
	DebonGDPm2 = 0;
	contSI = 0;
	contMONOP = 0;
	contcpi1 = 0;
	contppi1 = 0;
	contIMMnaz = 0;
	contIMMfor = 0;

	GDP = GDPm = 0;						// initialize LSD bridge variables
	Creal = Ir = 0;						// update whenever bridge changes
	iNet = Sav = 0;
	Gtot = GonGDP = Gbailout = 0;
	Tax = Def = Deb = DefonGDP = DebonGDP = countDeb = 0;
	d_cpi = d_Am = d_U = dw = A2sd = A2logm = 0;

	LD = LD1tot = LD1rdtot = LD2tot = LD1dtot = LD2dtot = 0;
	B2tot = 0;
	fires1tot = fires2tot = hires1tot = hires2tot = 0;
	Lentry2 = Lexit2 = Lvacan2 = 0;
	EItot = SItot = 0;
	Pitot1 = Pitot2 = NWtot1 = NWtot2 = 0;
	Debtot1 = Debtot2 = 0;
	Ntot = dNtot = 0;
	Qtot1 = Qtot2 = Stot1 = Stot2 = 0;
	nent1 = nent2 = next1 = next2 = 0;
	nextmax1 = nextmax2 = 0;
	agetop = ageavg = 0;
	H1 = H2 = DF1 = DF2 = 0;
	N2lI = N2hI = N2lEI = N2hEI = 0;
	Divtot = Netot = 0;
	parbermax = parbermax1 = 0;
	Umean = 0;
	ueff = 0;

	SavAcc = Sav0;						// initial savings (to pay for initial firm launch costs)

	Mutot = mu20;
	Em2 = 1;
	tenure = 1;							// average worker tenure
	
	w = w0;								// Inizializzo salario
	w1 = w0;
	w2 = w0;
	wstar = w0;
	rw = 0;
	diff_w = 0;
	wSD = 0;							// log wages standard deviation

	cpi = cpi0 = ( 1 + mu20 ) * w0 / A0;// Inizializzo cpi
	ppi = ppi0 = ( 1 + mu1 ) * w0 / ( A0 * a );
	diff_cpi = 0;

	MC1 = log( F10 * NW10 + 1 );		// initial market conditions indexes
	MC2 = log( F20 * NW20 + 1 );

	Am = Am1 = Am2 = A0;				// Inizializzo produttivita media
	LS = LSe = LS0;
	F1 = F10;							// initial number of firms
	F2 = F20;
	Ir2 = 1;
	U = 1;
	t0 = 1;

	if ( flagC == 1 || flagC == 5 )
		G = 0.005 * LS0;
	else 
		G = 0;

	if (flagTC == 2 && flagTCGEN == 1)	// Con progresso tecnico deterministico inizializzo
		Am = 1 / 1.005;					// per scrappare tutte macchine ogni turno

	// Initialize matrices and vectors
	
	A = 0;
	B1 = 0;
	A1 = 0;
	A2 = 0;
	K = 0;
	Ke = 0;
	Kexp = 0;
	NW1 = 0;
	NW2 = 0;
	Deb1 = 0;
	Deb2 = 0;
	SI = 0;
	EI = 0;
	I = 0;
	Ld1 = 0;
	Ld1d = 0;
	Ld1rd = 0;
	Ld2 = 0;
	Ld2d = 0;
	Pi1 = 0;
	Pi2 = 0;
	Qd = 0;
	Qd1 = 0;
	Qd2 = 0;
	Q1 = 0;
	Q2 = 0;
	E2 = 1;
	D2 = 0;
	D2pot = 0;
	De = 0;								// Aspettative adattive miopi
	Ne = 0;
	N = 0;
	Nm = 0;
	S1 = 0;
	S2 = 0;
	Td = 0;
	Tdw = 0;
	Pat = 0;
	Patw = 0;
	mu2 = 0;
	mol = 0;
	c1 = 0;
	c2 = 0;
	p1 = 0;
	p2 = 0;
	f1 = 0;
	f2 = 0;
	mat2d = 0;
	die = 0;
	ind_ee1 = 0;
	ind_ee2 = 0;
	ind_op1 = 0;
	ind_op2 = 0;
	size1 = 0;
	size2 = 0;
	nclient = 0;						// initialize orders history
	s2 = 1;								// initial average firm skills
	l2 = 1;								// Uguali ad 1 per via del logaritmo
	W1 = 0;
	W2 = 0;

	cont = 0;							// Inizializzo matrice matching macchine
	cmax = 0;
	Match = 0;
	fornit = 0;

	Loans = Depo = 0;
	
	for ( i = 1; i <= F10; ++i )		// assign suppliers to sector 2 firms
	{
		op1.push_back( i );				// insert operating firms in sector 1 in flag list
		op1w.push_back( i );			// and also in the sector 1 worldwide list
		ind_op1( i ) = 1;				// flag firm as operating 
		A( 1, i ) = A0;					// Inizializzo produttivita macchinari
		A1( i ) = A0;
		c1( i ) = w0 / ( A0 * a );
		rnd = Phi3 + RND * ( Phi4 - Phi3 );	// Estraggo da U(Phi3,Phi4)
		NW1.Column( i ) = rnd * NW10;
		Deb1.Column( i ) = NW1( 1, i ) * Deb10ratio;// borrow uncovered capital
		Loans += NW1( 1, i ) * Deb10ratio;
		Depo += NW1( 1, i );
		p1.Column( i ) = ( 1 + mu1 ) * w0 / ( A0 * a );
		f1.Column( i ) = 1.0 / F10;

		if ( flagTC == 2 && flagTCGEN == 1 )// Con progresso tecnico deterministico inizializzo
		{									// per scrappare tutte macchine ogni turno
			B1( i ) = A0 * ( 1 + x0 );
			S1.Column( i ) = ( ( ( K0 / dim_mach ) * F20 ) / F10 ) * p1(1, 1);
		}
		else
		{
			B1( i ) = A0;					// Inizializzo produttivita imprese macchinari
			S1.Column( i ) = ( F20 / F10 ) * p1(1, 1);
		}
		
		cont += F20 / F10;
		for ( j = 0; j < F20 / F10; ++j )
		{
			Match(cont - j, i) = 1;
			fornit(cont - j) = i;
		}
	}
	
	for ( ; i <= F10 + F1f; ++i )		// complete the worldwide list with
		op1w.push_back( i );			// the foreign sector 1 firms

	for ( tt = 1; tt <= Tmax; ++tt )	// initialize productivity & firm-level skills tables
		for ( i = 1; i <= F1max; ++i )	// run over technologies from firms operating or not  
		{
			for ( j = 1; j <= F2max; ++j )
			{
				g[tt - 1][i - 1][j - 1] = 0;
				gtemp[tt - 1][i - 1][j - 1] = 0;
				g_c[tt - 1][i - 1][j - 1] = 0;
				age[tt - 1][i - 1][j - 1] = 0;
				CQ2A2[tt - 1][i - 1][j - 1] = 0;		// initialize learning-by-using counters
				s2A2[tt - 1][i - 1][j - 1] = sigmaA2; 	// and initial skills
			}
			sm2A2c( tt, i ) = sigmaA2;	// initial average skills
			sm2A2l( tt, i ) = sigmaA2;
			sp2A2( tt, i ) = sigmaA2;	// initial public skills
		}

	n_mach = 0;
	
	for ( i = 1, j = 1; j <= F20; ++j )	// Inizializzo matrice 3d frequenze macchine
	{
		op2.push_back( j );				// insert operating firms in sector 2 in flag list
		ind_op2( j ) = 1;				// flag firm as operating 
		A2( j ) = A0;
		// Inizializzo capitale impresa around average
		rnd = Phi1 + RND * ( Phi2 - Phi1 );	// Estraggo da U(Kinf,Ksup)
		K( j ) = floor( max( rnd * K0 / dim_mach, 1 ) ) * dim_mach;
		NW2.Column( j ) = max( u * K( j ) * ( 1 + iota ) * w0 / A0, rnd * NW20 );
		Depo += NW2( 1, j );
		mu2.Column( j ) = mu20;
		c2.Column( j ) = w0 / A0;
		p2.Column( j ) = ( 1 + mu20 ) * w0 / A0;
		f2.Column( j ) = 1.0 / F20;		
		
		if (flagTC == 2 && flagTCGEN == 1)	// Con progresso tecnico deterministico inizializzo
		{									// per scrappare tutte macchine ogni turno
			SI.Column( j ) = K( j );
			I.Column( j ) = K( j );
		}
		else
		{
			SI.Column( j ) = dim_mach;	// Scrappo una macchina per turno
			I.Column( j ) = dim_mach;
		}
		
		n_mach(j) = round( K(j) / dim_mach );
		age0 = eta + 1;
		Amax = eta + 1;

		while (n_mach(j) > 0)
		{
			i++;						// Solo le macchine di prima generazione (tt=1)		 
			if (i > F10)
				i = 1;
			if (fornit(j) != i)
			{
				g[0][i - 1][j - 1]++;	// hanno frequenza diversa da zero.	
				gtemp[0][i - 1][j - 1]++;
				g_c[0][i - 1][j - 1]++;
				age[0][i - 1][j - 1] = age0;
				age0--;
				if (age0 < 1)
					age0 = eta + 1;
				n_mach(j)--;
				if (flagTCGEN == 1 && flagTC == 2)
					age[0][i - 1][j - 1] = 1;  // Con progresso tecnico det, evitiamo scrapping x eta
			}
		}
	}

	// Inizializzazione D2(t-1) sotto full employment steady state uguale x tutte le imprese
	rnd = Phi1 + 0.5 * ( Phi2 - Phi1 );
	if ( flagTAX == 1 )
		D20 = ( 1 - tr ) * LS0 * w0 / cpi0 + d2 * F20 * mu20 * rnd * K0 + d1 * F10 * mu1 * F20 * rnd * K0 / dim_mach;
	else
		D20 = LS0 * w0 / cpi0 + d2 * F20 * mu20 * rnd * K0 + d1 * F10 * mu1 * F20 * rnd * K0 / dim_mach;

	double totInv = 0;
	
	for ( j = 1; j <= F20; ++j )		// initialize the remaining operating firms values
	{
		D2.Column( j ) = D20 / F20;
		D2pot.Column( j ) = D20 / F20;
		De.Column( j ) = D20 / F20;		// Aspettative adattive miopi
		N.Column( j ) = iota * D20 / F20;
		Nm.Column( j ) =  cpi0 * iota * D20 / F20;
		S2.Column( j ) = cpi0 * D20 / F20;
		totInv = NW2( 1, j ) + ppi0 * K( j ) / dim_mach + Nm( 1, 1 );
		Deb2.Column( j ) = totInv * Deb20ratio;	// borrow uncovered capital
		Loans += totInv * Deb20ratio;
	}
	
	// financial sector
	rDeb = rRes = r;					// interest rate structure to be defined later
	BadDebTot = 0;
	NWb = NWb0 + tauB * Loans;
	
	// initial national equity investment (in bank and firms)
	cEntry =  NWb + F10 * NW10 * ( 1 - Deb10ratio ) + F20 * totInv * ( 1 - Deb20ratio );
	cExit = 0;
	
	// check if existing savings can afford firms' initial costs
	if ( cEntry > Sav0 )
		LOG( "\n Initial savings less than firms' initial equity: Sav0=%.0lf cEntry=%.0lf", Sav0, cEntry );

	if (flagTCGEN == 2)					// Se progresso tecnico endogeno e inizio turno, devo lanciare innovazione
	{
		B1top = A0;						// Inizializzo frontiera endogena
		A1top = A0;
		B1front = A0;					// Inizializzo frontiera esogena
		A1front = A0;
		B1f = A0;
		A1f = A0;
		
		for ( i = 1; i <= F10; ++i )	// Inizializzo R&D.
			RD.Column( i ) = nu * S1( 2, 1 );	
			
		t = 0;
		TECHANGEND();					// procedura fuori dal ciclo temporale
		
		for ( i = 1; i <= F10; ++i )
			S1.Column( i ) = ppi( 1 ) * ( ( I( 2, 1 ) / dim_mach ) * F20 ) / F10;
		
		B1top(2) = B1top(1);
		A1top(2) = A1top(1);
		B1front(2) = B1front(1);
		A1front(2) = A1front(1);
	}
	else 
		RD = 0;							// Azzero R&D
}
