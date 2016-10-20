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
	contA1entry = 0;
	contA1front = 0;
	contFE = 0;
	DebonGDPm1 = 0;
	DebonGDPm2 = 0;
	contSI = 0;
	contMONOP = 0;
	contcpi1 = 0;
	contppi1 = 0;
	contIMMnaz = 0;
	contIMMfor = 0;

	if (alfa > alfasup)
		plog("\n ERRORE: alfa > alfasup!");

	GDP = GDP1 = 0;						// initialize LSD bridge variables
	Creal = Ir = 0;						// update whenever bidge changes
	Tax = Def = DefonGDP = DebonGDP = 0;
	LD = LD1tot = LD1rdtot = LD2tot = LD1dtot = LD2dtot = 0;
	fires1tot = fires2tot = hires1tot = hires2tot = 0;
	Lentry2 = Lexit2 = Lvacan2 = 0;
	rw = 0;
	Am1 = Am2 = 0;
	d_cpi = d_Am = d_U = dw = A_sd = A_mi = 0;
	EItot = SItot = 0;
	Pitot1 = Pitot2 = Wtot1 = Wtot2 = 0;
	Debtot1 = Debtot2 = 0;
	Ntot = dNtot = 0;
	Qtot1 = Qtot2 = Stot1 = Stot2 = 0;
	agetop = ageavg = 0;
	H1 = H2 = DF1 = DF2 = 0;
	N2lI = N2hI = N2lEI = N2hEI = 0;
	Mutot = mi2;
	U(1) = 0;
	ind_ee1 = 0;
	ind_ee2 = 0;
	Pi1 = 0;
	Pi2 = 0;
	Qd = 0;
	Qd1 = 0;
	Qd2 = 0;
	
	Ir2 = 1;
	w = w0;								// Inizializzo salario
	w1 = w0;
	w2 = w0;
	wstar = w0;
	Am(2) = A0;							// Inizializzo produttivita media
	A1 = A0;								// Inizializzo produttivita imprese macchinari
	A1p = A0;
	A2 = A0;
	nclient = 0;						// initialize orders history

	cpi(2) = (1 + mi2)*w0 / A0;				// Inizializzo cpi
	ppi(2) = (1 + mi1)*w0 / A0;
	A = A0;								// Inizializzo produttivita macchinari
	c2 = w0 / A0;
	c1 = w0 / (A0*a);
	p2 = (1 + mi2)*w0 / A0;
	p1 = (1 + mi1)*w0 / (A0*a);
	s2 = 1;								// initial average firm skills
	Scons = 0;							// accumulated consumers savings (unfulfilled consumption)

	Em2 = 1;								// delle 2 industrie
	l2 = 1;								// Uguali ad 1 per via del logaritmo
	W1 = W10;
	W2 = W20;
	K = K0;								// Inizializzo capitale impresa
	LS = LS0;
	N1 = N10;							// initial number of firms
	N2 = N20;
	U(2) = 1;
	E2 = 1;
	f1 = 1.0 / N10;
	f2 = 1.0 / N20;
	ueff = 0;
	next1 = 0;
	next2 = 0;
	t0 = 1;

	if (flagC == 1)
		G = 0.005*LS0;
	else G = 0;

	Deb1 = 0;
	Deb2 = 0;
	nextmax1 = 0;
	nextmax2 = 0;
	diff_w = 0;
	diff_cpi = 0;
	i = 0;
	EI = 0;
	SI = dim_mach;						// Scrappo una macchina per turno
	I = dim_mach;

	if (flagTC == 2 && flagTCGEN == 1)		// Con progresso tecnico deterministico inizializzo
	{									// per scrappare tutte macchine ogni turno
		Am = 1 / 1.005;
		SI = K0;
		I = K0;
		A1 = A0*(1 + uu);
	}

	Q1 = 0;
	mat2d = 0;
	Q2 = 0;
	Divtot = 0;
	die = 0;
	Cpast = 0;
	mu2 = mi2;
	Netot = 0;
	flagA2 = 0;
	flagA1 = 0;
	Gtot = 0;
	GonGDP = 0;
	parbermax = 0;
	parbermax1 = 0;
	Ke = 0;
	Kexp = 0;
	f2max = 0;
	Td = 0;
	Tdw = 0;
	Pat = 0;
	Patw = 0;
	Umean = 0;
	size1 = 0;
	size2 = 0;
	//if (aliq>0)
	//	Deb=-w0*LS0*wu*0.9567;
	//else
	Deb = 0;
	Ld1 = 0;
	Ld1d = 0;
	Ld2 = 0;
	Ld2d = 0;
	tenure = 1;								// average worker tenure
	wSD = 0;								// log wages standard deviation

	step = N20 / N10;						// Inizializzo matrice matching macchine
	cont = 0;
	cmax = 0;
	Match = 0;
	fornit = 0;

	for (i = 1; i <= N10; i++)				// assign suppliers to sector 2 firms
	{
		cont += step;
		for (j = 0; j < step; j++)
		{
			Match(cont - j, i) = 1;
			fornit(cont - j) = i;
		}
		
		op1.push_back( i );					// insert operating firms in sector 1 in flag list
		op1w.push_back( i );				// and also in the sector 1 worldwide list
	}
	
	for ( ; i <= N10 + N1f; ++i )			// complete the worldwide list with
		op1w.push_back( i );				// the foreign sector 1 firms

	for (tt = 1; tt <= T; tt++)				// initialize productivity & firm-level skills tables
		for (i = 1; i <= N1max; i++)
		{
			for (j = 1; j <= N2max; j++)
			{
				g[tt - 1][i - 1][j - 1] = 0;
				gtemp[tt - 1][i - 1][j - 1] = 0;
				g_c[tt - 1][i - 1][j - 1] = 0;
				age[tt - 1][i - 1][j - 1] = 0;
				CQ2A2[tt - 1][i - 1][j - 1] = 0;		// initialize learning-by-using counters
				s2A2[tt - 1][i - 1][j - 1] = sigmaA2; 	// and initial skills
			}
			sm2A2c( tt, i ) = sigmaA2;					// initial average skills
			sm2A2l( tt, i ) = sigmaA2;
			sp2A2( tt, i ) = sigmaA2;					// initial public skills
		}

	n_mach = 0;
	
	for (i = 1, j = 1; j <= N20; j++)					// Inizializzo matrice 3d frequenze macchine
	{
		n_mach(j) = round( K(j) / dim_mach );
		age0 = agemax + 1;
		Amax = agemax + 1;
		if (n_mach(j) <= 0)
			plog("\n ERRORE Inizializzazione!!!");
		while (n_mach(j) > 0)
		{
			i++;	// Solo le macchine di prima generazione (tt=1)		 
			if (i > N10)
				i = 1;
			if (fornit(j) != i)
			{
				g[0][i - 1][j - 1]++;	// hanno frequenza diversa da zero.	
				gtemp[0][i - 1][j - 1]++;
				g_c[0][i - 1][j - 1]++;
				age[0][i - 1][j - 1] = age0;
				age0--;
				if (age0 < 1)
					age0 = agemax + 1;
				n_mach(j)--;
				if (flagTCGEN == 1 && flagTC == 2)
					age[0][i - 1][j - 1] = 1;  // Con progresso tecnico det, evitiamo scrapping x eta

			}
		}
		
		op2.push_back( j );					// insert operating firms in sector 2 in flag list
	}

	// Inizializzazione D2(t-1) sotto hp steady state uguale x tutte le imprese
	if (flagC == 2)
	{
		if (flagTCGEN == 1)
			D20 = (w(2) / (A1p(i)*a)*(I(2, 1) / dim_mach)*N20*(1 - wu - aliq) + wu*w(2)*LS) / (p2(1, 1) - ((1 - wu - aliq)*w(2) / A2(1)));
		if (flagTCGEN == 2 && flagTAX == 1)
			D20 = ((w(2) / (A1p(i)*a) + nu*p1(1, 1))*I(2, 1) / dim_mach*N20*(1 - wu - aliq) + wu*w(2)*LS) / (p2(1, 1) - ((1 - wu - aliq)*w(2) / A2(1)));
		if (flagTCGEN == 2 && flagTAX == 2)
			D20 = ((w(2) / (A1p(i)*a) + nu*p1(1, 1))*I(2, 1) / dim_mach*N20*(1 - wu) + wu*w(2)*LS) / (p2(1, 1) - ((1 - wu)*w(2) / A2(1)));
	}
	else D20 = (w(2) / (A1p(i)*a)*(I(2, 1) / dim_mach)*N20) / (p2(1, 1) - w(2) / A2(1));

	D2 = D20 / N20;
	D2pot = D20 / N20;
	De = D20 / N20;								// Aspettative adattive miopi

	Ne = theta * D20 / N20;
	N = theta * D20 / N20;
	Nm = ( theta * D20 / N20 ) * p2(1, 1);
	S1 = ( ( ( I(2, 1) / dim_mach ) * N20) / N10 ) * p1(1, 1);
	S2 = D20 / N20 * p2(1, 1);
	mol = 0;
	dNtot2 = 0;
	
	cEntry =  N10 * W10 + N20 * ( W20 + K0 / dim_mach * p1( 1, 1 ) + Nm( 1, 1 ) ); // entry investment
	cExit = 0;

	if (flagTCGEN == 2)						// Se progresso tecnico endogeno e inizio turno, devo lanciare innovazione
	{
		A1top = A0;							// Inizializzo frontiera endogena
		A1ptop = A0;
		A1front = A0;							// Inizializzo frontiera esogena
		A1pfront = A0;
		A1f = A0;
		A1pf = A0;
		RD = nu*S1(2, 1);						// Inizializzo R&D.	
		t = 0;
		TECHANGEND();						// procedura fuori dal ciclo temporale
		S1 = ( ( ( I(2, 1) / dim_mach ) * N20 ) / N10 ) * p1(1, 1);
		A1top(2) = A1top(1);
		A1ptop(2) = A1ptop(1);
		A1front(2) = A1front(1);
		A1pfront(2) = A1pfront(1);
	}
	else {
		RD = 0;								// Azzero R&D e domanda lavoro
		Ld1rd = 0;
		LD1rdtot = 0;
	}

	tao = 1;									// Generazione macchinari
}
