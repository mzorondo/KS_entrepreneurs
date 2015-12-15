void PROFIT(void)			// Calcolo domanda di lavoro, profitti e net worth imprese

{
	Pitot1 = 0;
	Wtot1 = 0;
	Pitot2 = 0;
	Wtot2 = 0;
	cpi(1) = 0;
	c2tot = 0;
	flag = 0;
	Qtot2 = 0;
	Stot2 = 0;
	Divtot(1) = 0;
	div1 = 0;
	div2 = 0;
	dNmtot = 0;
	Tax = 0;
	CF = 0;
	tax1 = 0;

	for (i = 1; i <= N1; i++)									// Industria macchinari
	{
		Pi1(i) = S1(1, i) - c1(i)*Q1(i) - RD(2, i) + r*W1(2, i) - r*Deb1(2, i);
		if (Pi1(i) > 0)
		{
			div1(i) = d1*Pi1(i);
			Divtot(1) += div1(i);
			if (W1(1, i) <= 0)
			{
				char out[128];
				sprintf(out, "\n ERRORE: W1 < 0 Prima tasse %lf", W1(1, i));
				plog(out);
			}
			tax1 = aliq*Pi1(i);
			W1(1, i) -= tax1;
			if (W1(1, i) < 0 && flagdieW == 0 && !fast)			// imprese posso morire x motivi finanziari
			{
				plog("\n W1 < tax!!! ");
			}
			if (W1(1, i) < 0 && flagdieW == 1)					// imprese non possono morire x motivi finanziari
			{
				W1(1, i) += tax1;
				tax1 = 0;
			}
			Tax += tax1;											// tasse totali	*/
		}
//		W1(1, i) += r*W1(2, i) - r*Deb1(2, i) - div1(i);		// NOTA: S1 e RD tolti prima!
		W1(1, i) += Pi1(i) - div1(i);							// consider revenue and op costs

		if (W1(1, i) >= 1 && W1(1, i) > W1(2, i) && Deb1(1, i) > 0)
		{
			if (Deb1(1, i) < W1(1, i) - W1(2, i))
			{
				W1(1, i) -= Deb1(1, i);
				Deb1(1, i) = 0;
			}
			else
			{
				Deb1(1, i) = Deb1(1, i) - (W1(1, i) - W1(2, i));
				W1(1, i) = W1(2, i);
			}
		}

		if (flagdieW == 0)  // Se = 0, impresa puo morire per motivi finanziari
		{
			if (W1(1, i) <= 0 && debres1(i) + W1(1, i) >= 0)
			{
				Deb1(1, i) -= W1(1, i) + 1;
				debres1(i) = 0;
				W1(1, i) = 1;
			}
			if (W1(1, i) <= 0 && debres1(i) + W1(1, i) < 0)
			{
				Deb1(1, i) -= W1(1, i);
				debres1(i) = 0;
				W1(1, i) = 0;
			}
			if (W1(1, i) <= 0 && !fast)
				plog("\n Morte x motivi finanziari!!!");
		}
		else		// firm should not die because of financial reason
			if (W1(1, i) <= 0)	// so adjust W1 and Deb1 if needed
			{
				char out[128];
				sprintf(out, "\n W1 < 0 Dopo tasse %lf", W1(1, i));
				if ( !fast )
					plog(out);
				W1(1, i) = 0.1;
				Deb1(1, i) = 0;
			}

		Pitot1 += Pi1(i);								// Profitti industria 1
		Wtot1 += W1(1, i);								// Ricchezza industria 1
		//size1(1,i)=Ld1(1, i);							// Size imprese 1
		size1(1, i) = Q1(i);
	}

	if (flagC == 0)
		G(1) = 0;
	else
	{
		if (flagC == 1)
			G(1) = (1 + 0.005)*G(2);
		else
		{
			if (flagC == 2 && LS>LD)
				G(1) = (LS - LD)*(w(2)*wu);
			else G(1) = 0;
			Gtot += G(1);
		}
	}

	Cons = w(2)*LD + Divtot(2) + G(1);				// base consumption
	
	if (flagCN == 1)
		Cons += Cpast*(1 + r);		// recover all constrained consumption this period
	else
		if ( flagCN == 2 )
		// slow spend of unfulfilled past consumption is necessary to avoid economy overheating
		// so recover up to a limit of current consumption is implemented for flagCN=2
		{
			Cpast += Scons;				// past savings not spent yet
			Cpast *= 1 + r;				// accrue interest on savings
			if ( Cpast < ( Cons * Crec ) )
			{
				Cons += Cpast;			// if under limit, use all savings
				Scons = 0;
			}
			else
			{
				Cons *= 1 + Crec;		// if not, spend the limit and save the rest
				Scons = Cpast - Cons * Crec;
			}
		}

	if (flagTAX == 1)			// Tasse su consumi
	{
		Cons -= aliq*w(2)*LD;	// consumi netti
		Tax += aliq*w(2)*LD;		// tasso consumi
	}

	for (j = 1; j <= N2; j++)								// Industria manifatturiera
	{
		if (Q2(1, j) > K(j))
			plog("\n ERRORE: Produzione > Capitale!");
		cpi(1) += p2(1, j)*f2(1, j);						// Consumer price index

		c2tot += c2e(j)*f2(1, j);							// Costi totali
		if (p2(1, j) <= 0 && Ke(j) == 0)
			plog("\n ERRORE: p2 = 0!");
	}
	if (cpi(1) < 0.01)										// cpi >=1 per non fare
	{
		char out[128];
		sprintf(out, "\n ERRORE: CPI < 0.01!!!  %lf", cpi(1)); // esploredere variabili reali
		plog(out);
	}

	ALLOC();											// Alloco consumi ad imprese

	Ntot = 0;
	dNtot = 0;
	dNmtot = 0;

	for (j = 1; j <= N2; j++)
	{
		if (flagENTRY >= 2 && Ke(j) > 0)
			ueff(j) = 0;
		else
			ueff(j) = Q2(1, j) / K(j);							// % utilizzo capacita produttiva
		Qtot2 += Q2(1, j);
		//size2(1,j)=Ld2(1, j);
		if (D2(1, j) >= Q2(1, j) + N(2, j))
		{
			S2(1, j) = p2(1, j)*(Q2(1, j) + N(2, j));
			size2(1, j) = Q2(1, j) + N(2, j);
		}
		else
		{
			S2(1, j) = p2(1, j)*D2(1, j);
			size2(1, j) = D2(1, j);
		}

		Stot2 += S2(1, j);						// updates total sales

		if (Ke(j) > 0 && size2(1, j)>0)
			plog("\n ERRORE: Ke>0 e Size>0!!!");

//		mol(j) = S2(1, j) - c2e(j)*Q2(1, j);
		mol(j) = S2(1, j) - ( c2(1, j) / s2(j) ) * Q2(1, j);	// use latest costs
		Pi2(j) = mol(j) - r*Deb2(2, j) + r*W2(2, j);
		if (Pi2(j) > 0)
		{
			div2(j) = d2*Pi2(j);
			Divtot(1) += div2(j);
			Tax += aliq*Pi2(j);							// tasse
			CF(j) -= aliq*Pi2(j);
		}

		N(1, j) = Q2(1, j) + N(2, j) - D2(1, j);					// Scorte impresa j
		Nm(1, j) = N(1, j)*p2(1, j);
		if (N(1, j)<0)
		{
			N(1, j) = 0;
			Nm(1, j) = 0;
		}
		Ntot += N(1, j);									// Scorte totali
		dN(j) = N(1, j) - N(2, j);
		dNm(j) = Nm(1, j) - Nm(2, j);
		dNtot += dN(j);
		dNmtot += dNm(j);

//		CF(j) += Pi2(j) + c2e(j)*Q2(1, j) - div2(j);		// consider paid tax
		CF(j) += Pi2(j) + c2e(j)*Qd(j) - div2(j);			// consider paid tax and planned wages

		if (Deb2(1, j) < 0)
			plog("\n ERRORE: debito negativo!");

		if (CF(j) < 0)										// Cash Flow Negativo:
		{
			if (W2(1, j) >= -CF(j))							// Riduco ricchezza
				W2(1, j) += CF(j);
			else
			{
				if (Debmax2(j) - Deb2(1, j) >= -CF(j) - W2(1, j))	// Mi indebito
				{
					Deb2(1, j) -= CF(j) + W2(1, j) + 1;
					W2(1, j) = 1;
				}
				else										// Muoio
					W2(1, j) += CF(j);
			}
		}
		else
		{
			if (Deb2(1, j) == 0)
				W2(1, j) += CF(j);
			else
			{
				if (CF(j) > Deb2(1, j))
				{
					W2(1, j) += CF(j) - Deb2(1, j);
					Deb2(1, j) = 0;
				}
				else
					Deb2(1, j) -= CF(j);
			}
		}

		Pitot2 += Pi2(j);								// Profitti industria 2
		Wtot2 += W2(1, j);								// Ricchezza industria 2

	}
	if (!fast && (Wtot2 < 20000 || Wtot1 < 5000))
		plog("\n Ricchezza netta in esaurimento!");
}

//--------------------------------------------------------------------------------------------

void ALLOC(void)								// Alloca domanda beni di consumo
{
	n = 1;
	ftot = 0;
	if (cpi(1)>0)
		Cres = Cons / cpi(1);
	else
	{
		char out[128];
		sprintf(out, "\n ERRORE: cpi=0!!!     %lf", cpi(1));
		plog(out);
	}
	D2tot = 0;
	Cpast = 0;

	for (j = 1; j <= N2; j++)
	{
		D2(1, j) = 0;
		f_temp2(j) = f2(1, j);
		ftot(1) += f_temp2(j);
		Q2temp(j) = Q2(1, j) + N(2, j);
	}

	while (Cres >= 1 && ftot(1) > 0)			// Cicla finche tutta la domanda non e assegnata
	{											// (Cres=0) o finche tutte le imprese razionano 	
		Cresbis = Cres;							// (se net worth insufficiente, ftot=0)
		for (j = 1; j <= N2; j++)
		{
			if (f_temp2(j) > 0)
			{
				D_temp2(j) = Cres*f_temp2(j);
				if (n == 1)
				{
					D2(1, j) += D_temp2(j);
				}
				if (D_temp2(j) <= Q2temp(j))	// Imprese soddisfano tutta la domanda
				{
					if (n > 1)
						D2(1, j) += D_temp2(j);
					Cresbis -= D_temp2(j);
					Q2temp(j) -= D_temp2(j);
					if (n == 1)
						l2(j) = 1;				// Domanda non soddisfatta assegnata giro while
				}								// l1=1 per via dei logaritmi
				else							// Imprese razionano
				{
					if (n > 1)
						D2(1, j) += Q2temp(j);
					Cresbis -= Q2temp(j);
					f_temp2(j) = 0;			// assegnazione domanda residua
					if (n == 1)
						l2(j) = 1 + D_temp2(j) - Q2temp(j);
					Q2temp(j) = 0;
				}
			}
		}
		ftot(1) = f_temp2.Sum();
		f_temp2 /= ftot(1);
		Cres = Cresbis;
		n++;
	}
	Cpast = Cres;
}
