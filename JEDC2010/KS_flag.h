// Define Flag Parameters

int flagFRONT;					// Flag per frontiera progresso tecnico endogeno
								// =1 frontiera esogena
								// =2 frontiera endogena

int flagFRONTEX;				// Flag per frontiera esogena
								// =0 entry frontiera, innovation local
								// =1 entry local, innovation frontiera
								// =2 entry frontiera, innovation frontiera
								// =3 entry local, innovation imprese-frontiera

int flagPAT;					// Flag per patent (=0 off; =1 on =2 on + breadth)

int flagENTRY;					// Flag per modalita entry
								// =0 random copy in entrambi i settori
								// =1 random copy SOLO settore 2
								// =2 random copy SOLO settore 1
								// =3 mai random copy

int flagdie;					// flag pagamenti imprese macchinari se cliente muore
								// flagdie = 0 imprese macchinari non sono pagate 
								// flagdie = 1 imprese macchinari sempre pagate

int flagdieW;					// flag morte imprese macchinari per motivi finanziari (NW1<0)
								// flagdieW = 0 imprese macchinari muoiono
								// flagdieW = 1 imprese macchinari non muoiono

int flagdieP;					// flag imprese macchinari variabili finanziarie influenzano produzione
								// flagdieP = 0 produzione imprese vincolata risorse finanziarie
								// flagdieP = 1 produzione imprese non vincolata risorse finanziarie

int flagTAX;					// flag per applicazione tasse
								// =1 tasse su profitti e salari
								// =2 tasse solo su profitti

int flagPC;						// Flag per scrapping se c2(t)>p2(t-1): =1 scrapping 

int flagC;						// flag Consumo:
								// =0 work-or-die
								// =1 spesa pubblica (always)
								// =2 sussidio disoccupazione (always)
								// =3 unemployment benefit (always) and public expending (if no public debt)
								// if 4 is added to the above, net interest and bail-out funds are also included in government expenses for full stock-and-flow consistency (SFC):
								// =4 SFC work-or-die
								// =5 SFC spesa pubblica (always)
								// =6 SFC sussidio disoccupazione (always)
								// =7 SFC unemployment benefit (always) and public expending (if no public debt)

int flagCN;						// flag contabilita nazionale:
								// =0 C = Q2+N (unfilled past demand is lost)
								// =1 C >= Q2+N (unfilled past consumption recovered at once)
								// =2 C >= Q2+N (recover past consumption with limit Crec)
								// =3 C >,<,= Q2+N (unfilled past consumption recovered at once less SFC entry/exit costs)
								// =4 C >,<,= Q2+N (recover past consumption less SFC entry/exit costs with limit Crec)

int flagGDP;					// Flag per calcolo GDP: 1 GDP pesa I e C
								//						 0 GDP non pesa I e C	

int flagRD;						// Flag per fondi destinati a R&D
								// =0 nominale, frazione del fatturato
								// =1 reale frazione di fatturato/salario

int flagEXP;					// Flag x aspettative: 0 miopi memoria 1
                                //                     1 miopi memoria t
								//					   2 accelerative GD
								//                     3 1st order adaptive
								//                     4 Estrapolative - Accelerative

int flagEXTRA;					// Flag per marocchini in forza lavoro =1 marocchi

int flagSticky;					// Flag per sticky wages =0 flexible wages =1 sticky wages

int flagTCGEN;					// Flag progresso tecnico Esogeno/Endogeno
								// =1 esogeno
								// =2 endogeno

int flagTC;						// Flag per progresso tecnico ESOGENO: 
								// =1 progr. tecnico stocastico
								// =2 progr. tecnico deterministico

int flagSCRAP;					// Flag for controlling old machines scrapping
								// =0 no scrapping without substitution (new investment)
								// =1 scrap old machines (>eta) if not required for production
								// =2 always scrap old machines (>eta)

double flagMuStick;				// Flag for mark-up return-to-the-average stickness
								// =0 no mark-up return-to-the-average mechanism
								// >0 intensity of the mark-up return-to-the-average stickness

double flagFxStick;				// Flag for number of firms return-to-the-average stickness
								// =0 no return-to-the-average mechanism
								// >0 intensity of the return-to-the-average stickness

int flagFirmLBU;				// learning-by-use is in action for firms in sector 2 
								// =0 no learning
								// =1 learning-by-using at firm level

int flagFeedLaborMkt;			// Control the usage of the heterogeneous labor market
								// =0 heterogeneous labor market does not affect the model
								// =1 heterogeneous labor market data drives the model

int flagHeterWage;				// Flag for worker-level wage heterogeneity
								// =0 homogeneous (same) wage to all workers
								// =1 heterogeneous wages among workers/firms
