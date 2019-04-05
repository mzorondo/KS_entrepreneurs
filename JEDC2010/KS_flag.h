// Define Flag Parameters

int flagTax;					// flag per applicazione tasse
								// =1 tasse su profitti e salari
								// =2 tasse solo su profitti

int flagGovExp;						// flag Consumo:
								// =0 work-or-die
								// =1 spesa pubblica (always)
								// =2 sussidio disoccupazione (always)
								// =3 unemployment benefit (always) and public expending (if no public debt)
								// if 4 is added to the above, net interest and bail-out funds are also included in government expenses for full stock-and-flow consistency (SFC):
								// =4 SFC work-or-die
								// =5 SFC spesa pubblica (always)
								// =6 SFC sussidio disoccupazione (always)
								// =7 SFC unemployment benefit (always) and public expending (if no public debt)

int flagCons;						// flag contabilita nazionale:
								// =0 C = Q2+N (unfilled past demand is lost)
								// =1 C >= Q2+N (unfilled past consumption recovered at once)
								// =2 C >= Q2+N (recover past consumption with limit Crec)
								// =3 C >,<,= Q2+N (unfilled past consumption recovered at once less SFC entry/exit costs)
								// =4 C >,<,= Q2+N (recover past consumption less SFC entry/exit costs with limit Crec)

int flagExpect;					// Flag x aspettative: 0 miopi memoria 1
                                //                     1 miopi memoria t
								//					   2 accelerative GD
								//                     3 1st order adaptive
								//                     4 Estrapolative - Accelerative

int flagAddWorkers;					// Flag per marocchini in forza lavoro =1 marocchi

int flagScrap;					// Flag for controlling old machines scrapping
								// =0 no scrapping without substitution (new investment)
								// =1 scrap old machines (>eta) if not required for production
								// =2 always scrap old machines (>eta)

int flagHeterWage;				// Flag for worker-level wage heterogeneity
								// =0 homogeneous (same) wage to all workers
								// =1 heterogeneous wages among workers/firms
								
int flagMachDeliv;				// Flag to control the labor shortage effect on machine production
								// =0 labor shortage does not affect new machines delivery
								// =1 labor shortage affects machine delivery proportionally
