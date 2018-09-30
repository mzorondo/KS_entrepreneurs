// Define Constant parameters
int Tmax;				// Numero cicli temporali
int F2max;				// Numero massimo imprese industria manufatturiera (sector 2)
int F1max;				// Numero massimo imprese industria machine tools (sector 1)
int F2min, F1min;		// Minimum number of firms in sectors 1 and 2
int B;					// Number of banks

double nu;				// Parametro spesa R&D

double xi;				// Alloca spesa R&D tra innovazione e imitazione (=1 solo innovazione)

double zeta1;			// Produttivita spesa in R&D innovazione (0.3)
double zeta2;			// Produttivita spesa in R&D imitazione (0.3)

double x1inf;			// Limite negativo variazione produttivita macchinari
double x1sup;			// Limite positivo variazione produttivita macchinari

double x2inf;			// Inferior support for the entry draw distribution
double x2sup;			// Superior support for the entry draw distribution

double x5;				// Limite max supporto entry frontiera endogena

double alpha1;			// Parametro kTrig distribuzione Beta innovazione (3)
double beta1;			// Parametro beta distribuzione Beta innovazione (3)

double alpha2;			// Parametro kTrig distribuzione Beta entry (2)
double beta2;			// Parametro beta distribuzione Beta entry (4)

double Fstick;			// Stickness of the number of firms (return to the average)
double omicron;			// Sensitivity of entry to the liquid assets vs. debt ratio

double Phi4;			// Perc. max ricchezza netta imprese entranti settore 1
double Phi3;			// Perc. min ricchezza netta imprese entranti settore 1
double Phi2;			// Perc. capitale max. imprese entranti settore 2
double Phi1;			// Perc. capitale min. imprese entranti settore 2

double Lambda;			// Regola credito massimo
double LambdaMin;		// Credit floor

double mu20;			// Mark-up industria 2 (0.18 - 0.3)
double mu1;				// Mark-up industria 1
double upsilon;			// Parametro variazione mark-up flessibile (0.075)

double gG;				// Growth rate of fixed public expediture
double Gamma;			// Share of unemployed workers covered by government training
double GammaCost;		// Share of average wage cost per worker under training

double gamma;			// Regola numero nuovi clienti contattati da imprese macchin
double chi;				// Replicator dynamics industria consumption good

double omega1;			// Competitivita prezzo manufactoring
double omega2;			// Competitivita domanda non soddisfatta manufactoring

double psi1;			// Salario inflazione
double psi2;			// Salario produttivita
double psi3;			// Salario disoccupazione

double f2min;			// Market share per uscita industria manifatturiera
double f1min;			// Market share per uscita industria macchine
double n1;			// Number of periods (1-10) for evaluating market share in sector 1
double n2;			// Number of periods (1-5) for evaluating market share in sector 2

double w0min;			// Salario sussistenza

double mLim;				// Massima variazione salario

double iota;			// Scorte attese
double u;				// Utilizzo capacita produttiva

double kTrig;			// Trigger investimenti
double kTrigTop;

double m;		// Dimensione macchinario

double delta;			// Crescita offerta lavoro

double eta;

double phi;				// Salario disoccupazione (% of average wage)

double r;				// Central bank interest rate
double rD;				// Interest rate paid on bank deposits
double rRes;			// Central bank interest rate on bank reserves
double rDeb;			// Banks interest rate for debt
double kB;				// Scaling parameter for interest rate on debt

double tr;				// Aliquota imposta

double a;				// Parametro scala

double tauB;			// Minimum bank capital adequacy rate 

double A0;				// Inizializzazione produttivita
double LS0;				// Inizializzazione offerta lavoro iniziale
double NW10;			// Inizializzazione ricchezza netta
double NW20;
double NWb0;			// Bank initial equity
double Deb10ratio;		// Debt-to-equity initial ratio
double Deb20ratio;
double Sav0;			// Initial consumer savings (to pay for firms entry)
double w0;				// Inizializzazione salario
double K0;				// Inizializzazione stock capitale iniziale
int F10, F20;			// initial number of firms in sectors 1 and 2

////////////////////////////////////////////////////////////////////////////////

double d1;				// Aliquota dividendi
double d2;
double dB;				// bank dividends aliquota

double e0;				// weight of potential demand on expectations

double e1;				// Parametro t-1 aspettative miopi
double e2;				// Parametro t-2 aspettative miopi
double e3;				// Parametro t-3 aspettative miopi
double e4;				// Parametro t-4 aspettative miopi

double e5;				// Parametro aspettative accelerative GD

double e6;				// Parametro aspettative first order adaptive

double e7;				// Parametro aspettative estrapolative (0.0000001 - 0.00000001 - 0.00000005
double e8;				// Parametro aspettative estrapolative (0.0000001 - 0.00000001 - 0.00000005

double Crec;			// Unfulfilled past consumption recover limit (as fraction of current consumption)

double short1max;		// max labor shortage that can be imposed on sector 1 (increase shortage in sector 2) (0-1)
double LD1max;			// maximum share of labor market for sector 1 (production workers) (0-1)

double psi6;			// share of firm free cash flow paid as bonus to workers in very profitable firms
