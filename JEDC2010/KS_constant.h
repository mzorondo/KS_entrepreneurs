// Define Constant parameters
int N1max;				// Numero massimo imprese industria machine tools (sector 1)
int N2max;				// Numero massimo imprese industria manufatturiera (sector 2)
int N1min, N2min;		// Minimum number of firms in sectors 1 and 2
int N1f;				// Numero imprese straniere
int T;					// Numero cicli temporali

double nu;				// Parametro spesa R&D

double xi;				// Alloca spesa R&D tra innovazione e imitazione (=1 solo innovazione)

double o1;				// Produttività spesa in R&D innovazione (0.3)
double o2;				// Produttività spesa in R&D imitazione (0.3)

double uu3;				// Tasso di crescita frontiera esogena produttività macchinari
double uu4;				// Tasso di crescita frontiera esogena produttività processo

double uu5;				// Limite negativo variazione produttività macchinari
double uu6;				// Limite positivo variazione produttività macchinari

double uu7;				// Limite max supporto entry frontiera endogena

double uinf;			// Limite inferiore supporto Uniforme innovazione frontiera esogena
double usup;			// Limite superiore supporto Uniforme innovazione frontiera esogena

double b_a1;			// Parametro alfa distribuzione Beta innovazione (3)
double b_b1;			// Parametro beta distribuzione Beta innovazione (3)

double b_a2;			// Parametro alfa distribuzione Beta entry (2)
double b_b2;			// Parametro beta distribuzione Beta entry (4)

double b_a3;			// Parametro alfa distribuzione Beta innovazione frontiera (3)
double b_b3;			// Parametro beta distribuzione Beta innovazione frontiera (3)

double patdur;			// Parametro durata patent
double patbre;			// Parametro breadth patent

double w1sup;			// Perc. max ricchezza netta imprese entranti settore 1
double w1inf;			// Perc. min ricchezza netta imprese entranti settore 1
double ksup;			// Perc. capitale max. imprese entranti settore 2
double kinf;			// Perc. capitale min. imprese entranti settore 2

double phi1;			// Regola credito massimo
double phi2;			// Regola credito max per investimenti

double mi2;				// Mark-up industria 2 (0.18 - 0.3)
double mi1;				// Mark-up industria 1
double deltami2;		// Parametro variazione mark-up flessibile (0.075)

double Gamma;			// Regola numero nuovi clienti contattati da imprese macchin
double f1max;			// Tetto antitrust settore 1. Se f1max >=1 --> no antitrust
double chi;				// Replicator dynamics industria consumption good

double omega1;			// Competitività prezzo manufactoring
double omega2;			// Competitività domanda non soddisfatta manufactoring

double psi1;			// Salario inflazione
double psi2;			// Salario produttività
double psi3;			// Salario disoccupazione

double ustar;			// Disoccupazione naturale

double exit2;			// Market share per uscita industria manifatturiera
double exit1;			// Market share per uscita industria macchine
double nexit1;			// Number of periods (1-4) for evaluating market share

double w_min;			// Salario sussistenza
double pmin;			// Limite inferiore prezzi imprese 0.01

double mdw;				// Massima variazione salario

double theta;			// Scorte attese
double u;				// Utilizzo capacità produttiva

double alfa;			// Trigger investimenti
double alfasup;

double b;				// Pay-back (3)

double dim_mach;		// Dimensione macchinario

double eta;				// Crescita offerta lavoro

double r;				// Tasso esogeno

double agemax;

double wu;				// Salario disoccupazione
double aliq;			// Aliquota imposta

double a;				// Parametro scala

double A0;				// Inizializzazione produttività
double LS0;				// Inizializzazione offerta lavoro iniziale
double W10;				// Inizializzazione ricchezza netta
double W20;
double w0;				// Inizializzazione salario
double K0;				// Inizializzazione stock capitale iniziale
int N10, N20;			// initial number of firms in sectors 1 and 2

////////////////////////////////////////////////////////////////////////////////

double sticky;			// threshold sticky wages

double d1;				// Aliquota dividendi
double d2;

double gdrift;
double gpar;

double uu;				// Tasso di crescita progresso tecnico esogeno costante
double uu1;				// Supporto uniforme innovazione processo esogena
double uu2;				// Supporto uniforme innovazione prodotto esogena

double beta1;			// Parametro t-1 aspettative miopi
double beta2;			// Parametro t-2 aspettative miopi
double beta3;			// Parametro t-3 aspettative miopi
double beta4;			// Parametro t-4 aspettative miopi

double beta;			// Parametro aspettative accelerative GD

double delta1;			// Parametro aspettative first order adaptive

double delta5;			// Parametro aspettative estrapolative (0.0000001 - 0.00000001 - 0.00000005
double delta6;			// Parametro aspettative estrapolative (0.0000001 - 0.00000001 - 0.00000005

double Crec;			// Unfulfilled past consumption recover limit (as fraction of current consumption)

double short1max;		// max labor shortage that can be imposed on sector 1 (increase shortage in sector 2) (0-1)
double LD1max;			// maximum share of labor market for sector 1 (production workers) (0-1)

double sigmaA2;			// initial using skills for firms [0, 1]
double alpha1A2;		// level of opportunities of learning-by-using for firms
double alpha2A2;		// parameter defining the minimum learning-by-owning level for firms
double beta1A2;			// parameter controlling the appropriability of learning-by-using skills for firms

