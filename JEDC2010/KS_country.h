// Include c/c++ Libraries
#include <float.h>
#include <sstream>

// Include Newmat Libraries
#include <newmat.h>
#include <newmatio.h>

// Include K+S special math routines
#include "gasdev.h"		// Generator of a N(0,1) from Numerical Recipes
#include "bnldev.h"		// Generator of a Bin(n,p) from Numerical Recipes
#include "betadev.h"	// Generator of a Beta(alfa,beta)
#include "gammln.h"		// Logarithm of the Gamma function

// Include definitions for K+S classes and macros
#include "KS_class.h"


/******************************************************************************
	KScountry object class
	----------------------
	
	This object "encapsulates" the entire K+S model as C++ object, allowing
	for its integration in any C++ project.
	
 ******************************************************************************/
 
struct KScountry
{
// Define class methods
#include "KS_brochure.h"
#include "KS_compet.h"
#include "KS_entryexit.h"
#include "KS_initialize.h"
#include "KS_invest.h"
#include "KS_mach.h"
#include "KS_macro.h"
#include "KS_prodmach.h"
#include "KS_profit.h"
#include "KS_techange.h"
#include "KS_update.h"

// Define flags & parameters
#include "KS_flag.h"
#include "KS_constant.h"

// Constructor
KScountry( long lsdT, long lsdN2, long lsdN1, long lsdN1f ):
		 T( lsdT ), N2( lsdN2 ), N1( lsdN1 ), N1f( lsdN1f )
{
	// LSD crash management
	void error_hard( const char *logText, const char *boxTitle, const char *boxText = "" );
	
	// allocate dynamic space for arrays (allow for heterogeneous countries)
	g = new double**[T];		// matrice 3D frequenze macchine
	g_pb = new double**[T];		// matrice 3D per frequenze macchine pay_back
	C_pb = new double**[T];		// matrice 3D per costi macchine pay_back
	g_c = new double**[T];		// matrice 3D frequenze macchine per calcolo costo produzione
	gtemp = new double**[T];	// matrice 3D frequenze macchine temporanea
	s2A2 = new double**[T];		// 3D matrix learning-by-using skill of firm j operating each machine vintage
	CQ2A2 = new double**[T];	// 3D matrix cumulative production of firm j on each machine vintage
	age = new int**[T];			// matrice 3D età macchine
	vintProd = new vintageElem *[ T ];// vintages productivity simple table

	Td = new double[N1 + 1];	// vettore distanza tecnologica
	Tdw = new double[N1 + N1f + 1];
	firms2wgtd = new double [ N2 ];// table of market share cumulative weights
	firms2ptr = new object *[ N2 ];// firms map table
	
	if ( g == NULL || g_pb == NULL || C_pb == NULL || g_c == NULL || gtemp == NULL || 
		 s2A2 == NULL || CQ2A2 == NULL || age == NULL || vintProd == NULL || Td == NULL || 
		 Tdw == NULL || firms2wgtd == NULL || firms2ptr == NULL )
	{
		char msg[] = "out of memory allocating KS data structures";
		error_hard( msg, "Out of memory" );
	}

	for(int i = 0; i < T; ++i)
	{
		g[i] = new double*[N1];		
		g_pb[i] = new double*[N1];	
		C_pb[i] = new double*[N1];	
		g_c[i] = new double*[N1];	
		gtemp[i] = new double*[N1];	
		s2A2[i] = new double*[N1];	
		CQ2A2[i] = new double*[N1];	
		age[i] = new int*[N1];		
		vintProd[ i ] = new vintageElem [ N1 ];
		
		if( g[i] == NULL || g_pb[i] == NULL || C_pb[i] == NULL || g_c[i] == NULL || 
			gtemp[i] == NULL || s2A2[i] == NULL || CQ2A2[i] == NULL || age[i] == NULL ||
			vintProd[ i ] == NULL )
		{
			char msg[] = "out of memory allocating KS data structures";
			error_hard( msg, "Out of memory" );
		}

		for(int j = 0; j < N1; ++j)
		{
			g[i][j] = new double[N2];		
			g_pb[i][j] = new double[N2];	
			C_pb[i][j] = new double[N2];	
			g_c[i][j] = new double[N2];	
			gtemp[i][j] = new double[N2];	
			s2A2[i][j] = new double[N2];	
			CQ2A2[i][j] = new double[N2];	
			age[i][j] = new int[N2];		

			if( g[i][j] == NULL || g_pb[i][j] == NULL || C_pb[i][j] == NULL || g_c[i][j] == NULL || 
				gtemp[i][j] == NULL || s2A2[i][j] == NULL || CQ2A2[i][j] == NULL || age[i][j] == NULL )
			{
				char msg[] = "out of memory allocating KS data structures";
				error_hard( msg, "Out of memory" );
			}
		}
	}
}

// Destructor
~KScountry(void)
{
	// de-allocate dynamic space for arrays
	for(int i = 0; i < T; ++i)
	{
		for(int j = 0; j < N1; ++j)
		{
			delete [] g[i][j]; 
			delete [] g_pb[i][j]; 
			delete [] C_pb[i][j]; 
			delete [] g_c[i][j]; 
			delete [] gtemp[i][j]; 
			delete [] s2A2[i][j]; 
			delete [] CQ2A2[i][j]; 
			delete [] age[i][j];
		}
					  
		delete [] g[i]; 
		delete [] g_pb[i]; 
		delete [] C_pb[i]; 
		delete [] g_c[i]; 
		delete [] gtemp[i]; 
		delete [] s2A2[i]; 
		delete [] CQ2A2[i]; 
		delete [] age[i];
		delete [] vintProd[ i ];
	}
	
	delete [] g; 
	delete [] g_pb; 
	delete [] C_pb; 
	delete [] g_c; 
	delete [] gtemp; 
	delete [] s2A2; 
	delete [] CQ2A2; 
	delete [] age; 
	delete [] vintProd;
	delete [] Td; 
	delete [] Tdw;
	delete [] firms2wgtd;
	delete [] firms2ptr;
}

// Define country level variables

vintageElem **vintProd;			// global table of vintage
								// productivities and skills
								
// Labor market country-wide data structures
object **firms2ptr;				// pointers to firms in sec. 2
double *firms2wgtd;				// m. share cumulative weights
set firms2wo;					// list of wage offers
set firms1workers;				// pool of sector 1 workers
set firms1candidates;			// queue sector 1 job candidates

// Imprese settore machine tools

Matrix W1{2,(int)N1};			// Ricchezza netta
Matrix S1{2,(int)N1};			// Sales
Matrix Deb1{2,(int)N1};			// Fatturato
Matrix p1{2,(int)N1};			// Prezzo
Matrix RD{2,(int)N1};			// Spesa R&D
Matrix size1{2,(int)N1};		// Size imprese
Matrix f1{2,(int)N1};			// Quota di mercato imprese 
Matrix Ld1{2,(int)N1};			// Domanda di lavoro effective (after shortage adjustment)
Matrix nclient{10,(int)N1};		// Numero clienti (up to last ten periods)

RowVector Q1{(int)N1};			// Produzione (after labor shortage & financial constraint)
RowVector Qd1{(int)N1};			// Produzione desiderata (after financial constraint)
RowVector D1{(int)N1};			// Domanda
RowVector tao{(int)N1};			// Generazione macchinario
RowVector A1{(int)N1};			// Produttività macchinario prodotto
RowVector Anew{(int)N1};		// Produttività nuovo macchinario
RowVector A1inn{(int)N1};		// Produttività macchinario innovazione
RowVector A1pinn{(int)N1};		// Produttività processo innovazione 
RowVector A1imm{(int)N1};		// Produttività macchinario innovazione
RowVector A1pimm{(int)N1};		// Produttività processo innovazione
RowVector Pi1{(int)N1};			// Profitti
RowVector Ld1d{(int)N1};		// Domanda di lavoro desired (before shortage adjustment)
RowVector Ld1rd{(int)N1};		// Domanda lavoro R&D
RowVector fires1{(int)N1};		// number of fired workers in period
RowVector hires1{(int)N1};		// number of hired workers in period
RowVector w1{(int)N1};			// average wage paid in previous period
RowVector ee1{(int)N1};			// Vettore per entrata imprese
RowVector ind_ee1{(int)N1};		// Vettore indici per entrata imprese
RowVector Debmax1{(int)N1};		// Debito massimo
RowVector debres1{(int)N1};		// Linea di credito residua
RowVector div1{(int)N1};		// Dividendi
RowVector die{(int)N1};
RowVector c1{(int)N1};			// Costi produzione
RowVector A1p{(int)N1};			// Produttività
RowVector RDin{(int)N1};		// Spesa R&D innovazione
RowVector RDim{(int)N1};		// Spesa R&D imitazione
RowVector Inn{(int)N1};			// Vettore flag =1 se impresa innova
RowVector Imm{(int)N1};			// Vettore flag =1 se impresa imita
RowVector Pat{(int)N1};			// Vettore anni durata residua patent
RowVector flagA1{(int)N1};		// Vettore di flag per file persistenza produttivita
RowVector A1f{(int)N1};			// Vettore produttività imprese straniere
RowVector A1pf{(int)N1};		// Vettore tecnologia imprse straniere
RowVector A1w{(int)N1+(int)N1f};// Vettore tecnologia mondiale (frontiera esogena)
RowVector A1pw{(int)N1+(int)N1f};// Vettore tecnologia mondiale (frontiera esogena)
RowVector Patw{(int)N1+(int)N1f};// Vettore durata residua Patent con imprese mondiali

// Imprese settore manifatturiero

Matrix D2{5,(int)N2};			// Domanda (N2 = numero imprese, 5 = memoria tempo)
Matrix D2pot{5,(int)N2};		// Potential demand effecyively faced by firms
Matrix De{3,(int)N2};			// Domanda attesa
Matrix f2{3,(int)N2};			// Market share
Matrix E2{2,(int)N2};			// Competitivita
Matrix c2{2,(int)N2};			// Costo unitario di produzione
Matrix Q2{2,(int)N2};			// Produzione (after labor shortage & financial constraint)
Matrix N{2,(int)N2};			// Scorte
Matrix Nm{2,(int)N2};
Matrix W2{2,(int)N2};			// Ricchezza netta
Matrix size2{2,(int)N2};		// Size imprese
Matrix I{2,(int)N2};			// Investimento totale impresa
Matrix EI{2,(int)N2};			// Investimento espansione effettivo
Matrix SI{2,(int)N2};			// Investimento sostituzione
Matrix S2{2,(int)N2};			// Fatturato
Matrix Deb2{2,(int)N2};			// Stock debito
Matrix p2{2,(int)N2};			// Prezzo
Matrix mu2{2,(int)N2};			// Vettore mark-up
Matrix Ld2{2,(int)N2};			// Domanda di lavoro effective (after shortage adjustment)

ColumnVector Em2{2};			// Competitivita media settore manifatturiero

RowVector EId{(int)N2};			// Investimento espansione desiderato
RowVector SId{(int)N2};			// Investimento sostituzione desiderato
RowVector A2{(int)N2};			// Produttivita media
RowVector A2e{(int)N2};			// Produttivita effettiva
RowVector A2p{(int)N2};			// Potential productivity considering labor skills
RowVector s2{(int)N2};			// Average labor skills
RowVector c2e{(int)N2};			// Costo di produzione effettivo
RowVector Ld2d{(int)N2};		// Domanda di lavoro desired (before shortage adjustment)
RowVector fires2{(int)N2};		// number of fired workers in period
RowVector hires2{(int)N2};		// number of hired workers in period
RowVector w2{(int)N2};			// average wage paid in previous period
RowVector l2{(int)N2};			// Domanda non soddisfatta
RowVector n_mach{(int)N2};		// Numero macchine impresa j
RowVector age_mach{(int)N2};	// Weighted average age of macchine impresa j
RowVector Qd{(int)N2};			// Produzione desiderata (before financial constraint)
RowVector Qd2{(int)N2};			// Produzione desiderata (after financial constraint)
RowVector K{(int)N2};			// Capitale
RowVector Kd{(int)N2};			// Capitale desiderato
RowVector Ktrig{(int)N2};		// Capitale trigger
RowVector Ktop{(int)N2};		// Capitale max
RowVector Ke{(int)N2};			// Capitale imprese entranti
RowVector Pi2{(int)N2};			// Profitti
RowVector ueff{(int)N2};		// Percentuale utilizzo capacità produttiva
RowVector ee2{(int)N2};			// Vettore per entrata imprese
RowVector ind_ee2{(int)N2};		// Vettore indici per entrata imprese
RowVector dN{(int)N2};			// Variazione scorte
RowVector dNm{(int)N2};
RowVector Debmax2{(int)N2};		// Debito massimo
RowVector debres2{(int)N2};		// Linea dicredito residua
RowVector fornit{(int)N2};		// Indice fornitore macchine
RowVector Cmach{(int)N2};		// Costo macchine
RowVector Ne{(int)N2};			// Scorte attese
RowVector mol{(int)N2};			// Margine operativo lordo
RowVector CF{(int)N2};			// Cash Flow
RowVector div2{(int)N2};
RowVector flagA2{(int)N2};		// Vettore flag per file produttività
RowVector Kexp{(int)N2};		// Vettore flag per aspettative con entry a K variabile settore 2

// Variabili Generali

double ***g;					// matrice 3D frequenze macchine
double ***g_pb;					// matrice 3D per frequenze macchine pay_back
double ***C_pb;					// matrice 3D per costi macchine pay_back
double ***g_c;					// matrice 3D frequenze macchine per calcolo costo produzione
double ***gtemp;				// matrice 3D frequenze macchine temporanea
double ***s2A2;					// 3D matrix learning-by-using skill of firm j operating each machine vintage
double ***CQ2A2;				// 3D matrix cumulative production of firm j on each machine vintage
int ***age;						// matrice 3D età macchine
double *Td;						// vettore distanza tecnologica
double *Tdw;

Matrix A{(int)T,(int)N1};		// Matrice che contiene produttivita macchine esistenti
Matrix Match{(int)N2,(int)N1};	// Matrice matching tra fornitori/client
Matrix mat2d{(int)T,(int)N1};
Matrix sp2A2{(int)T,(int)N1};	// Matrix of public skill level operating each machine vintage
Matrix sm2A2c{(int)T,(int)N1};	// Matrix of weighted average skill of firms operating each machine vintage (current)
Matrix sm2A2l{(int)T,(int)N1};	// Matrix of weighted average skill of firms operating each machine vintage (last)

ColumnVector Am{2};				// Produttività media
ColumnVector cpi{2};			// Indice prezzi al consumo
ColumnVector ppi{2};			// Indice prezzi produzione 
ColumnVector U{2};				// Tasso di disoccupazione
ColumnVector w{3};				// Salario
ColumnVector G{2};				// Componente domanda esogena
ColumnVector diff_w{2};			// Diff. prima salario
ColumnVector diff_cpi{2};		// Diff. cpi
ColumnVector GDP{3};			// GDP
ColumnVector Divtot{2};			// Dividendi totali
ColumnVector A1front{2};		// Produttività macchinari frontiera esogena
ColumnVector A1pfront{2};		// Produttività processo frontiera esogena
ColumnVector A1top{2};			// Produttività macchinari frontiera endogena
ColumnVector A1ptop{2};			// Produttività processo frontiera endogena
ColumnVector wstar{2};			// optimal nominal wage

double Cons;					// Consumi
double Cpast;					// unfilled consumption from previous period
double Scons;					// accumulated consumers savings (unfulfilled consumption)
double cEntry;					// entry investments in current period
double cExit;					// exit losses (on debt) in current period
double Imon;					// Investimenti monetari
double EItot;					// Investimenti d'espansione totali reali
double SItot;					// Investimenti sostituzione totali reali
double Y;						// GDP
double LS;						// Offerta totale lavoro	
double LD;						// Domanda totale lavoro
double LDprod;						// Domanda totale lavoro - R&D
double Pitot1;					// Profitti totali industria 1
double Pitot2;					// Profitti totali industria 2
double Pitot;					// Profitti totali economia
double Wtot1;					// Net worth totale industria 1
double Wtot2;					// Net worth totale industria 2
double Wtot;					// Net worth totale 
double Stot1;					// Total sales sector 1
double Stot2;					// Total sales sector 2
double maxtao;					// Massima generazione raggiunta
double scrapmax;				// Numero massimo macchine scrappate
double payback;					// Risultato payback
double cmax;					// Costo massimo per payback
double N1r;						// Numero imprese industria 1 in tipo real
double N2r;						// Numero imprese industria 2 in tipo real
double epss;					// Random number from Normal distribution
double NW;						// Net Worth per razionamento
double LD1tot;					// Domanda lavoro aggregata industria machine tool (effective)
double LD2tot;					// Domanda di lavoro aggregata industria manifatturiera (effective)
double LD1rdtot;				// Domanda di lavoro aggregata R&D
double LD1dtot;					// Domanda lavoro aggregata industria machine tool (desired)
double LD2dtot;					// Domanda di lavoro aggregata industria manifatturiera (desired)
double hires1tot;				// total hires in sector 1 (effective)
double hires2tot;				// total hires in sector 2 (effective)
double fires1tot;				// total fires in sector 1 (effective)
double fires2tot;				// total fires in sector 2 (effective)
double Lentry1;					// labor entry rate in sector 1
double Lentry2;					// labor entry rate in sector 2
double Lexit1;					// labor exit rate in sector 1
double Lexit2;					// labor exit rate in sector 2
double Lvacan1;					// labor vacancy rate in sector 1
double Lvacan2;					// labor vacancy rate in sector 2
double Ntot;					// Scorte totali
double LSe;
double d_cpi;
double d_Am;
double d_U;
double Qtot1;
double Qtot2;
double W1m;
double W2m;
double Creal;
double Ir;
double Ir2;
double dNtot;
double dw;
double Y0;
double GDP1;
double Am0;
double TFP;
double Debtot1;
double Debtot2;
double nmachprod;
double nmp_temp;
double Amax;
double prestmax;
double A1m;
double Itot;
double D1tot;
double npayback;
double mintao;
double Q2tot;
double D2tot;
double machtemp;
double Am1;
double Am2;
double p1m;
double c1m;
double S1m;
double age0;
double Netot;
double Nt1tot;
double Nt2tot;
double D20;
double agetop;
double ageavg;
double dNmtot;
double Cmon;
double GDPm;
double A_mi;
double A1_mi;
double A_sd;

double LD0; // Variabili in più rispetto a inv_GD
double Pi20;
double avg_Pi2;
double Pi10;
double avg_Pi1;
double GDPonPi;
double GDPonPi1;
double GDPonPi2;
double dNonGDP;
double IonK;
double dNtot2;
double rw;
double nclientmax;
double contQI;
double contalfasup;
double contQtot1;
double contINN;
double contIMM;
double contfront;
double contfront2;
double contA1entry;
double contA1front;
double contFE;
double contcpi1;
double contppi1;
double contIMMnaz;
double contIMMfor;
double Gtot;
double GonGDP;
double Tax;
double Deb;
double Def;
double DebonGDP;
double DefonGDP;
double c2tot;
double Mutot;
double rnd;
double parbertot;
double parbertot1;
double Inntot1;
double Inntot2;
double Immtot1;
double Immtot2;
double parbermax;
double parbermax1;
double tbermax;
double tbermax1;
double ninv;
double A1max;
double A1pmax;
double Km;
double f2exit;
double n2exit;
double f2max;
double Tdtot;
double tax1;
double p1prova;
double DebonGDPm1;
double DebonGDPm2;
double contSI;
double Umean;
double contMONOP;
double H1;
double H2; 
double DF1;
double DF2;
double HI;
double HIn;
double IxHI;
double IxHIn;
double N2lI;
double N2hI;
double N2lEI;
double N2hEI;
double contmach;
double A1fmax;
double A1pfmax;
double A1fmin;
double A1pfmin;
double A1favg;
double A1pfavg;
double A1fstd;
double A1pfstd;
double Am1bis;
double A1avg;
double A1pavg;
double tenure;					// average worker tenure
double Ushort;					// short term unemployment rate
double wSD;						// log wages standard deviation

float parber;					// Parametro Bernulli

int i;							// Indici per cicli
int j;							
int t;
int ii;
int jj;
int iii;						
int jjj;							
int ttt;
int tt;
int num;						// numero per salvare file
int jmax;						// indici per massimi
int tmax;
int imax;
int ind_i;
int ind_tt;
int indforn;
int flag;						// flag
int rni;						// Random number
int t0;
int t00;
int nwm1;
int nwm2;
int cont;
int newbroch;					// Numero di nuovi clienti da contattare
int step;
int stepbis;
int nextmax1;
int nextmax2;
int next1;						// Numero uscite industria 1
int next2;						// Numero uscite industria 2
};

//-------------------------------------------------------------------------------------------

// read helpers for Newmat objects in GDB
double __attribute__ (( noinline )) mat( Matrix const &m, int i, int j )	
{
	asm( "" );					// prevent inlining
	return m( i, j );
}

double __attribute__ (( noinline )) vec( RowVector const &m, int i )	
{
	asm( "" );					// prevent inlining
	return m( i );
}
