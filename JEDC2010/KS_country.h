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
KScountry( int lsdT, int lsdN2, int lsdN1, int lsdN1f ):
		 T( lsdT ), N2max( lsdN2 ), N1max( lsdN1 ), N1f( lsdN1f )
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

	firms2wgtd = new double [ N2max ];// table of market share cumulative weights
	firms2ptr = new object *[ N2max ];// firms map table
	
	if ( g == NULL || g_pb == NULL || C_pb == NULL || g_c == NULL || gtemp == NULL || 
		 s2A2 == NULL || CQ2A2 == NULL || age == NULL || vintProd == NULL || 
		 firms2wgtd == NULL || firms2ptr == NULL )
	{
		char msg[] = "out of memory allocating KS data structures";
		error_hard( msg, "Out of memory" );
	}

	for(int i = 0; i < T; ++i)
	{
		g[i] = new double*[N1max];		
		g_pb[i] = new double*[N1max];	
		C_pb[i] = new double*[N1max];	
		g_c[i] = new double*[N1max];	
		gtemp[i] = new double*[N1max];	
		s2A2[i] = new double*[N1max];	
		CQ2A2[i] = new double*[N1max];	
		age[i] = new int*[N1max];		
		vintProd[ i ] = new vintageElem [ N1max ];
		
		if( g[i] == NULL || g_pb[i] == NULL || C_pb[i] == NULL || g_c[i] == NULL || 
			gtemp[i] == NULL || s2A2[i] == NULL || CQ2A2[i] == NULL || age[i] == NULL ||
			vintProd[ i ] == NULL )
		{
			char msg[] = "out of memory allocating KS data structures";
			error_hard( msg, "Out of memory" );
		}

		for(int j = 0; j < N1max; ++j)
		{
			g[i][j] = new double[N2max];		
			g_pb[i][j] = new double[N2max];	
			C_pb[i][j] = new double[N2max];	
			g_c[i][j] = new double[N2max];	
			gtemp[i][j] = new double[N2max];	
			s2A2[i][j] = new double[N2max];	
			CQ2A2[i][j] = new double[N2max];	
			age[i][j] = new int[N2max];		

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
		for(int j = 0; j < N1max; ++j)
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

list <int> op1;					// list of operating firms in sector 1
list <int> op1w;				// list of operating firms in sector 1 worldwide

Matrix W1{2, N1max};			// Ricchezza netta
Matrix S1{2, N1max};			// Sales
Matrix Deb1{2, N1max};			// Fatturato
Matrix p1{2, N1max};			// Prezzo
Matrix RD{2, N1max};			// Spesa R&D
Matrix size1{2, N1max};			// Size imprese
Matrix f1{2, N1max};			// Quota di mercato imprese 
Matrix Ld1{2, N1max};			// Domanda di lavoro effective (after shortage adjustment)
Matrix nclient{10, N1max};		// Numero clienti (up to last ten periods)

RowVector Q1{N1max};			// Produzione (after labor shortage & financial constraint)
RowVector Qd1{N1max};			// Produzione desiderata (after financial constraint)
RowVector D1{N1max};			// Domanda
RowVector tao{N1max};			// Generazione macchinario
RowVector A1{N1max};			// Produttività macchinario prodotto
RowVector Anew{N1max};			// Produttività nuovo macchinario
RowVector A1inn{N1max};			// Produttività macchinario innovazione
RowVector A1pinn{N1max};		// Produttività processo innovazione 
RowVector A1imm{N1max};			// Produttività macchinario innovazione
RowVector A1pimm{N1max};		// Produttività processo innovazione
RowVector Pi1{N1max};			// Profitti
RowVector Ld1d{N1max};			// Domanda di lavoro desired (before shortage adjustment)
RowVector Ld1rd{N1max};			// Domanda lavoro R&D
RowVector fires1{N1max};		// number of fired workers in period
RowVector hires1{N1max};		// number of hired workers in period
RowVector w1{N1max};			// average wage paid in previous period
RowVector ee1{N1max};			// Vettore per entrata imprese
RowVector ind_ee1{N1max};		// Vettore indici per entrata imprese
RowVector Debmax1{N1max};		// Debito massimo
RowVector debres1{N1max};		// Linea di credito residua
RowVector div1{N1max};			// Dividendi
RowVector die{N1max};
RowVector c1{N1max};			// Costi produzione
RowVector A1p{N1max};			// Produttività
RowVector RDin{N1max};			// Spesa R&D innovazione
RowVector RDim{N1max};			// Spesa R&D imitazione
RowVector Inn{N1max};			// Vettore flag =1 se impresa innova
RowVector Imm{N1max};			// Vettore flag =1 se impresa imita
RowVector Pat{N1max};			// Vettore anni durata residua patent
RowVector flagA1{N1max};		// Vettore di flag per file persistenza produttivita
RowVector A1f{N1max};			// Vettore produttività imprese straniere
RowVector A1pf{N1max};			// Vettore tecnologia imprse straniere
RowVector A1w{N1max + N1f};		// Vettore tecnologia mondiale (frontiera esogena)
RowVector A1pw{N1max + N1f};	// Vettore tecnologia mondiale (frontiera esogena)
RowVector Patw{N1max + N1f};	// Vettore durata residua Patent con imprese mondiali
RowVector Td{N1max};			// Vettore distanza tecnologica
RowVector Tdw{N1max + N1f};		// Vettore distanza tecnologica mondiale

// Imprese settore manifatturiero

list <int> op2;					// list of operating firms in sector 2

Matrix D2{5, N2max};			// Domanda (N2max = numero imprese, 5 = memoria tempo)
Matrix D2pot{5, N2max};			// Potential demand effecyively faced by firms
Matrix De{3, N2max};			// Domanda attesa
Matrix f2{3, N2max};			// Market share
Matrix E2{2, N2max};			// Competitivita
Matrix c2{2, N2max};			// Costo unitario di produzione
Matrix Q2{2, N2max};			// Produzione (after labor shortage & financial constraint)
Matrix N{2, N2max};				// Scorte
Matrix Nm{2, N2max};
Matrix W2{2, N2max};			// Ricchezza netta
Matrix size2{2, N2max};			// Size imprese
Matrix I{2, N2max};				// Investimento totale impresa
Matrix EI{2, N2max};			// Investimento espansione effettivo
Matrix SI{2, N2max};			// Investimento sostituzione
Matrix S2{2, N2max};			// Fatturato
Matrix Deb2{2, N2max};			// Stock debito
Matrix p2{2, N2max};			// Prezzo
Matrix mu2{2, N2max};			// Vettore mark-up
Matrix Ld2{2, N2max};			// Domanda di lavoro effective (after shortage adjustment)

ColumnVector Em2{2};			// Competitivita media settore manifatturiero

RowVector EId{N2max};			// Investimento espansione desiderato
RowVector SId{N2max};			// Investimento sostituzione desiderato
RowVector A2{N2max};			// Produttivita media
RowVector A2e{N2max};			// Produttivita effettiva
RowVector A2p{N2max};			// Potential productivity considering labor skills
RowVector s2{N2max};			// Average labor skills
RowVector c2e{N2max};			// Costo di produzione effettivo
RowVector Ld2d{N2max};			// Domanda di lavoro desired (before shortage adjustment)
RowVector fires2{N2max};		// number of fired workers in period
RowVector hires2{N2max};		// number of hired workers in period
RowVector w2{N2max};			// average wage paid in previous period
RowVector l2{N2max};			// Domanda non soddisfatta
RowVector n_mach{N2max};		// Numero macchine impresa j
RowVector age_mach{N2max};		// Weighted average age of macchine impresa j
RowVector Qd{N2max};			// Produzione desiderata (before financial constraint)
RowVector Qd2{N2max};			// Produzione desiderata (after financial constraint)
RowVector K{N2max};				// Capitale
RowVector Kd{N2max};			// Capitale desiderato
RowVector Ktrig{N2max};			// Capitale trigger
RowVector Ktop{N2max};			// Capitale max
RowVector Ke{N2max};			// Capitale imprese entranti
RowVector Pi2{N2max};			// Profitti
RowVector ueff{N2max};			// Percentuale utilizzo capacità produttiva
RowVector ee2{N2max};			// Vettore per entrata imprese
RowVector ind_ee2{N2max};		// Vettore indici per entrata imprese
RowVector dN{N2max};			// Variazione scorte
RowVector dNm{N2max};
RowVector Debmax2{N2max};		// Debito massimo
RowVector debres2{N2max};		// Linea dicredito residua
RowVector fornit{N2max};		// Indice fornitore macchine
RowVector Cmach{N2max};			// Costo macchine
RowVector Ne{N2max};			// Scorte attese
RowVector mol{N2max};			// Margine operativo lordo
RowVector CF{N2max};			// Cash Flow
RowVector div2{N2max};
RowVector flagA2{N2max};		// Vettore flag per file produttività
RowVector Kexp{N2max};			// Vettore flag per aspettative con entry a K variabile settore 2

// Variabili Generali

double ***g;					// matrice 3D frequenze macchine
double ***g_pb;					// matrice 3D per frequenze macchine pay_back
double ***C_pb;					// matrice 3D per costi macchine pay_back
double ***g_c;					// matrice 3D frequenze macchine per calcolo costo produzione
double ***gtemp;				// matrice 3D frequenze macchine temporanea
double ***s2A2;					// 3D matrix learning-by-using skill of firm j operating each machine vintage
double ***CQ2A2;				// 3D matrix cumulative production of firm j on each machine vintage
int ***age;						// matrice 3D età macchine

Matrix A{T, N1max};				// Matrice che contiene produttivita macchine esistenti
Matrix Match{N2max, N1max};		// Matrice matching tra fornitori/client
Matrix mat2d{T, N1max};
Matrix sp2A2{T, N1max};			// Matrix of public skill level operating each machine vintage
Matrix sm2A2c{T, N1max};			// Matrix of weighted average skill of firms operating each machine vintage (current)
Matrix sm2A2l{T, N1max};			// Matrix of weighted average skill of firms operating each machine vintage (last)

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
double parber;					// Parametro Bernulli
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

int N1;						// Numero imprese industria 1
int N2;						// Numero imprese industria 2
int i;							// Indici per cicli
int j;							
int t;
int ii;
int jj;
int iii;						
int jjj;							
int ttt;
int tt;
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

std::list<int>::iterator it1, it2, it3;	// iterators to cycle through firms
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
