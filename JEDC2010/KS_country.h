// Include c/c++ Libraries
#include <float.h>
#include <sstream>

// Include Newmat Library
#include <newmat.h>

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
// Define flags & parameters
#include "KS_flag.h"
#include "KS_constant.h"

// Define class methods
#include "KS_initialize.h"
#include "KS_mach.h"
#include "KS_brochure.h"
#include "KS_invest.h"
#include "KS_prodmach.h"
#include "KS_labor.h"
#include "KS_compet.h"
#include "KS_profit.h"
#include "KS_macro.h"
#include "KS_entryexit.h"
#include "KS_techange.h"
#include "KS_update.h"

// Constructor
KScountry( int lsdT, int lsdF2, int lsdF1, int lsdF1f, int lsdB ):
		 Tmax( lsdT ), F2max( lsdF2 ), F1max( lsdF1 ), F1f( lsdF1f ), B( lsdB )
{
	// LSD crash management
	void error_hard( const char *logText, const char *boxTitle, const char *boxText = "" );
	
	// allocate dynamic space for arrays (allow for heterogeneous countries)
	g = new double**[ Tmax ];			// matrice 3D frequenze macchine
	g_pb = new double**[ Tmax ];		// matrice 3D per frequenze macchine pay_back
	C_pb = new double**[ Tmax ];		// matrice 3D per costi macchine pay_back
	g_c = new double**[ Tmax ];			// matrice 3D frequenze macchine per calcolo costo produzione
	gtemp = new double**[ Tmax ];		// matrice 3D frequenze macchine temporanea
	s2A2 = new double**[ Tmax ];		// 3D matrix learning-by-using skill of firm j operating each machine vintage
	CQ2A2 = new double**[ Tmax ];		// 3D matrix cumulative production of firm j on each machine vintage
	age = new int**[ Tmax ];			// matrice 3D eta macchine
	vintProd = new vintageElem *[ Tmax ];// vintages productivity simple table

	banksWgtd = new double [ B ];		// table of market share cumulative weights
	firms2wgtd = new double [ F2max ];	// table of market share cumulative weights
	firms2ptr = new object *[ F2max ];	// firms map table
	
	if ( g == NULL || g_pb == NULL || C_pb == NULL || g_c == NULL || gtemp == NULL || 
		 s2A2 == NULL || CQ2A2 == NULL || age == NULL || vintProd == NULL || 
		 banksWgtd == NULL || firms2wgtd == NULL || firms2ptr == NULL )
	{
		char msg[] = "out of memory allocating KS data structures";
		error_hard( msg, "Out of memory" );
	}

	for ( int i = 0; i < Tmax; ++i )	// fill time-length bidimensional structures
	{
		g[ i ] = new double*[ F1max ];		
		g_pb[ i ] = new double*[ F1max ];	
		C_pb[ i ] = new double*[ F1max ];	
		g_c[ i ] = new double*[ F1max ];	
		gtemp[ i ] = new double*[ F1max ];	
		s2A2[ i ] = new double*[ F1max ];	
		CQ2A2[ i ] = new double*[ F1max ];	
		age[ i ] = new int*[ F1max ];		
		vintProd[ i ] = new vintageElem [ F1max ];
		
		if( g[ i ] == NULL || g_pb[ i ] == NULL || C_pb[ i ] == NULL || 
			g_c[ i ] == NULL || gtemp[ i ] == NULL || s2A2[ i ] == NULL || 
			CQ2A2[ i ] == NULL || age[ i ] == NULL || vintProd[ i ] == NULL )
		{
			char msg[] = "out of memory allocating KS data structures";
			error_hard( msg, "Out of memory" );
		}

		for ( int j = 0; j < F1max; ++j )	// fill supplier-length tridimensional structures
		{
			g[ i ][ j ] = new double[ F2max ];		
			g_pb[ i ][ j ] = new double[ F2max ];	
			C_pb[ i ][ j ] = new double[ F2max ];	
			g_c[ i ][ j ] = new double[ F2max ];	
			gtemp[ i ][ j ] = new double[ F2max ];	
			s2A2[ i ][ j ] = new double[ F2max ];	
			CQ2A2[ i ][ j ] = new double[ F2max ];	
			age[ i ][ j ] = new int[ F2max ];		

			if( g[ i ][ j ] == NULL || g_pb[ i ][ j ] == NULL || C_pb[ i ][ j ] == NULL || 
				g_c[ i ][ j ] == NULL || gtemp[ i ][ j ] == NULL || s2A2[ i ][ j ] == NULL || 
				CQ2A2[ i ][ j ] == NULL || age[ i ][ j ] == NULL )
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
	for ( int i = 0; i < Tmax; ++i )
	{
		for ( int j = 0; j < F1max; ++j )
		{
			delete [] g[ i ][ j ]; 
			delete [] g_pb[ i ][ j ]; 
			delete [] C_pb[ i ][ j ]; 
			delete [] g_c[ i ][ j ]; 
			delete [] gtemp[ i ][ j ]; 
			delete [] s2A2[ i ][ j ]; 
			delete [] CQ2A2[ i ][ j ]; 
			delete [] age[ i ][ j ];
		}
					  
		delete [] g[ i ]; 
		delete [] g_pb[ i ]; 
		delete [] C_pb[ i ]; 
		delete [] g_c[ i ]; 
		delete [] gtemp[ i ]; 
		delete [] s2A2[ i ]; 
		delete [] CQ2A2[ i ]; 
		delete [] age[ i ];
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
	delete [] banksWgtd;
	delete [] firms2wgtd;
	delete [] firms2ptr;
}

// pointers to speed-up the access to individual containers
object *finMkt, *capMkt, *consMkt, *labMkt;

// Define country level variables
vintageElem **vintProd;			// global table of vintage
								// productivities and skills
vector< double > BadDeb;		// Banks losses (defaulted loans)
vector< double > TCfree1;		// total free credit per bank for sector 1 (min)
vector< double > TCfree2;		// total free credit per bank for sector 2 (max)
vector< int > bank1;			// bank serving firm in sector 1
vector< int > bank2;			// bank serving firm in sector 2
vector< int > qc1;				// credit class of firm in sector 1
vector< int > qc2;				// credit class of firm in sector 2
double *banksWgtd;				// m. share cumulative weights
								
// Labor market country-wide data structures
object **firms2ptr;				// pointers to firms in sec. 2
double *firms2wgtd;				// m. share cumulative weights
set firms2wo;					// list of wage offers
set firms1workers;				// pool of sector 1 workers
set firms1candidates;			// queue sector 1 job candidates

// Imprese settore machine tools

list< int > op1;				// list of operating firms in sector 1
list< int > op1w;				// list of operating firms in sector 1 worldwide

Matrix NW1{2, F1max};			// Ricchezza netta
Matrix S1{2, F1max};			// Sales
Matrix Deb1{2, F1max};			// Fatturato
Matrix p1{2, F1max};			// Prezzo
Matrix RD{2, F1max};			// Spesa R&D
Matrix size1{2, F1max};			// Size imprese
Matrix f1{2, F1max};			// Quota di mercato imprese 
Matrix Ld1{2, F1max};			// Domanda di lavoro effective (after shortage adjustment)
Matrix nclient{10, F1max};		// Numero clienti (up to last ten periods)

RowVector Q1{F1max};			// Produzione (after labor shortage & financial constraint)
RowVector Qd1{F1max};			// Produzione desiderata (after financial constraint)
RowVector D1{F1max};			// Domanda
RowVector A1{F1max};			// Produttivita
RowVector A1inn{F1max};			// Produttivita processo innovazione 
RowVector A1imm{F1max};			// Produttivita processo innovazione
RowVector B1{F1max};			// Produttivita macchinario prodotto
RowVector B1new{F1max};			// Produttivita nuovo macchinario
RowVector B1inn{F1max};			// Produttivita macchinario innovazione
RowVector B1imm{F1max};			// Produttivita macchinario innovazione
RowVector Pi1{F1max};			// Profitti
RowVector Ld1d{F1max};			// Domanda di lavoro desired (before shortage adjustment)
RowVector Ld1rd{F1max};			// Domanda lavoro R&D
RowVector fires1{F1max};		// number of fired workers in period
RowVector hires1{F1max};		// number of hired workers in period
RowVector w1{F1max};			// average wage paid in previous period
RowVector W1{F1max};			// total wages paid in previous period
RowVector ind_ee1{F1max};		// Vettore indici per entrata imprese
RowVector ind_op1{F1max};		// Vector indicating operating firms
RowVector Debmax1{F1max};		// Debito massimo
RowVector debres1{F1max};		// Linea di credito residua
RowVector div1{F1max};			// Dividendi
RowVector die{F1max};
RowVector c1{F1max};			// Costi produzione
RowVector RDin{F1max};			// Spesa R&D innovazione
RowVector RDim{F1max};			// Spesa R&D imitazione
RowVector Inn{F1max};			// Vettore flag =1 se impresa innova
RowVector Imm{F1max};			// Vettore flag =1 se impresa imita
RowVector Pat{F1max};			// Vettore anni durata residua patent
RowVector A1f{F1max};			// Vettore tecnologia imprse straniere
RowVector A1w{F1max + F1f};		// Vettore tecnologia mondiale (frontiera esogena)
RowVector B1f{F1max};			// Vettore produttivita imprese straniere
RowVector B1w{F1max + F1f};		// Vettore tecnologia mondiale (frontiera esogena)
RowVector Patw{F1max + F1f};	// Vettore durata residua Patent con imprese mondiali
RowVector Td{F1max};			// Vettore distanza tecnologica
RowVector Tdw{F1max + F1f};		// Vettore distanza tecnologica mondiale

// Imprese settore manifatturiero

list< int > op2;				// list of operating firms in sector 2

Matrix D2{5, F2max};			// Domanda (F2max = numero imprese, 5 = memoria tempo)
Matrix D2pot{5, F2max};			// Potential demand effecyively faced by firms
Matrix De{5, F2max};			// Domanda attesa
Matrix f2{5, F2max};			// Market share
Matrix Q2{5, F2max};			// Produzione (after labor shortage & financial constraint)
Matrix E2{2, F2max};			// Competitivita
Matrix c2{2, F2max};			// Costo unitario di produzione
Matrix N{2, F2max};				// Scorte
Matrix Nm{2, F2max};
Matrix NW2{2, F2max};			// Ricchezza netta
Matrix size2{2, F2max};			// Size imprese
Matrix I{2, F2max};				// Investimento totale impresa
Matrix EI{2, F2max};			// Investimento espansione effettivo
Matrix SI{2, F2max};			// Investimento sostituzione
Matrix S2{2, F2max};			// Fatturato
Matrix Deb2{2, F2max};			// Stock debito
Matrix p2{2, F2max};			// Prezzo
Matrix mu2{2, F2max};			// Vettore mark-up
Matrix Ld2{2, F2max};			// Domanda di lavoro effective (after shortage adjustment)

ColumnVector Em2{2};			// Competitivita media settore manifatturiero

RowVector EId{F2max};			// Investimento espansione desiderato
RowVector SId{F2max};			// Investimento sostituzione desiderato
RowVector A2{F2max};			// Produttivita media
RowVector A2e{F2max};			// Produttivita effettiva
RowVector A2p{F2max};			// Potential productivity considering labor skills
RowVector s2{F2max};			// Average labor skills
RowVector c2e{F2max};			// Costo di produzione effettivo
RowVector Ld2d{F2max};			// Domanda di lavoro desired (before shortage adjustment)
RowVector fires2{F2max};		// number of fired workers in period
RowVector hires2{F2max};		// number of hired workers in period
RowVector w2{F2max};			// average wage paid in previous period
RowVector W2{F2max};			// total wages paid in period
RowVector B2{F2max};			// total bonus paid in period
RowVector l2{F2max};			// Domanda non soddisfatta
RowVector n_mach{F2max};		// Numero macchine impresa j
RowVector age_mach{F2max};		// Weighted average age of macchine impresa j
RowVector Qd{F2max};			// Produzione desiderata (before financial constraint)
RowVector Qd2{F2max};			// Produzione desiderata (after financial constraint)
RowVector K{F2max};				// Capitale
RowVector Kd{F2max};			// Capitale desiderato
RowVector Ktrig{F2max};			// Capitale trigger
RowVector Ktop{F2max};			// Capitale max
RowVector Ke{F2max};			// Capitale imprese entranti
RowVector Pi2{F2max};			// Profitti
RowVector ueff{F2max};			// Percentuale utilizzo capacita produttiva
RowVector ind_ee2{F2max};		// Vettore indici per entrata imprese
RowVector ind_op2{F2max};		// Vector indicating operating firms
RowVector dN{F2max};			// Variazione scorte
RowVector dNm{F2max};
RowVector Debmax2{F2max};		// Debito massimo
RowVector debres2{F2max};		// Linea dicredito residua
RowVector fornit{F2max};		// Indice fornitore macchine
RowVector Cmach{F2max};			// Costo macchine
RowVector Ne{F2max};			// Scorte attese
RowVector mol{F2max};			// Margine operativo lordo
RowVector CF{F2max};			// Cash Flow
RowVector div2{F2max};
RowVector Kexp{F2max};			// Vettore flag per aspettative con entry a K variabile settore 2
RowVector b{ F2max };			// payback parameter for machine scrapping

// Variabili Generali

double ***g;					// matrice 3D frequenze macchine
double ***g_pb;					// matrice 3D per frequenze macchine pay_back
double ***C_pb;					// matrice 3D per costi macchine pay_back
double ***g_c;					// matrice 3D frequenze macchine per calcolo costo produzione
double ***gtemp;				// matrice 3D frequenze macchine temporanea
double ***s2A2;					// 3D matrix learning-by-using skill of firm j operating each machine vintage
double ***CQ2A2;				// 3D matrix cumulative production of firm j on each machine vintage
int ***age;						// matrice 3D eta macchine

Matrix A{Tmax, F1max};			// Matrice che contiene produttivita macchine esistenti
Matrix Match{F2max, F1max};		// Matrice matching tra fornitori/client
Matrix mat2d{Tmax, F1max};
Matrix sp2A2{Tmax, F1max};		// Matrix of public skill level operating each machine vintage
Matrix sm2A2c{Tmax, F1max};		// Matrix of weighted average skill of firms operating each machine vintage (current)
Matrix sm2A2l{Tmax, F1max};		// Matrix of weighted average skill of firms operating each machine vintage (last)

ColumnVector Am{2};				// Produttivita media
ColumnVector cpi{2};			// Indice prezzi al consumo
ColumnVector ppi{2};			// Indice prezzi produzione 
ColumnVector U{2};				// Tasso di disoccupazione
ColumnVector w{3};				// Salario
ColumnVector G{2};				// Componente domanda esogena
ColumnVector Tax{2};			// Tax
ColumnVector diff_w{2};			// Diff. prima salario
ColumnVector diff_cpi{2};		// Diff. cpi
ColumnVector GDP{3};			// GDP
ColumnVector Divtot{2};			// Dividendi totali
ColumnVector iNet{2};			// net interest payments
ColumnVector A1front{2};		// Produttivita processo frontiera esogena
ColumnVector A1top{2};			// Produttivita processo frontiera endogena
ColumnVector B1front{2};		// Produttivita macchinari frontiera esogena
ColumnVector B1top{2};			// Produttivita macchinari frontiera endogena
ColumnVector wstar{2};			// optimal nominal wage
ColumnVector F1{2};				// Numero imprese industria 1
ColumnVector F2{2};				// Numero imprese industria 2
ColumnVector MC1{2};			// Market condition sector 1 (liquid assets vs. debt ratio)
ColumnVector MC2{2};			// Market condition sector 2 (liquid assets vs. debt ratio)

double Cons;					// Consumi
double Sav;						// current consumers savings (unfulfilled consumption)
double SavAcc;					// accumulated consumers savings (unfulfilled consumption)
double cEntry;					// entry investments in current period
double cExit;					// exit losses (on debt) in current period
double Imon;					// Investimenti monetari
double EItot;					// Investimenti d'espansione totali reali
double SItot;					// Investimenti sostituzione totali reali
double LS;						// Offerta totale lavoro	
double LD;						// Domanda totale lavoro
double LDprod;					// Domanda totale lavoro - R&D
double Wtot1;					// Total wages in sector 1
double Wtot2;					// Total wages in sector 2
double B2tot;					// Total bonuses in sector 2 in last period
double Pitot1;					// Profitti totali industria 1
double Pitot2;					// Profitti totali industria 2
double Pitot;					// Profitti totali economia
double Pi2rateAvg;				// average profit rate in sector 2
double NWtot1;					// Net worth totale industria 1
double NWtot2;					// Net worth totale industria 2
double NWtot;					// Net worth totale 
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
double Depo;					// Banks deposits
double Loans;					// Banks loans (not defaulted)
double BadDebTot;				// Banks losses (defaulted loans)
double PiB;						// Banks profits (before tax)
double DivB;					// Banks dividends paid
double NWb;						// Banks net worth / equity
double DebRestSup1;				// Supply debt restriction accumulator in sector 1
double DebRestSup2;				// Supply debt restriction accumulator in sector 2
double DebRestTot1;				// Total debt restriction accumulator in sector 1
double DebRestTot2;				// Total debt restriction accumulator in sector 2
double Gbailout;				// government total bailout expenses
double GbailB;					// government bailout expenses with banks
double LSe;						// Effective labor supply
double d_cpi;
double d_Am;
double d_U;
double Umean;
double Ushort;					// Short term unemployment rate
double Qtot1;
double Qtot2;
double NW1m;
double NW2m;
double Creal;
double Ir;
double Ir2;
double dNtot;
double dw;
double GDP0;
double GDP1;
double cpi0;					// initial consumer price index
double ppi0;					// initial producer price index
double Am0;
double TFP;
double Debtot1;
double Debtot2;
double nmachprod;
double nmp_temp;
double Amax;
double prestmax;
double Bm;
double D1tot;
double npayback;
double Q2tot;
double D2tot;
double machtemp;
double Am1;
double Am1bis;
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
double LD0; 					// Variabili in piu rispetto a inv_GD
double Pi20;
double avg_Pi2;
double Pi10;
double avg_Pi1;
double GDPonPi;
double GDPonPi1;
double GDPonPi2;
double dNonGDP;
double IonK;
double rw;
double wSD;						// log wages standard deviation
double tenure;					// average worker tenure
double nclientmax;
double contQI;
double contalfasup;
double contQtot1;
double contINN;
double contIMM;
double contfront;
double contfront2;
double contBentry;
double contFE;
double contcpi1;
double contppi1;
double contIMMnaz;
double contIMMfor;
double Gtot;
double GonGDP;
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
double B1max;
double A1max;
double Km;
double Tdtot;
double p1prova;
double DebonGDPm1;
double DebonGDPm2;
double contSI;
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
double A1avg;
double A1logm;
double A1favg;
double A1fmax;
double A1fmin;
double A1fsd;
double A2logm;
double A2sd;
double B1fmax;
double B1fmin;
double B1favg;
double B1fsd;
double B1avg;

int i;							// Indici per cicli
int j;	
int k;						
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
int cont;
int newbroch;					// Numero di nuovi clienti da contattare
int nextmax1;
int nextmax2;
int nent1;						// Numero entrate industria 1
int nent2;						// Numero entrate industria 2
int next1;						// Numero uscite industria 1
int next2;						// Numero uscite industria 2
int countDeb;					// number of periods with debt > 100%
int capQ2;						// production & investment cap counters
int capSI;
int capEI;

list < int >::iterator it1, it2, it3;	// iterators to cycle through firms
};
