/******************************************************************************

	CLASS AND MACRO DEFINITIONS
	---------------------------

	C++ class and preprocessor macro definitions used in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*======================= INDUSTRIAL MARKETS CLASSES =========================*/

struct vintageElem								// element of table of vintages
{
	double sVp, sVpLag;							// public skills for vintage
	double sVavg, sVavgLag;						// average skills for vintage
	long workers;								// current workers using
};

typedef pair < int, object * > firmPairT;		// firm-to-object pair element
typedef map < int, object * > firmMapT;			// firm-to-object map element


/*========================== LABOR MARKET CLASSES ============================*/

#include <list>									// c++ list container library

struct setElem									// element of set of objects
{
	int ID;										// object ID number
	object *ptr;								// pointer to the real object
	double attr1, attr2, attr3, attr4;			// ordering attributes
};

typedef list < setElem > setT;					// doubly-linked list of element

struct extWorker								// extensions to Worker object
{
	object *employer2;							// pointer to sector 2 employer
	setT targetFirms;							// set of target firms
};

struct extFirm2									// extensions to Firm2 object
{
	setT candidates;							// set of candidate workers
	setT workers;								// set of effective workers
};


/*============================= COUNTRY CLASS ================================*/

#include <newmat.h>								// linear algebra library

struct KScountry
{
#include "JEDC2010/KS_country.h"				// K+S country definitions

	// pointers to speed-up the access to individual containers
	object *finMkt, *capMkt, *consMkt, *labMkt, *macroStat, *sectorStat, *laborStat;

	// Define country level variables
	firmMapT firms2map;				// ID to pointer map for firms in sector 2
	vector < object * > firms2ptr;	// pointers to firms in sector 2
	vector < object * > banksPtr;	// pointers to banks
	vector < double > BadDeb;		// Banks losses (defaulted loans)
	vector < double > TCfree1;		// total free credit per bank for sector 1 (min)
	vector < double > TCfree2;		// total free credit per bank for sector 2 (max)
	vector < int > bank1;			// bank serving firm in sector 1
	vector < int > bank2;			// bank serving firm in sector 2
	vector < int > qc1;				// credit class of firm in sector 1
	vector < int > qc2;				// credit class of firm in sector 2
	double *banksWgtd;				// m. share cumulative weights in banking sector
	double *firms2wgtd;				// m. share cumulative weights in sector 2
	vintageElem **vintProd;			// global table of vintage productivities and skills
									
	// labor market country-wide data structures
	setT firms2wo;					// list of wage offers
	setT firms1workers;				// pool of sector 1 workers
	setT firms1candidates;			// queue sector 1 job candidates
	
	// iterators to cycle through firms
	list < int >::iterator it1, it2, it3;	
	
	// country object constructor
	KScountry( int lsdT, int lsdF2, int lsdF1, int lsdB ):
			 Tmax( lsdT ), F2max( lsdF2 ), F1max( lsdF1 ), B( lsdB )
	{
		// allocate dynamic space for arrays (allow for heterogeneous countries)
		g = new double**[ Tmax ];			// matrice 3D frequenze macchine
		g_pb = new double**[ Tmax ];		// matrice 3D per frequenze macchine pay_back
		C_pb = new double**[ Tmax ];		// matrice 3D per costi macchine pay_back
		g_c = new double**[ Tmax ];			// matrice 3D frequenze macchine per calcolo costo produzione
		gtemp = new double**[ Tmax ];		// matrice 3D frequenze macchine temporanea
		age = new int**[ Tmax ];			// matrice 3D eta macchine
		vintProd = new vintageElem *[ Tmax ];// vintages productivity simple table

		banksWgtd = new double [ B ];		// table of market share cumulative weights
		firms2wgtd = new double [ F2max ];	// table of market share cumulative weights
		
		if ( g == NULL || g_pb == NULL || C_pb == NULL || g_c == NULL || gtemp == NULL || 
			 age == NULL || vintProd == NULL || banksWgtd == NULL || firms2wgtd == NULL )
			error_hard( "out of memory allocating KS data structures", "Out of memory" );

		for ( int i = 0; i < Tmax; ++i )	// fill time-length bidimensional structures
		{
			g[ i ] = new double*[ F1max ];		
			g_pb[ i ] = new double*[ F1max ];	
			C_pb[ i ] = new double*[ F1max ];	
			g_c[ i ] = new double*[ F1max ];	
			gtemp[ i ] = new double*[ F1max ];	
			age[ i ] = new int*[ F1max ];		
			vintProd[ i ] = new vintageElem [ F1max ];
			
			if( g[ i ] == NULL || g_pb[ i ] == NULL || C_pb[ i ] == NULL || 
				g_c[ i ] == NULL || gtemp[ i ] == NULL || age[ i ] == NULL || 
				vintProd[ i ] == NULL )
				error_hard( "out of memory allocating KS data structures", "Out of memory" );

			for ( int j = 0; j < F1max; ++j )	// fill supplier-length tridimensional structures
			{
				g[ i ][ j ] = new double[ F2max ];		
				g_pb[ i ][ j ] = new double[ F2max ];	
				C_pb[ i ][ j ] = new double[ F2max ];	
				g_c[ i ][ j ] = new double[ F2max ];	
				gtemp[ i ][ j ] = new double[ F2max ];	
				age[ i ][ j ] = new int[ F2max ];		

				if( g[ i ][ j ] == NULL || g_pb[ i ][ j ] == NULL || C_pb[ i ][ j ] == NULL || 
					g_c[ i ][ j ] == NULL || gtemp[ i ][ j ] == NULL || age[ i ][ j ] == NULL )
					error_hard( "out of memory allocating KS data structures", "Out of memory" );
			}
		}
	}

	// country object destructor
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
				delete [] age[ i ][ j ];
			}
						  
			delete [] g[ i ]; 
			delete [] g_pb[ i ]; 
			delete [] C_pb[ i ]; 
			delete [] g_c[ i ]; 
			delete [] gtemp[ i ]; 
			delete [] age[ i ];
			delete [] vintProd[ i ];
		}
		
		delete [] g; 
		delete [] g_pb; 
		delete [] C_pb; 
		delete [] g_c; 
		delete [] gtemp; 
		delete [] age; 
		delete [] vintProd;
		delete [] banksWgtd;
		delete [] firms2wgtd;
	}
};


/*============================= SUPPORT CLASSES ==============================*/

// set comparison predicates for searching and ordering set elements
bool sameID( setElem el1, setElem el2 ) { return el1.ID == el2.ID; };
bool ascend1( setElem el1, setElem el2 ) { return el1.attr1 < el2.attr1; };
bool descend1( setElem el1, setElem el2 ) { return el1.attr1 > el2.attr1; };
bool ascend2( setElem el1, setElem el2 ) { return el1.attr2 < el2.attr2; };
bool descend2( setElem el1, setElem el2 ) { return el1.attr2 > el2.attr2; };
bool ascend3( setElem el1, setElem el2 ) { return el1.attr3 < el2.attr3; };
bool descend3( setElem el1, setElem el2 ) { return el1.attr3 > el2.attr3; };
bool ascend4( setElem el1, setElem el2 ) { return el1.attr4 < el2.attr4; };
bool descend4( setElem el1, setElem el2 ) { return el1.attr4 > el2.attr4; };

// define list finder function
setT::iterator find_elem( setT *blist, int tID )
{
	setT::iterator it;
	for ( it = blist->begin(); it != blist->end() && it->ID != tID; ++it );
	return it;
};


/*========================= HOOK-RELATED DEFINITIONS =========================*/

// number of hooks per object type
#define CLIENTBHK 1
#define FIRM1HK 2
#define CLIENTHK 2
#define FIRM2HK 3
#define BROCHHK 2
#define VINTAGEHK 2

// hooks names
#define BANK 0				// associated bank (in Firm1, Firm2)
#define FIRM1 0				// sector 1 customer (in Client1, Brochure)
#define FIRM2 0				// sector 2 customer (in Client2, Client)
#define BCLIENT 1			// bank client list (in Firm1, Firm2)
#define SUPPLIER 2			// machine supplier (in Firm2)
#define CLIENT 1			// sector 1 customer list (in Brochure)
#define BROCH 1				// sector 2 supplier brochure (in Client)


/*======================= OBJECT-LOCATION DEFINITIONS ========================*/

// pointers to speed-up the access to individual market containers (by caller equation levels)
#define CAPMKTL0 V_EXT( KScountry, capMkt )
#define CAPMKTL1 V_EXTS( PARENT, KScountry, capMkt )
#define CAPMKTL2 V_EXTS( GRANDPARENT, KScountry, capMkt )
#define CONSMKTL0 V_EXT( KScountry, consMkt )
#define CONSMKTL1 V_EXTS( PARENT, KScountry, consMkt )
#define CONSMKTL2 V_EXTS( GRANDPARENT, KScountry, consMkt )
#define LABMKTL0 V_EXT( KScountry, labMkt )
#define LABMKTL1 V_EXTS( PARENT, KScountry, labMkt )
#define LABMKTL2 V_EXTS( GRANDPARENT, KScountry, labMkt )
#define FINMKTL0 V_EXT( KScountry, finMkt )
#define FINMKTL1 V_EXTS( PARENT, KScountry, finMkt )
#define FINMKTL2 V_EXTS( GRANDPARENT, KScountry, finMkt )
#define MACSTL0 V_EXT( KScountry, macroStat )
#define MACSTL1 V_EXTS( PARENT, KScountry, macroStat )
#define MACSTL2 V_EXTS( GRANDPARENT, KScountry, macroStat )
#define SECSTL0 V_EXT( KScountry, sectorStat )
#define SECSTL1 V_EXTS( PARENT, KScountry, sectorStat )
#define SECSTL2 V_EXTS( GRANDPARENT, KScountry, sectorStat )
#define LABSTL0 V_EXT( KScountry, laborStat )
#define LABSTL1 V_EXTS( PARENT, KScountry, laborStat )
#define LABSTL2 V_EXTS( GRANDPARENT, KScountry, laborStat )


/*============================== SUPPORT MACROS ==============================*/

// macros to pack/unpack vintage (machine technological generation) data
#define VINT( X, Y ) \
	( trunc( X ) + ( double ) trunc( Y ) / 10000 )
#define T0( X ) \
	( ( int ) trunc( X ) )
#define SUP( Y ) \
	( ( int ) round( 10000 * ( ( Y ) - trunc( Y ) ) ) )


/*============================== LEGACY MACROS ===============================*/

// access to K+S 1D arrays
#define V_1A_COUNTRYS( O, X, Y ) ( P_EXTS( O, KScountry )->X[ Y ] )
#define WRITE_1A_COUNTRY( X, Y, Z ) ( P_EXT( KScountry )->X[ Y ] = Z )
#define WRITE_1A_COUNTRYS( O, X, Y, Z ) ( P_EXTS( O, KScountry )->X[ Y ] = Z )
// access to K+S 3D arrays
#define V_3A_COUNTRYS( O, X, Y, Z, W ) ( P_EXTS( O, KScountry )->X[ Y ][ Z ][ W ] )
// access to K+S 2D arrays of structures
#define V_2S_COUNTRYS( O, X, Y, Z, W ) ( P_EXTS( O, KScountry )->X[ Y ][ Z ].W )
#define WRITE_2S_COUNTRY( X, Y, Z, W, T ) ( P_EXTS( p, KScountry )->X[ Y ][ Z ].W = T )
