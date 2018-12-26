/*========================== K+S SPECIFIC CLASSES ============================*/

struct vintageElem								// element of table of vintages
{
	double sVp, sVpLag;							// public skills for vintage
	double sVavg, sVavgLag;						// average skills for vintage
	long workers;								// current workers using
};

typedef pair < int, object * > firmPairT;
typedef map < int, object * > firmMapT;

/*===================== LABOR MARKET SPECIFIC CLASSES ========================*/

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


/*============================ ADDITIONAL CLASSES ============================*/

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


/*=========================== K+S SPECIFIC MACROS ============================*/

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

// access to K+S 1D arrays
#define V_1A_COUNTRYS( O, X, Y ) ( P_EXTS( O, KScountry )->X[ Y ] )
#define WRITE_1A_COUNTRY( X, Y, Z ) ( P_EXT( KScountry )->X[ Y ] = Z )
#define WRITE_1A_COUNTRYS( O, X, Y, Z ) ( P_EXTS( O, KScountry )->X[ Y ] = Z )
// access to K+S 3D arrays
#define V_3A_COUNTRYS( O, X, Y, Z, W ) ( P_EXTS( O, KScountry )->X[ Y ][ Z ][ W ] )
// access to K+S 2D arrays of structures
#define V_2S_COUNTRYS( O, X, Y, Z, W ) ( P_EXTS( O, KScountry )->X[ Y ][ Z ].W )
#define WRITE_2S_COUNTRYS( O, X, Y, Z, W, T ) ( P_EXTS( O, KScountry )->X[ Y ][ Z ].W = T )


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


/*============================ ADDITIONAL MACROS =============================*/

// macros to pack/unpack vintage (machine technological generation) data
#define VINT( X, Y ) \
	( trunc( X ) + ( double ) trunc( Y ) / 10000 )
#define T0( X ) \
	( ( int ) trunc( X ) )
#define SUP( Y ) \
	( ( int ) round( 10000 * ( ( Y ) - trunc( Y ) ) ) )

	
/*========================= ADDITIONAL C++ FUNCTIONS =========================*/

// read helpers for Newmat objects in GDB
double __attribute__ (( noinline )) mm( Matrix const &m, int i, int j )	
{
	asm( "" );					// prevent inlining
	return m( i, j );
}

double __attribute__ (( noinline )) mm( ColumnVector const &m, int i )	
{
	asm( "" );					// prevent inlining
	return m( i );
}

double __attribute__ (( noinline )) mm( RowVector const &m, int j )	
{
	asm( "" );					// prevent inlining
	return m( j );
}
