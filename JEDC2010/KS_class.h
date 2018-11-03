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

typedef list < setElem > set;					// doubly-linked list of element

struct extWorker								// extensions to Worker object
{
	object *employer2;							// pointer to sector 2 employer
	set targetFirms;							// set of target firms
};

struct extFirm2									// extensions to Firm2 object
{
	set candidates;								// set of candidate workers
	set workers;								// set of effective workers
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
set::iterator find_elem( set *blist, int tID )
{
	set::iterator it;
	for ( it = blist->begin(); it != blist->end() && it->ID != tID; ++it );
	return it;
};


/*=========================== K+S GENERAL MACROS =============================*/

// macros for interfacing with LSD
#define PARENT (p->up)
#define GRANDPARENT (p->up->up)
#define ADD_COUNTRY( X, Y, Z ) p->hook = reinterpret_cast < object * > ( new KScountry( max_step, ( int ) X, ( int ) Y, ( int ) Z ) );
#define ADD_COUNTRYS( O, X, Y, Z ) O->hook = reinterpret_cast < object * > ( new KScountry( max_step, ( int ) X, ( int ) Y, ( int ) Z ) );
#define DELETE_COUNTRY( X ) if ( X->hook != NULL ) { delete reinterpret_cast < KScountry * > ( X->hook ); X->hook = NULL; }
// access to K+S C object methods without returning value
#define EXEC_COUNTRY( X, ... ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ );
#define EXEC_COUNTRYS( O, X, ... ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ );
// access to K+S C functions returning integers or doubles
#define IFUNC_COUNTRY( X, ... ) ( p->hook != NULL ? ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) : 0 )
#define IFUNC_COUNTRYS( O, X, ... ) ( O->hook != NULL ? ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) : 0 )
#define DFUNC_COUNTRY( X, ... ) ( p->hook != NULL ? ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) : 0. )
#define DFUNC_COUNTRYS( O, X, ... ) ( O->hook != NULL ? ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) : 0. )
// access to K+S scalars
#define V_COUNTRY( X ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X : 0. )
#define V_COUNTRYS( O, X ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X : 0. )
#define WRITE_COUNTRY( X, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X = T;
#define WRITE_COUNTRYS( O, X, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X = T;
// access to K+S 1D arrays
#define V_1A_COUNTRY( X, Y ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ] : 0. )
#define V_1A_COUNTRYS( O, X, Y ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ] : 0. )
#define WRITE_1A_COUNTRY( X, Y, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ] = T;
#define WRITE_1A_COUNTRYS( O, X, Y, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ] = T;
// access to K+S 2D arrays
#define V_2A_COUNTRY( X, Y, W ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ] : 0. )
#define V_2A_COUNTRYS( O, X, Y, W ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ] : 0. )
#define WRITE_2A_COUNTRY( X, Y, W, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ] = T;
#define WRITE_2A_COUNTRYS( O, X, Y, W, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ] = T;
// access to K+S 3D arrays
#define V_3A_COUNTRY( X, Y, W, Z ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ][ Z ] : 0. )
#define V_3A_COUNTRYS( O, X, Y, W, Z ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ][ Z ] : 0. )
#define WRITE_3A_COUNTRY( X, Y, W, Z, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ][ Z ] = T;
#define WRITE_3A_COUNTRYS( O, X, Y, W, Z, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ][ Z ] = T;
// access to K+S structures
#define V_S_COUNTRY( X, Y ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X.Y : 0. )
#define V_S_COUNTRYS( O, X, Y ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X.Y : 0. )
#define WRITE_S_COUNTRY( X, Y, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X.Y = T;
#define WRITE_S_COUNTRYS( O, X, Y, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X.Y = T;
// access to K+S 1D arrays of structures
#define V_1S_COUNTRY( X, Y, W ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ].W : 0. )
#define V_1S_COUNTRYS( O, X, Y, W ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ].W : 0. )
#define WRITE_1S_COUNTRY( X, Y, W, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ].W = T;
#define WRITE_1S_COUNTRYS( O, X, Y, W, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ].W = T;
// access to K+S 2D arrays of structures
#define V_2S_COUNTRY( X, Y, W, Z ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ].Z : 0. )
#define V_2S_COUNTRYS( O, X, Y, W, Z ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ].Z : 0. )
#define WRITE_2S_COUNTRY( X, Y, W, Z, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ].Z = T;
#define WRITE_2S_COUNTRYS( O, X, Y, W, Z, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ].Z = T;
// access to K+S objects
#define V_O_COUNTRY( X, ... ) ( ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) )
#define V_O_COUNTRYS( O, X, ... ) ( ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) )
#define WRITE_O_COUNTRY( X, T, ... ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) = T;
#define WRITE_O_COUNTRYS( O, X, T, ... ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) = T;
// access to K+S objects inside structures
#define V_OS_COUNTRY( X, Y, ... ) ( ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X.Y( __VA_ARGS__ ) )
#define V_OS_COUNTRYS( O, X, Y, ... ) ( ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X.Y( __VA_ARGS__ ) )
#define WRITE_OS_COUNTRY( X, Y, T, ... ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X.Y( __VA_ARGS__ ) = T;
#define WRITE_OS_COUNTRYS( O, X, Y, T, ... ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X.Y( __VA_ARGS__ ) = T;
// access to K+S pointers
#define V_P_COUNTRY( X ) ( ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X )
#define V_P_COUNTRYS( O, X ) ( ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X )
#define WRITE_P_COUNTRY( X, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X = T;
#define WRITE_P_COUNTRYS( O, X, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X = T;
// access to K+S 1D array of pointers
#define V_1P_COUNTRY( X, Y ) ( ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ] )
#define V_1P_COUNTRYS( O, X, Y ) ( ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ] )
#define WRITE_1P_COUNTRY( X, Y, T ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ] = T;
#define WRITE_1P_COUNTRYS( O, X, Y, T ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ] = T;
// pointers to speed-up the access to individual market containers (by caller equation levels)
#define CAPMKTL0 V_P_COUNTRY( capMkt )
#define CAPMKTL1 V_P_COUNTRYS( PARENT, capMkt )
#define CAPMKTL2 V_P_COUNTRYS( GRANDPARENT, capMkt )
#define CONSMKTL0 V_P_COUNTRY( consMkt )
#define CONSMKTL1 V_P_COUNTRYS( PARENT, consMkt )
#define CONSMKTL2 V_P_COUNTRYS( GRANDPARENT, consMkt )
#define LABMKTL0 V_P_COUNTRY( labMkt )
#define LABMKTL1 V_P_COUNTRYS( PARENT, labMkt )
#define LABMKTL2 V_P_COUNTRYS( GRANDPARENT, labMkt )
#define FINMKTL0 V_P_COUNTRY( finMkt )
#define FINMKTL1 V_P_COUNTRYS( PARENT, finMkt )
#define FINMKTL2 V_P_COUNTRYS( GRANDPARENT, finMkt )


/*============================ ADDITIONAL MACROS =============================*/

// macros to pack/unpack vintage (machine technological generation) data
#define VINTAGE( X, Y ) \
	( trunc( X ) + ( double ) trunc( Y ) / 10000 )
#define T0( X ) \
	( ( int ) trunc( X ) )
#define FIRM1( Y ) \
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
