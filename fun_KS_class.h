/******************************************************************************

	CLASS AND MACRO DEFINITIONS
	---------------------------

	C++ class and preprocessor macro definitions used in the K+S LSD model 
	are coded below.
 
 ******************************************************************************/

/*================== INDUSTRIAL MARKETS EXTENSION CLASSES ====================*/

struct vintElem									// element of map of vintages
{
	double sVp;									// public skills for vintage
	double sVavg, sVavgLag;						// average skills for vintage
	int workers;								// current workers using
};

struct firmRank									// element of pecking order rank
{
	double NWtoS;
	object *firm;
};

typedef pair < int, object * > firmPairT;		// firm-to-object pair template
typedef map < int, object * > firmMapT;			// firm-to-object map template
typedef map < int, vintElem > vintMapT;			// ID-to-vintage map template
typedef list < firmRank > firmLisT;				// ranked-firms list


/*===================== LABOR MARKET EXTENSION CLASSES =======================*/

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


/*======================== COUNTRY EXTENSION CLASS ===========================*/

typedef vector < double > dblVecT;				// vector of doubles template
typedef vector < object * > objVecT;			// vector of objects template

struct country
{
	// static global pointers to speed-up the access to individual containers
	object *finSec, *capSec, *conSec, *labSup, *macSta, *secSta, *labSta;

	// country speed-up vectors
	dblVecT banksWgtd;							// m. s. cum. weights in banking
	dblVecT firms2wgtd;							// m. s. cum. weights in sector 2
	objVecT banksPtr;							// pointers to banks
	objVecT firms2ptr;							// pointers to firms in sector 2
									
	// country speed-up maps
	firmMapT firms2map;							// ID to pointer map for sector 2
	vintMapT vintProd;							// vintage productivities & skills
	
	// country lists
	setT firms2wo;								// list of wage offers
	setT firms1workers;							// pool of sector 1 workers
	setT firms1candidates;						// queue sector 1 job candidates
};


/*============================ SUPPORT FUNCTIONS =============================*/

// set comparison predicates for searching and ordering set/list elements
bool sameID( setElem el1, setElem el2 ) { return el1.ID == el2.ID; };
bool ascend1( setElem el1, setElem el2 ) { return el1.attr1 < el2.attr1; };
bool descend1( setElem el1, setElem el2 ) { return el1.attr1 > el2.attr1; };
bool ascend2( setElem el1, setElem el2 ) { return el1.attr2 < el2.attr2; };
bool descend2( setElem el1, setElem el2 ) { return el1.attr2 > el2.attr2; };
bool ascend3( setElem el1, setElem el2 ) { return el1.attr3 < el2.attr3; };
bool descend3( setElem el1, setElem el2 ) { return el1.attr3 > el2.attr3; };
bool ascend4( setElem el1, setElem el2 ) { return el1.attr4 < el2.attr4; };
bool descend4( setElem el1, setElem el2 ) { return el1.attr4 > el2.attr4; };
bool descend_rank( firmRank el1, firmRank el2 ) { return el1.NWtoS > el2.NWtoS; };

// define list finder function
setT::iterator find_elem( setT *blist, int tID )
{
	setT::iterator it;
	for ( it = blist->begin(); it != blist->end() && it->ID != tID; ++it );
	return it;
};


/*========================= HOOK-RELATED DEFINITIONS =========================*/

// number of hooks per object type
#define FIRM1HK 2			// Firm1
#define FIRM2HK 4			// Firm2
#define WORKERHK 2			// Worker
#define CLIBHK 1			// Cli1/Cli2 (in Bank)
#define CLIHK 2				// Cli (in Firm1)
#define BROCHHK 2			// Broch (in Firm2)
#define VINTHK 2			// Vint (in Firm2)
#define WRKSHK 1			// Wrk1/Wrk2 (in Capital/Vint-Firm2)

// hooks names
#define BANK 0				// from Firm1/Firm2 to Bank
#define BCLIENT 1			// from Firm1/Firm2 to Cli1/Cli2 (in Bank)
#define SUPPL 2				// from Firm2 to Broch (in Firm2)
#define TOPVINT 3			// from Firm2 to Vint (in Firm2)
#define FIRM1 0				// from Broch/Cli1 (in Firm2/Bank to Firm1)
#define FIRM2 0				// from Cli/Cli2 (in Firm1/Bank) to Firm2
#define CLIENT 1			// from Broch (in Firm2) to Cli (Firm1)
#define BROCH 1				// from Cli (in Firm1) to Broch (Firm2)
#define EMPL 0				// from Worker to Firm2
#define VINT 1				// from Worker to Vint (in Firm2)


/*======================= OBJECT-LOCATION DEFINITIONS ========================*/

// pointers to speed-up the access to individual market containers by caller 
// equation levels
#define CAPSECL0 V_EXT( country, capSec )
#define CAPSECL1 V_EXTS( PARENT, country, capSec )
#define CAPSECL2 V_EXTS( GRANDPARENT, country, capSec )
#define CONSECL0 V_EXT( country, conSec )
#define CONSECL1 V_EXTS( PARENT, country, conSec )
#define CONSECL2 V_EXTS( GRANDPARENT, country, conSec )
#define LABSUPL0 V_EXT( country, labSup )
#define LABSUPL1 V_EXTS( PARENT, country, labSup )
#define LABSUPL2 V_EXTS( GRANDPARENT, country, labSup )
#define FINSECL0 V_EXT( country, finSec )
#define FINSECL1 V_EXTS( PARENT, country, finSec )
#define FINSECL2 V_EXTS( GRANDPARENT, country, finSec )
#define MACSTAL0 V_EXT( country, macSta )
#define MACSTAL1 V_EXTS( PARENT, country, macSta )
#define MACSTAL2 V_EXTS( GRANDPARENT, country, macSta )
#define SECSTAL0 V_EXT( country, secSta )
#define SECSTAL1 V_EXTS( PARENT, country, secSta )
#define SECSTAL2 V_EXTS( GRANDPARENT, country, secSta )
#define LABSTAL0 V_EXT( country, labSta )
#define LABSTAL1 V_EXTS( PARENT, country, labSta )
#define LABSTAL2 V_EXTS( GRANDPARENT, country, labSta )


/*============================== SUPPORT MACROS ==============================*/

// macros to pack/unpack vintage (machine technological generation) data
#define VNT( T, IDs ) \
	( 10000 * ( int ) trunc( T ) + ( int ) trunc( IDs ) )
#define T0( IDv ) \
	( ( int ) round( trunc( IDv ) / 10000 ) )
#define SUP( IDvint ) \
	( ( int ) trunc( IDv ) - 10000 * T0( IDv ) )

// macros to work with standard C arrays
#define LEN_ARR( A ) ( ( int ) ( sizeof A / sizeof A[0] ) )
#define END_ARR( A ) ( A + LEN_ARR( A ) )
