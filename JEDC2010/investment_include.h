// Include c/c++ Libraries
#include <float.h>
#include <sstream>

// Include Newmat Libraries
#include <newmat.h>
#include <newmatio.h>

// Include External Files
#include "gasdev.h"		// Generator of a N(0,1) from Numerical Recipes
#include "bnldev.h"		// Generator of a Bin(n,p) from Numerical Recipes
#include "betadev.h"		// Generator of a Beta(alfa,beta)
#include "gammln.h"		// Logarithm of the Gamma function

double ROUND(double);				// Arrotonda
string LONGSTR(long);				// Convert int to string

// K+S country object definition
#include "Inv_globalvar.cpp"

// macros for interfacing with LSD
#define PARENT (p->up)
#define ADD_COUNTRY( X, Y, Z ) p->hook = reinterpret_cast < object * > ( new KScountry( max_step, (int) X, (int) Y, (int) Z ) );
#define ADDS_COUNTRY( O, X, Y, Z ) O->hook = reinterpret_cast < object * > ( new KScountry( max_step, (int) X, (int) Y, (int) Z ) );
#define DELETE_COUNTRY( X ) if ( X->hook != NULL ) { delete reinterpret_cast < KScountry * > ( X->hook ); X->hook = NULL; }
#define V_COUNTRY( X ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X : 0. )
#define VS_COUNTRY( O, X ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X : 0. )
#define V_OBJ_COUNTRY( X, ... ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) : 0. )
#define VS_OBJ_COUNTRY( O, X, ... ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) : 0. )
#define WRITE_COUNTRY( X, Y ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X = Y;
#define WRITES_COUNTRY( O, X, Y ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X = Y;
#define WRITE_OBJ_COUNTRY( X, Y, ... ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ ) = Y;
#define WRITES_OBJ_COUNTRY( O, X, Y, ... ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ ) = Y;
#define EXEC_COUNTRY( X, ... ) if ( p->hook != NULL ) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X( __VA_ARGS__ );
#define EXECS_COUNTRY( O, X, ... ) if ( O->hook != NULL ) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X( __VA_ARGS__ );

// access to K+S 3D arrays
#define V_3DA_COUNTRY( X, Y, W, Z ) ( p->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( p->hook ) ) -> X[ Y ][ W ][ Z ] : 0. )
#define VS_3DA_COUNTRY( O, X, Y, W, Z ) ( O->hook != NULL ? (double) ( reinterpret_cast < KScountry * > ( O->hook ) ) -> X[ Y ][ W ][ Z ] : 0. )
