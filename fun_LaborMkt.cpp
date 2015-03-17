#include "fun_head.h"
#include "investment_include.h"

MODELBEGIN


EQUATION("init")
/*
Initialize the model, allocating K+S objects for each "Country" object.
*/

CYCLES( root, cur, "Country" )																// scan all country objects
	VS( cur, "initCountry" );																			// initialize country

use_nan = true;																							// allow "Not a Number" values
fast = true;																							// disable verbose logging

PARAMETER;																							// execute only once

RESULT( 1 )


EQUATION( "initCountry" )
/*
Create the K+S country object and attach (hook) it to the LSD
object containing this variable (that is run only once).
*/

// create objects for firms in sectors 1 and 2
ADDNOBJ( "Firm1", V( "N1" ) - 1 );
ADDNOBJ( "Firm2", V( "N2" ) - 1 );

// give sequential number to firm objects
v[0] = v[1] = 1;
CYCLE( cur, "Firm1" )
	WRITES( cur, "ID1", v[0]++ );
CYCLE( cur, "Firm2" )
	WRITES( cur, "ID2", v[1]++ );

// create the new K+S country inside current object
ADD_COUNTRY( V( "N2" ), V( "N1" ), V( "N1f" ) );

// set K+S country flags
WRITE_COUNTRY( flagFRONT, V( "flagFRONT" ) );
WRITE_COUNTRY( flagFRONTEX, V( "flagFRONTEX" ) );	
WRITE_COUNTRY( flagPAT, V( "flagPAT" ) );		
WRITE_COUNTRY( flagENTRY, V( "flagENTRY" ) );		
WRITE_COUNTRY( flagdie, V( "flagdie" ) );		
WRITE_COUNTRY( flagdieW, V( "flagdieW" ) );		
WRITE_COUNTRY( flagdieP, V( "flagdieP" ) );		
WRITE_COUNTRY( flagTAX, V( "flagTAX" ) );		
WRITE_COUNTRY( flagPC, V( "flagPC" ) );			
WRITE_COUNTRY( flagC, V( "flagC" ) );			
WRITE_COUNTRY( flagCN, V( "flagCN" ) );			
WRITE_COUNTRY( flagGDP, V( "flagGDP" ) );		
WRITE_COUNTRY( flagRD, V( "flagRD" ) );			
WRITE_COUNTRY( flagEXP, V( "flagEXP" ) );		
WRITE_COUNTRY( flagEXTRA, V( "flagEXTRA" ) );		
WRITE_COUNTRY( flagSticky, V( "flagSticky" ) );		
WRITE_COUNTRY( flagTCGEN, V( "flagTCGEN" ) );		
WRITE_COUNTRY( flagTC, V( "flagTC" ) );			

// set K+S country parameters
WRITE_COUNTRY( nu, V( "nu" ) );
WRITE_COUNTRY( xi, V( "xi" ) );
WRITE_COUNTRY( o1, V( "o1" ) );
WRITE_COUNTRY( o2, V( "o2" ) );
WRITE_COUNTRY( uu3, V( "uu3" ) );
WRITE_COUNTRY( uu4, V( "uu4" ) );
WRITE_COUNTRY( uu5, V( "uu5" ) );
WRITE_COUNTRY( uu6, V( "uu6" ) );
WRITE_COUNTRY( uu7, V( "uu7" ) );
WRITE_COUNTRY( uinf, V( "uinf" ) );
WRITE_COUNTRY( usup, V( "usup" ) );
WRITE_COUNTRY( b_a1, V( "b_a1" ) );
WRITE_COUNTRY( b_b1, V( "b_b1" ) );
WRITE_COUNTRY( b_a2, V( "b_a2" ) );
WRITE_COUNTRY( b_b2, V( "b_b2" ) );
WRITE_COUNTRY( b_a3, V( "b_a3" ) );
WRITE_COUNTRY( b_b3, V( "b_b3" ) );
WRITE_COUNTRY( patdur, V( "patdur" ) );
WRITE_COUNTRY( patbre, V( "patbre" ) );
WRITE_COUNTRY( w1sup, V( "w1sup" ) );
WRITE_COUNTRY( w1inf, V( "w1inf" ) );
WRITE_COUNTRY( w2sup, V( "w2sup" ) );
WRITE_COUNTRY( w2inf, V( "w2inf" ) );
WRITE_COUNTRY( ksup, V( "ksup" ) );
WRITE_COUNTRY( kinf, V( "kinf" ) );
WRITE_COUNTRY( phi1, V( "phi1" ) );
WRITE_COUNTRY( phi2, V( "phi2" ) );
WRITE_COUNTRY( mi2, V( "mi2" ) );
WRITE_COUNTRY( mi1, V( "mi1" ) );
WRITE_COUNTRY( deltami2, V( "deltami2" ) );
WRITE_COUNTRY( Gamma, V( "Gamma" ) );
WRITE_COUNTRY( f1max, V( "f1max" ) );
WRITE_COUNTRY( chi, V( "chi" ) );
WRITE_COUNTRY( omega1, V( "omega1" ) );
WRITE_COUNTRY( omega2, V( "omega2" ) );
WRITE_COUNTRY( psi1, V( "psi1" ) );
WRITE_COUNTRY( psi2, V( "psi2" ) );
WRITE_COUNTRY( psi3, V( "psi3" ) );
WRITE_COUNTRY( ustar, V( "ustar" ) );
WRITE_COUNTRY( exit2, V( "exit2" ) );
WRITE_COUNTRY( w_min, V( "w_min" ) );
WRITE_COUNTRY( pmin, V( "pmin" ) );
WRITE_COUNTRY( mdw, V( "mdw" ) );
WRITE_COUNTRY( theta, V( "theta" ) );
WRITE_COUNTRY( u, V( "u" ) );
WRITE_COUNTRY( alfa, V( "alfa" ) );
WRITE_COUNTRY( alfasup, V( "alfasup" ) );
WRITE_COUNTRY( b, V( "b" ) );
WRITE_COUNTRY( dim_mach, V( "dim_mach" ) );
WRITE_COUNTRY( eta, V( "eta" ) );
WRITE_COUNTRY( r, V( "r" ) );
WRITE_COUNTRY( agemax, V( "agemax" ) );
WRITE_COUNTRY( wu, V( "wu" ) );
WRITE_COUNTRY( aliq, V( "aliq" ) );
WRITE_COUNTRY( a, V( "a" ) );
WRITE_COUNTRY( A0, V( "A0" ) );
WRITE_COUNTRY( LS0, V( "LS0" ) );
WRITE_COUNTRY( W10, V( "W10" ) );
WRITE_COUNTRY( W20, V( "W20" ) );
WRITE_COUNTRY( w0, V( "w0" ) );
WRITE_COUNTRY( K0, V( "K0" ) );
WRITE_COUNTRY( sticky, V( "sticky" ) );
WRITE_COUNTRY( d1, V( "d1" ) );
WRITE_COUNTRY( d2, V( "d2" ) );
WRITE_COUNTRY( gdrift, V( "gdrift" ) );
WRITE_COUNTRY( gpar, V( "gpar" ) );
WRITE_COUNTRY( uu, V( "uu" ) );
WRITE_COUNTRY( uu1, V( "uu1" ) );
WRITE_COUNTRY( uu2, V( "uu2" ) );
WRITE_COUNTRY( beta1, V( "beta1" ) );
WRITE_COUNTRY( beta2, V( "beta2" ) );
WRITE_COUNTRY( beta3, V( "beta3" ) );
WRITE_COUNTRY( beta4, V( "beta4" ) );
WRITE_COUNTRY( beta, V( "beta" ) );
WRITE_COUNTRY( delta1, V( "delta1" ) );
WRITE_COUNTRY( delta5, V( "delta5" ) );
WRITE_COUNTRY( delta6, V( "delta6" ) );

RUN_COUNTRY( initialize0 );																			// initialize 

PARAMETER;																							// execute only once

RESULT( 1 )


EQUATION( "timeStep" )
/*
Execute one timestep of K+S code
*/

RUN_COUNTRY( t_step, t );

RESULT( t )


EQUATION( "GDP" )
/*
Gross Domestic Product (expenditure approach).
*/

v[0] = V_OBJ_COUNTRY( GDP, 1 );
v[1] = V( "Creal" );
v[2] = V( "Ir" );
v[3] = V( "dNtot" );
v[4] = V_COUNTRY( flagEXTRA );

if ( v[0] != ( v[1] + v[2] + v[3] ) && v[4] != 1 )
	plog("\nERROR in national accounting!");

RESULT( v[0] )


EQUATION( "GDP1" )
/*
Gross Domestic Product (production approach).
*/

RESULT( V_COUNTRY( GDP1 ) )


EQUATION( "EItot" )
/*
Real total Expansion Investment.
*/

RESULT( V_COUNTRY( EItot ) )


EQUATION( "SItot" )
/*
Real total Substitution Investment.
*/

RESULT( V_COUNTRY( SItot ) )


EQUATION( "Ntot" )
/*
Total Inventories.
*/

RESULT( V_COUNTRY( Ntot ) )


EQUATION( "dNtot" )
/*
Changes (delta) in Inventories.
*/

RESULT( V_COUNTRY( dNtot ) )


EQUATION( "Qtot1" )
/*
Total Production of sector 1 (real).
*/

RESULT( V_COUNTRY( Qtot1 ) )


EQUATION( "Qtot2" )
/*
Total Production of sector 2 (real).
*/

RESULT( V_COUNTRY( Qtot2 ) )


EQUATION( "Creal" )
/*
Real aggregated Consumption.
*/

RESULT( V_COUNTRY( Creal ) )


EQUATION( "Ir" )
/*
Real aggregated investment.
*/

RESULT( V_COUNTRY( Ir ) )


EQUATION( "Debtot1" )
/*
Total Debt of sector 1.
*/

RESULT( V_COUNTRY( Debtot1 ) )


EQUATION( "Debtot2" )
/*
Total Debt of sector 2.
*/

RESULT( V_COUNTRY( Debtot2 ) )


EQUATION( "Pitot1" )
/*
Total Profits of sector 1.
*/

RESULT( V_COUNTRY( Pitot1 ) )


EQUATION( "Pitot2" )
/*
Total Profits of sector 2.
*/

RESULT( V_COUNTRY( Pitot2 ) )


EQUATION( "Wtot1" )
/*
Total net Worth of sector 1.
*/

RESULT( V_COUNTRY( Wtot1 ) )


EQUATION( "Wtot2" )
/*
Total net Worth of sector 2.
*/

RESULT( V_COUNTRY( Wtot2 ) )


EQUATION( "LD" )
/*
Labor aggregated Demand.
*/

RESULT( V_COUNTRY( LD ) )


EQUATION( "U" )
/*
Unemployment rate.
*/

RESULT( V_OBJ_COUNTRY( U, 1 ) )


EQUATION( "w" )
/*
Average nominal wage.
*/

RESULT( V_OBJ_COUNTRY( w, 2 ) )


EQUATION( "diff_w" )
/*
Average nominal wage first difference (in log).
*/

RESULT( V_OBJ_COUNTRY( diff_w, 2 ) )


EQUATION( "ppi" )
/*
Production Price Index.
*/

RESULT( V_OBJ_COUNTRY( ppi, 1 ) )


EQUATION( "cpi" )
/*
Consumption Price Index.
*/

RESULT( V_OBJ_COUNTRY( cpi, 1 ) )


EQUATION( "diff_cpi" )
/*
CPI first difference (in log).
*/

RESULT( V_OBJ_COUNTRY( diff_cpi, 1 ) )


EQUATION( "Am" )
/*
Average productivity.
*/

RESULT( V_OBJ_COUNTRY( Am, 1 ) )


EQUATION( "A_sd" )
/*
Standard deviation of productivity in sector 2.
*/

RESULT( V_COUNTRY( A_sd ) )


EQUATION( "Am1" )
/*
Average productivity of sector 1.
*/

RESULT( V_COUNTRY( Am1 ) )


EQUATION( "Am2" )
/*
Average productivity of sector 2.
*/

RESULT( V_COUNTRY( Am2 ) )


EQUATION( "next1" )
/*
Number of exiting firms in sector 1.
*/

RESULT( V_COUNTRY( next1 ) )


EQUATION( "next2" )
/*
Number of exiting firms in sector 2.
*/

RESULT( V_COUNTRY( next2 ) )


EQUATION( "rw" )
/*
Average real wage.
*/

RESULT( V_COUNTRY( rw ) )


EQUATION( "Mutot" )
/*
Average Markup of sector 2.
*/

RESULT( V_COUNTRY( Mutot ) )


EQUATION( "G" )
/*
Government expenditure (exogenous demand).
*/

RESULT( V_OBJ_COUNTRY( G, 1 ) )


EQUATION( "Tax" )
/*
Government tax income.
*/

RESULT( V_COUNTRY( Tax ) )


EQUATION( "Def" )
/*
Government deficit.
*/

RESULT( V_COUNTRY( Def ) )


EQUATION( "Deb" )
/*
Government accumulated debt.
*/

RESULT( V_COUNTRY( Deb ) )


EQUATION( "DefonGDP" )
/*
Government Deficit on GDP ratio.
*/

RESULT( V_COUNTRY( DefonGDP ) )


EQUATION( "DebonGDP" )
/*
Government Debt on GDP ratio.
*/

RESULT( V_COUNTRY( DebonGDP ) )


EQUATION( "H1" )
/*
Herfindahl-Hirschman Index for sector 1.
*/

RESULT( V_COUNTRY( H1 ) )


EQUATION( "H2" )
/*
Herfindahl-Hirschman Index for sector 2.
*/

RESULT( V_COUNTRY( H2 ) )


EQUATION( "N2lI" )
/*
Number of low investing firms in sector 2 (I/K < 2%).
*/

RESULT( V_COUNTRY( N2lI ) )


EQUATION( "N2hI" )
/*
Number of high investing firms in sector 2 (I/K > 35%).
*/

RESULT( V_COUNTRY( N2hI ) )


EQUATION( "N2lEI" )
/*
Number of low expansion investing firms in sector 2 (EI/K < 2%).
*/

RESULT( V_COUNTRY( N2lEI ) )


EQUATION( "N2hEI" )
/*
Number of high expansion investing firms in sector 2 (EI/K > 35%).
*/

RESULT( V_COUNTRY( N2hEI ) )


EQUATION( "DF1" )
/*
Sum of Marke Share changes (delta) in sector 1.
*/

RESULT( V_COUNTRY( DF1 ) )


EQUATION( "DF2" )
/*
Sum of Marke Share changes (delta) in sector 2.
*/

RESULT( V_COUNTRY( DF2 ) )


EQUATION( "_A1p" )
/*
Productivity of a firm in sector 1.
*/

RESULT( VS_OBJ_COUNTRY( PARENT, A1p, V( "ID1" ) ) )


EQUATION( "_A2" )
/*
Productivity of a firm in sector 2.
*/

v[0] = V( "ID2" );				// firm number

if ( VS_OBJ_COUNTRY( PARENT, Ke, v[0] ) == 0 )
	v[1] = VS_OBJ_COUNTRY( PARENT, A2, v[0] );
else
	v[1] = -1;										// NaN flag

RESULT( v[1] )


EQUATION( "_A1scr" )
/*
Normalized productivity of a firm in sector 1.
*/

v[0] = V( "ID1" );				// firm number
v[1] = VS_OBJ_COUNTRY( PARENT, nclient, v[0] );
v[2] = VS_OBJ_COUNTRY( PARENT, W1, 1, v[0] );
v[3] = VS_OBJ_COUNTRY( PARENT, A1p, v[0] );
v[4] = VS_COUNTRY( PARENT, A_mi );

if ( v[1] >= 1 && v[2] > 0 && v[3] > 0 )
	v[5] = log( v[3] ) - v[4];
else
	v[5] = NAN;									// Not a Number flag

RESULT( v[5] )


EQUATION( "_A2scr" )
/*
Normalized productivity of a firm in sector 2.
*/

v[0] = V( "ID2" );				// firm number
v[1] = VS_OBJ_COUNTRY( PARENT, f2, 1, v[0] );
v[2] = VS_COUNTRY( PARENT, exit2 );
v[3] = VS_OBJ_COUNTRY( PARENT, W2, 1, v[0] );
v[4] = VS_OBJ_COUNTRY( PARENT, Ke, v[0] );
v[5] = VS_OBJ_COUNTRY( PARENT, A2, v[0] );
v[6] = VS_COUNTRY( PARENT, A_mi );

if ( v[1] >= v[2] && v[3] > 0 && v[4] == 0 && v[5] > 0 )
	v[7] = log( v[5] ) - v[6];
else
	v[7] = NAN;									// Not a Number flag

RESULT( v[7] )


EQUATION("_size1")
/*
Size of a firm in sector 1.
*/

v[0] = V( "ID1" );				// firm number

RESULT( VS_OBJ_COUNTRY( PARENT, size1, 1, v[0] ) )


EQUATION("_size2")
/*
Size of a firm in sector 2.
*/

v[0] = V( "ID2" );				// firm number

RESULT( VS_OBJ_COUNTRY( PARENT, size2, 1, v[0] ) )


EQUATION("_growth1")
/*
Size growth of a firm in sector 1.
*/

v[0] = V( "ID1" );				// firm number
v[1] = VS_OBJ_COUNTRY( PARENT, size1, 2, v[0] );
v[2] = VS_OBJ_COUNTRY( PARENT, size1, 1, v[0] );

if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;									// growth is not available

RESULT( v[3] )


EQUATION("_growth2")
/*
Size growth of a firm in sector 2.
*/

v[0] = V( "ID2" );				// firm number
v[1] = VS_OBJ_COUNTRY( PARENT, size2, 2, v[0] );
v[2] = VS_OBJ_COUNTRY( PARENT, size2, 1, v[0] );

if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;									// growth is not available

RESULT( v[3] )


MODELEND




void close_sim(void)
{
	object *cur;

	CYCLES( root, cur, "Country" )													// scan all country objects
		DELETE_COUNTRY( cur );																			// reclaim allocated memory
}


