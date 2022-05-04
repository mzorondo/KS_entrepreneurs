/******************************************************************************

	WORLD (ROOT) OBJECT EQUATIONS
	-----------------------------

	Written by Marcelo C. Pereira, University of Campinas

	Copyright Marcelo C. Pereira
	Distributed under the GNU General Public License

	Equations that are specific to the World (Root) object in
	the K+S LSD model are coded below.

 ******************************************************************************/

#define SFCTHRD 1e-4							// threshold for SFC detection

/*============================== KEY EQUATIONS ===============================*/

/*============================ SUPPORT EQUATIONS =============================*/

EQUATION( "FkW" )
/*
Number of firms in capital-good sectors worldwide
*/

v[0] = 0;										// firm number accumulator
CYCLE( cur, "Country" )							// in all countries
	v[0] += SUMS( cur, "F1" );					// count firms

RESULT( v[0] )


EQUATION( "cCw" )
/*
Planned average unit cost of consumption-goods worldwide
*/

v[1] = v[2] = 0;								// accumulators
CYCLE( cur, "Country" )							// in all countries
{
	v[1] += SUMS( cur, "Q2" );					// planned goods productions
	v[2] += WHTAVES( cur, "c2", "Q2" );			// weighted planned unit cost
}

RESULT( v[1] > 0 ? v[2] / v[1] : CURRENT )


EQUATION( "pKavgW" )
/*
Weighted average price of capital-goods (machines) worldwide
*/

v[1] = v[2] = 0;								// accumulators
CYCLE( cur, "Country" )							// in all countries
{
	v[1] += SUMS( cur, "Q1e" );					// effective machine productions
	v[2] += WHTAVES( cur, "p1avg", "Q1e" );		// weighted price
}

RESULT( v[1] > 0 ? v[2] / v[1] : CURRENT )


EQUATION( "testTBw" )
/*
Test the countries' balances of trade consistency
*/

v[0] = ROUND( SUM( "Xnet" ) / SUM( "GDPnom" ), 0, SFCTHRD );// net exports / GDP

// don't show messages if not called from 'testXXXX' equations
if ( CALLER != NULL && strcmp( NAMES( CALLER ), "Stats" ) == 0 )
{
	LOG( "\n   @ Xnet=%.4g", v[0] );

	if( abs( v[0] > 0 ) )
		 LOG( " TRADE-BAL-NOT-ZERO" );
}

RESULT( v[0] )


EQUATION( "wCavgW" )
/*
Weighted average wage paid in consumption-good sectors worldwide
*/

v[1] = v[2] = 0;								// accumulators
CYCLE( cur, "Country" )							// in all countries
{
	v[1] += SUMS( cur, "L2" );					// labor in consumption sector
	v[2] += WHTAVES( cur, "w2avg", "L2" );		// weighted average wage
}

RESULT( v[1] > 0 ? v[2] / v[1] : CURRENT )


/*========================= INITIALIZATION EQUATION ==========================*/

EQUATION( "initWorld" )
/*
Initialize the K+S world (root) object
*/

PARAMETER;										// execute only once

// initialize each country, accumulating
i = v[1] = v[2] = v[3] = 0;
CYCLE( cur, "Country" )
{
	VS( cur, "initCountry" );

	v[1] += AVELS( cur, "c2", 1 );
	v[2] += AVELS( cur, "p1avg", 1 );
	v[3] += AVELS( cur, "w2avg", 1 );
	++i;
}

// initialize lagged variables depending on countries' initialization
WRITEL( "cCw", v[1] / i, -1 );
WRITEL( "pKavgW", v[2] / i, -1 );
WRITEL( "wCavgW",v[3] / i, -1 );

RESULT( 1 )


/*============================= DUMMY EQUATIONS ==============================*/
