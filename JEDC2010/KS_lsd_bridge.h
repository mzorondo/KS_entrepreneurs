/*======================= K+S INITIALIZATION EQUATIONS =======================*/

EQUATION("init")
/*
Initialize the model, allocating K+S objects for each "Country" object.
*/

CYCLES( root, cur, "Country" )					// scan all country objects
	VS( cur, "initCountry" );					// initialize country

use_nan = true;									// allow "Not a Number" values
fast = true;									// disable verbose logging
ran_gen = 2;									// Mersenne Twister random #s

PARAMETER;										// execute only once

RESULT( 1 )


EQUATION( "initCountry" )
/*
Create the K+S country object and attach (hook) it to the LSD
object containing this variable (that is run only once).
*/

// round some parameters to integer values
WRITE( "agemax", round( V( "agemax" ) ) );
WRITE( "dim_mach", round( V( "dim_mach" ) ) );
WRITE( "K0", round( V( "K0" ) ) );
WRITE( "LS0", round( V( "LS0" ) ) );
WRITE( "N1f", round( V( "N1f" ) ) );

// count objects for firms in sectors 1 and 2
v[0] = v[1] = 0;
CYCLE( cur, "Firm1" )
	v[0]++;
CYCLE( cur, "Firm2" )
	v[1]++;

// make objects numbers and parameters consistent
v[2] = round( V( "N1" ) );
v[3] = round( V( "N2" ) );
WRITE( "N1", v[2] );							// make sure N1/N2 are integers
WRITE( "N2", v[3] );

if ( ( int ) v[3] % ( int ) v[2] != 0 )			// N2 has to be a multiple of N1
{
	if ( ! fast )
		plog( "\n Warning: N2 has to be a multiple of N1, adjusting N2!");
	v[3] -= ( int ) v[3] % ( int ) v[2];		// adjust downward
	WRITE( "N2", v[3] );
}

if( v[2] == 0 )
	WRITE( "N1", v[0] );
else
	if ( v[2] != v[0] )
	{
		if ( ! fast )
			plog( "\n Warning: Firm1 object number being updated!");
		i = 0;
		if( v[2] > v[0] )
			ADDNOBJ( "Firm1", v[2] - v[0] );
		else
			CYCLE_SAFE( cur, "Firm1" )
				if ( ++i > v[2] )
					DELETE( cur );
	}
	
if( v[3] == 0 )
	WRITE( "N2", v[1] );
else
	if ( v[3] != v[1] )
	{
		if ( ! fast )
			plog( "\n Warning: Firm2 object number being updated!");
		i = 0;
		if( v[3] > v[1] )
			ADDNOBJ( "Firm2", v[3] - v[1] );
		else
			CYCLE_SAFE( cur, "Firm2" )
				if ( ++i > v[3] )
					DELETE( cur );
		
	}

// give sequential number to firm objects and force update at t=1
v[0] = v[1] = 1;
v[2] = V( "A0" );

CYCLE( cur, "Firm1" )
{
	WRITES( cur, "ID1", v[0]++ );
	WRITES( cur, "_A1p", v[2] );
	WRITES( cur, "_A1scr", v[2] );
}
CYCLE( cur, "Firm2" )
{
	WRITES( cur, "ID2", v[1]++ );
	WRITES( cur, "_A2scr", v[2] );
	WRITELS( cur, "_A2", 0, -1 );
	WRITELS( cur, "_d_A2", 0, -1 );
	WRITELS( cur, "_Pi2", 0, -1 );
	WRITELS( cur, "_f2", 0, -1 );
	WRITELS( cur, "_p2", 0, -1 );
}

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
WRITE_COUNTRY( flagSCRAP, V( "flagSCRAP" ) );
WRITE_COUNTRY( flagMuStick, V( "flagMuStick" ) );
WRITE_COUNTRY( flagLBU, V( "flagLBU" ) );
WRITE_COUNTRY( flagFeedLaborMkt, V( "flagFeedLaborMkt" ) );
WRITE_COUNTRY( flagHeterWage, V( "flagHeterWage" ) );

// set K+S country parameters
WRITE_COUNTRY( T, max_step );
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
WRITE_COUNTRY( exit1, V( "exit1" ) );
WRITE_COUNTRY( nexit1, V( "nexit1" ) );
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
WRITE_COUNTRY( Crec, V( "Crec" ) );
WRITE_COUNTRY( short1max, V( "short1max" ) );
WRITE_COUNTRY( sigmaA2, V( "sigmaA2" ) );
WRITE_COUNTRY( alpha1A2, V( "alpha1A2" ) );
WRITE_COUNTRY( alpha2A2, V( "alpha2A2" ) );
WRITE_COUNTRY( beta1A2, V( "beta1A2" ) );

// reset K+S internal counters
WRITE_COUNTRY( num, 100 );
WRITE_COUNTRY( contQI, 0 );
WRITE_COUNTRY( contalfasup, 0 );
WRITE_COUNTRY( contQtot1, 0 );
WRITE_COUNTRY( contINN, 0 );
WRITE_COUNTRY( contIMM, 0 );
WRITE_COUNTRY( contfront, 0 );
WRITE_COUNTRY( contfront2, 0 );
WRITE_COUNTRY( contA1entry, 0 );
WRITE_COUNTRY( contA1front, 0 );
WRITE_COUNTRY( contFE, 0 );
WRITE_COUNTRY( DebonGDPm1, 0 );
WRITE_COUNTRY( DebonGDPm2, 0 );
WRITE_COUNTRY( contSI, 0 );
WRITE_COUNTRY( contMONOP, 0 );
WRITE_COUNTRY( contcpi1, 0 );
WRITE_COUNTRY( contppi1, 0 );
WRITE_COUNTRY( contCC, 0 );
WRITE_COUNTRY( contIMMnaz, 0 );
WRITE_COUNTRY( contIMMfor, 0 );

// initialize derived variables and seed random number generator
EXEC_COUNTRY( INITIALIZE );

// initialize LSD labor market
V( "initLaborMkt" );


PARAMETER;										// execute only once per country

RESULT( 1 )


/*===================== K+S CODE FLOW CONTROL EQUATIONS ======================*/

EQUATION( "runCountry" )
/*
Execute the time step for all existing countries
*/

CYCLE( cur, "Country" )
	VS( cur, "timeStep" );

RESULT( t )


EQUATION( "timeStep" )
/*
Execute one timestep of K+S code
This equation replicate the main loop of original K+S code
*/

WRITE_COUNTRY( t, t );							// synchro K+S time with LSD

// the update of K+S variables was postponed to allow for consistency in LSD
// when retrieving lagged variables (was at the end of the loop before)
if ( t > 1 )
{
	EXEC_COUNTRY( UPDATE );						// update last period variables
	EXEC_COUNTRY( OVERBOOST );					// disable search of old tech.
}

// sector 2 firms receive machines ordered last period, scrap old machines and
// update productivity, cost, debt and net worth structures (including exits)
EXEC_COUNTRY( MACH );

// sector 1 firms prepare machine brochure and sector 2 firms choose suppliers
EXEC_COUNTRY( BROCHURE ); 

// define expected demand, desired and effective production and capital, labor 
// demand and investiment required for sector 2 firms
EXEC_COUNTRY( INVEST );

// sector 1 machine production, capital and investment required (including exit)
// and total unbounded labor demand
EXEC_COUNTRY( PRODMACH );

// adjust labor demand, investment and production in all sectors according to 
// the effective labor available to firms
EXEC_COUNTRY( LABOR );

// inject all required variables generated by LSD labor market
V( "feedLaborMkt" );

// adjust number of machines (capital stock) in sector 2 according to the labor
// adjusted investment and capital
EXEC_COUNTRY( ADJMACH );

// sector 2 firms competitivity & market shares (replicator)
EXEC_COUNTRY( COMPET2 );

// determine profits, net worth, cash flow, consumption, cpi, inventories
// (also exit firms for financial reason)
EXEC_COUNTRY( PROFIT );

// update aggregated variables
EXEC_COUNTRY( MACRO );

// Entry & Exit
EXEC_COUNTRY( ENTRYEXIT );	

// do technical change according to the regime
switch ( ( int ) V( "flagTCGEN") )
{
	case 1:
		EXEC_COUNTRY( TECHANGEX );	// Technical change exogenous
		break;
	case 2:
		EXEC_COUNTRY( TECHANGEND );  // Technical change endogenous
		break;
}

// adjust productivity according to learning-by-using (sector 2 only)
EXEC_COUNTRY( LEARNINGBYUSING );		

/* ---------------------------- do support tasks ---------------------------- */

// set initial references
if ( t == 1 ) 
{
	WRITE_COUNTRY( Y0, V_COUNTRY( Y ) );
	WRITE_COUNTRY( Am0, V_O_COUNTRY( Am, 1 ) );
	WRITE_COUNTRY( LD0, V_COUNTRY( LD ) );
	WRITE_COUNTRY( Pi20, V_COUNTRY( Pitot2 ) );
	WRITE_COUNTRY( Pi10, V_COUNTRY( Pitot1 ) );
}

// record maximum Bernulli parameter (technical change process)
if ( V_COUNTRY( parbertot ) > V_COUNTRY( parbermax ) )	// innovation parameter
{
	WRITE_COUNTRY( parbermax, V_COUNTRY( parbertot ) );
	WRITE_COUNTRY( tbermax, t );
}
if ( V_COUNTRY( parbertot1 ) > V_COUNTRY( parbermax1 ) )// imitation parameter
{
	WRITE_COUNTRY( parbermax1, V_COUNTRY( parbertot1 ) );
	WRITE_COUNTRY( tbermax1, t );
}

RESULT( t )


/*=========== BRIDGES TO EXISTING VARIABLES IN K+S (MACRO LEVEL) =============*/

EQUATION( "GDP" )
/*
Gross Domestic Product (expenditure approach).
*/
v[0] = V_O_COUNTRY( GDP, 1 );
v[1] = V( "Creal" );
v[2] = V( "Ir" );
v[3] = V( "dNtot" );
v[4] = V_COUNTRY( flagEXTRA );

if ( round( v[0] ) != round( v[1] + v[2] + v[3] ) && v[4] != 1 )
	plog("\n Error: national accounting not consistent!");
RESULT( v[0] )

EQUATION( "diff_GDP" )
/*
Gross Domestic Product growth (expenditure  approach).
*/
v[0] = V_O_COUNTRY( GDP, 1 );
v[1] = V_O_COUNTRY( GDP, 2 );

if ( v[0] > 0 && v[1] > 0 )
	v[0] = log( v[0] ) - log( v[1] );
else
	v[0] = 0.0;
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

EQUATION( "Cons" )
/*
Nominal aggregated Consumption.
*/
RESULT( V_COUNTRY( Cons ) )

EQUATION( "Cpast" )
/*
Residual Consumption from previous period.
*/
RESULT( V_COUNTRY( Cpast ) )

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

EQUATION( "Scons" )
/*
Accumulated consumers savings (unfulfilled consumption).
*/
RESULT( V_COUNTRY( Scons ) )

EQUATION( "D1tot" )
/*
Total Demand for sector 1.
*/
RESULT( V_COUNTRY( D1tot ) )

EQUATION( "D2tot" )
/*
Total Demand for sector 2.
*/
RESULT( V_COUNTRY( D2tot ) )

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

EQUATION( "Stot1" )
/*
Total sales of sector 1.
*/
RESULT( V_COUNTRY( Stot1 ) )

EQUATION( "Stot2" )
/*
Total sales of sector 2.
*/
RESULT( V_COUNTRY( Stot2 ) )

EQUATION( "Divtot" )
/*
Total dividends paid by firms.
*/
RESULT( V_O_COUNTRY( Divtot, 1 ) )

EQUATION( "ppi" )
/*
Production Price Index.
*/
RESULT( V_O_COUNTRY( ppi, 1 ) )

EQUATION( "cpi" )
/*
Consumption Price Index.
*/
RESULT( V_O_COUNTRY( cpi, 1 ) )

EQUATION( "diff_cpi" )
/*
CPI first difference (in log).
*/
RESULT( V_O_COUNTRY( diff_cpi, 1 ) )

EQUATION( "d_cpi" )
/*
Consumption Price Index rate of change (bounded)
*/
RESULT( V_COUNTRY( d_cpi ) )

EQUATION( "Am" )
/*
Average productivity.
*/
RESULT( V_O_COUNTRY( Am, 1 ) )

EQUATION( "A_sd" )
/*
Standard deviation of productivity in sector 2.
*/
RESULT( V_COUNTRY( A_sd ) )

EQUATION( "d_Am" )
/*
Average productivity rate of change (bounded)
*/
RESULT( V_COUNTRY( d_Am ) )

EQUATION( "Inntot2" )
/*
Percentage of firms that succesfully innovate in sector 1
*/
RESULT( V_COUNTRY( Inntot2 ) )

EQUATION( "Immtot2" )
/*
Percentage of firms that succesfully imitate in sector 1
*/
RESULT( V_COUNTRY( Immtot2 ) )

EQUATION( "agetop" )
/*
Maximum age of a machine in use in sector 2
*/
RESULT( V_COUNTRY( agetop ) )

EQUATION( "ageavg" )
/*
Average age of machines in use in sector 2
*/
RESULT( V_COUNTRY( ageavg ) )

EQUATION( "G" )
/*
Government expenditure (exogenous demand).
*/
RESULT( V_O_COUNTRY( G, 1 ) )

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

EQUATION( "Mutot" )
/*
Average Markup of sector 2.
*/
RESULT( V_COUNTRY( Mutot ) )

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

EQUATION( "LD" )
/*
Labor aggregated Demand.
*/
RESULT( V_COUNTRY( LD ) )

EQUATION( "LS" )
/*
Labor supply
*/
RESULT( V_COUNTRY( LS ) )

EQUATION( "LD1tot" )
/*
Final labor demand for sector 1 (after shortages).
Does not include demand for R&D labor.
*/
RESULT( V_COUNTRY( LD1tot ) )

EQUATION( "LD1rdtot" )
/*
Final R&D labor demand for sector 1.
*/
RESULT( V_COUNTRY( LD1rdtot ) )

EQUATION( "LD2tot" )
/*
Final labor demand for sector 2 (after shortages).
*/
RESULT( V_COUNTRY( LD2tot ) )

EQUATION( "LD1dtot" )
/*
Desired labor demand for sector 1 (before shortages).
*/
RESULT( V_COUNTRY( LD1dtot ) )

EQUATION( "LD2dtot" )
/*
Desired labor demand for sector 2 (before shortages).
*/
RESULT( V_COUNTRY( LD2dtot ) )

EQUATION( "fires1tot" )
/*
Number of fires in sector 1.
*/
RESULT( V_COUNTRY( fires1tot ) )

EQUATION( "fires2tot" )
/*
Number of fires in sector 2.
*/
RESULT( V_COUNTRY( fires2tot ) )

EQUATION( "hires1tot" )
/*
Number of hires in sector 1.
*/
RESULT( V_COUNTRY( hires1tot ) )

EQUATION( "hires2tot" )
/*
Number of hires in sector 2.
*/
RESULT( V_COUNTRY( hires2tot ) )

EQUATION( "Lentry1" )
/*
Entry rate of labor (hires over labor employed) in sector 1.
*/
RESULT( V_COUNTRY( Lentry1 ) )

EQUATION( "Lentry2" )
/*
Entry rate of labor (hires over labor employed) in sector 2.
*/
RESULT( V_COUNTRY( Lentry2 ) )

EQUATION( "Lexit1" )
/*
Exit rate of labor (fires over labor employed) in sector 1.
*/
RESULT( V_COUNTRY( Lexit1 ) )

EQUATION( "Lexit2" )
/*
Exit rate of labor (fires over labor employed) in sector 2.
*/
RESULT( V_COUNTRY( Lexit2 ) )

EQUATION( "Lvacan1" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 1.
*/
RESULT( V_COUNTRY( Lvacan1 ) )

EQUATION( "Lvacan2" )
/*
Vacancy rate of labor (unfilled positions over labor employed) in sector 2.
*/
RESULT( V_COUNTRY( Lvacan2 ) )

EQUATION( "U" )
/*
Unemployment rate.
*/
RESULT( V_O_COUNTRY( U, 1 ) )

EQUATION( "d_U" )
/*
Unemployment rate change rate (bounded)
*/
RESULT( V_COUNTRY( d_U ) )

EQUATION( "Ushort" )
/*
Short term (1 period) unemployment rate.
*/
RESULT( V_COUNTRY( Ushort ) )

EQUATION( "w" )
/*
Average nominal wage.
*/
RESULT( V_O_COUNTRY( w, 2 ) )

EQUATION( "dw" )
/*
Nominal general wage increase in period.
*/
RESULT( V_COUNTRY( dw ) )

EQUATION( "diff_w" )
/*
Average nominal wage first difference (in log).
*/
RESULT( V_O_COUNTRY( diff_w, 2 ) )

EQUATION( "rw" )
/*
Average real wage.
*/
RESULT( V_COUNTRY( rw ) )

EQUATION( "wSD" )
/*
Log wages standard deviation.
*/
RESULT( V_COUNTRY( wSD ) )

EQUATION( "tenure" )
/*
Average worker tenure in current job.
*/
RESULT( V_COUNTRY( tenure ) )


/*============ BRIDGES TO EXISTING VARIABLES IN K+S (FIRM LEVEL) =============*/

EQUATION( "_A1p" )
/*
Productivity of a firm in sector 1.
*/
RESULT( VS_O_COUNTRY( PARENT, A1p, V( "ID1" ) ) )

EQUATION( "_A2" )
/*
Productivity of a firm in sector 2.
*/
v[0] = V( "ID2" );
if ( VS_O_COUNTRY( PARENT, Ke, v[0] ) == 0 )
	v[1] = VS_O_COUNTRY( PARENT, A2, v[0] );
else
	v[1] = NAN;
RESULT( v[1] )

EQUATION( "_A1scr" )
/*
Normalized productivity of a firm in sector 1.
*/
v[0] = V( "ID1" );				// firm number
v[1] = VS_O_COUNTRY( PARENT, nclient, 1, v[0] );
v[2] = VS_O_COUNTRY( PARENT, W1, 1, v[0] );
v[3] = VS_O_COUNTRY( PARENT, A1p, v[0] );
v[4] = VS_COUNTRY( PARENT, A_mi );
if ( v[1] >= 1 && v[2] > 0 && v[3] > 0 && ! NAMESPACE isinf( v[4] ) )
	v[5] = log( v[3] ) - v[4];
else
	v[5] = NAN;
RESULT( v[5] )

EQUATION( "_A2scr" )
/*
Normalized productivity of a firm in sector 2.
*/
v[0] = V( "ID2" );
v[1] = VS_O_COUNTRY( PARENT, f2, 1, v[0] );
v[2] = VS_COUNTRY( PARENT, exit2 );
v[3] = VS_O_COUNTRY( PARENT, W2, 1, v[0] );
v[4] = VS_O_COUNTRY( PARENT, Ke, v[0] );
v[5] = VS_O_COUNTRY( PARENT, A2, v[0] );
v[6] = VS_COUNTRY( PARENT, A_mi );
if ( v[1] >= v[2] && v[3] > 0 && v[4] == 0 && v[5] > 0 && ! NAMESPACE isinf( v[6] ) )
	v[7] = log( v[5] ) - v[6];
else
	v[7] = NAN;
RESULT( v[7] )

EQUATION( "_size1" )
/*
Size of a firm (output) in sector 1.
*/
RESULT( VS_O_COUNTRY( PARENT, size1, 1, V( "ID1" ) ) )

EQUATION( "_size2" )
/*
Size of a firm (output) in sector 2.
*/
RESULT( VS_O_COUNTRY( PARENT, size2, 1, V( "ID2" ) ) )

EQUATION( "_S1" )
/*
Sales of a firm in sector 1.
*/
RESULT( VS_O_COUNTRY( PARENT, S1, 1, V( "ID1" ) ) )

EQUATION( "_S2" )
/*
Sales of a firm in sector 2.
*/
RESULT( VS_O_COUNTRY( PARENT, S2, 1, V( "ID2" ) ) )

EQUATION( "_growth1" )
/*
Size growth (output) of a firm in sector 1.
*/
v[0] = V( "ID1" );
v[1] = VS_O_COUNTRY( PARENT, size1, 2, v[0] );
v[2] = VS_O_COUNTRY( PARENT, size1, 1, v[0] );
if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;
RESULT( v[3] )

EQUATION( "_growth2" )
/*
Size growth (output) of a firm in sector 2.
*/
v[0] = V( "ID2" );
v[1] = VS_O_COUNTRY( PARENT, size2, 2, v[0] );
v[2] = VS_O_COUNTRY( PARENT, size2, 1, v[0] );
if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;
RESULT( v[3] )

EQUATION( "_growthS1" )
/*
Growth of sales of a firm in sector 1.
*/
v[0] = V( "ID1" );
v[1] = VS_O_COUNTRY( PARENT, S1, 2, v[0] );
v[2] = VS_O_COUNTRY( PARENT, S1, 1, v[0] );
if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;
RESULT( v[3] )

EQUATION( "_growthS2" )
/*
Growth of sales of a firm in sector 2.
*/
v[0] = V( "ID2" );
v[1] = VS_O_COUNTRY( PARENT, S2, 2, v[0] );
v[2] = VS_O_COUNTRY( PARENT, S2, 1, v[0] );
if ( v[1] > 0 && v[2] > 0 )
	v[3] = log( v[2] ) - log( v[1] );
else
	v[3] = NAN;
RESULT( v[3] )

EQUATION( "_ind_ee2" )
/*
Indicates entry in market this period (=1) or not (=0) in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, ind_ee2, V( "ID2" ) ) )

EQUATION( "_mu2" )
/*
Mark-up of a firm in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, mu2, 1, V( "ID2" ) ) )

EQUATION( "_f2" )
/*
Market share of a firm in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, f2, 1, V( "ID2" ) ) )

EQUATION( "_p2" )
/*
Price of goods from a firm in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, p2, 1, V( "ID2" ) ) )

EQUATION( "_Pi2" )
/*
Profits of a firm in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, Pi2, V( "ID2" ) ) )

EQUATION( "_Q2" )
/*
Effective production volume for a firm in sector 2 (after labor & financial constraints)
*/
RESULT( VS_O_COUNTRY( PARENT, Q2, 1, V( "ID2" ) ) )

EQUATION( "_Qd2" )
/*
Desired production volume for a firm in sector 2 (after financial constraint)
*/
RESULT( VS_O_COUNTRY( PARENT, Qd2, V( "ID2" ) ) )

EQUATION( "_Qf2" )
/*
Production volume restriction before financial constraint for a firm in sector 2
*/
RESULT( VS_O_COUNTRY( PARENT, Qd, V( "ID2" ) ) )

EQUATION( "_fornit" )
/*
Machine supplier for a firm in sector 2 during the period
If no supplier is defined yet, select a random one and update K+S
*/
j = V( "ID2" );
i = VS_O_COUNTRY( PARENT, fornit, j );
if ( i < 1 || i > VS_COUNTRY( PARENT, N1 ) )
{	
	i = int( RND * 10000 ) % int( VS_COUNTRY( PARENT, N1 ) ) + 1 ;
	WRITES_O_COUNTRY( PARENT, fornit, i, j );
	WRITES_O_COUNTRY( PARENT, Match, 1, j, i );
}
RESULT( i )