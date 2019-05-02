/******************************************************************************

	TEST EQUATIONS
	--------------

	Equations that are not required for the model to run but can be used for
	testing, in-depth consistency analysis, and debugging.
 
 ******************************************************************************/

#define TEST1FILE "firms1.csv"					// names of test files on disk
#define TEST2FILE "firms2.csv"

#define TOL	0.1

/*========================= COUNTRY-LEVEL TESTS ==============================*/

EQUATION( "testCountry" )
/*
Print detailed statistics of country macro (!=0 if error is found)
Set the time range in 'testCtIni' and 'testCtEnd'
*/

if ( t == 1 )
	PLOG( "\n Optional statistics being computed in object 'Stats'" );

v[1] = V( "testCtIni" );
v[2] = V( "testCtEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

h = v[3] = 1 + v[2] - v[1];						// number of periods

if ( t == v[1] )
	LOG( "\n @@@ TESTING OF COUNTRY MACRO STARTED" );

v[0] = 0;										// error flag

double A = VS( PARENT, "A" );
double C = VS( PARENT, "C" );
double Cr = VS( PARENT, "Cr" );
double Deb = VS( PARENT, "Deb" );
double Def = VS( PARENT, "Def" );
double G = VS( PARENT, "G" );
double GDP = VS( PARENT, "GDP" );
double GDPnom = VS( PARENT, "GDPnom" );
double I = VS( PARENT, "I" );
double Ir = VS( PARENT, "Ir" );
double N = VS( PARENT, "N" );
double Sav = VS( PARENT, "Sav" );
double SavAcc = VS( PARENT, "SavAcc" );
double Tax = VS( PARENT, "Tax" );
double cEntry = VS( PARENT, "cEntry" );
double cExit = VS( PARENT, "cExit" );
double dA = VS( PARENT, "dA" );
double dGDP = VS( PARENT, "dGDP" );
double dN = VS( PARENT, "dN" );
double entryExit = VS( PARENT, "entryExit" );

double PPI = VS( CAPSECL1, "PPI" );
double A1 = VS( CAPSECL1, "A1" );
double Q1e = VS( CAPSECL1, "Q1e" );

double CPI = VS( CONSECL1, "CPI" );
double A2 = VS( CONSECL1, "A2" );
double Q2e = VS( CONSECL1, "Q2e" );

double GDI = VS( MACSTAL1, "GDI" );

double nonNeg[ ] = { G, I, Ir, N, Sav, SavAcc, Tax, cEntry, cExit };
double posit[ ] = { A, C, Cr, GDP, GDPnom, PPI, A1, Q1e, CPI, A2, Q2e, GDI };
double finite[ ] = { dA, dGDP, dN };

dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
all.insert( all.end( ), posit, END_ARR( posit ) );
all.insert( all.end( ), finite, END_ARR( finite ) );

// national accounting
LOG( "\n  @@ (t=%d) dA=%.2g dGDP=%.2g C=%.2g I=%.2g G=%.2g dN=%.2g Tax=%.2g", t, 
	  dA, dGDP, C / GDP, I / GDP, G / GDP, dN / GDP, Tax / GDP );

for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
	if ( nonNeg[ i ] < 0 )
{
	LOG( " NEGATIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 1;
}
	
for ( i = 0; i < LEN_ARR( posit ); ++i )
	if ( posit[ i ] <= 0 )
{
	LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 101;
}

for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
	if ( ! isfinite( *it ) )
{
	LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
	v[0] = - ( it - all.begin( ) ) - 201;
}
	
if ( A <= 0 || dA < 0 )
{
	LOG( " INVALID-PRODUCTIVITY" );
	v[0] = 1;
}

if ( A < min( A1, A2 ) || A > max( A1, A2 ) )
{
	LOG( " INCONSISTENT-PRODUCTIVITY" );
	v[0] = 2;
}

if ( GDP > ( 1 + TOL ) * ( C + I + G + dN ) / CPI ||
	 GDP < ( 1 - TOL ) * ( C + I + G + dN ) / CPI )
{
	LOG( " INCONSISTENT-GDP" );
	v[0] = 3;
}

if ( GDPnom > ( 1 + TOL ) * ( Q1e * PPI + Q2e * CPI ) ||
	 GDPnom < ( 1 - TOL ) * ( Q1e * PPI + Q2e * CPI ) )
{
	LOG( " INCONSISTENT-GDPnom" );
	v[0] = 4;
}

if ( GDP > ( 1 + TOL ) * GDI ||
	 GDP < ( 1 - TOL ) * GDI )
{
	LOG( " INCONSISTENT-GDI" );
	v[0] = 5;
}

// forced savings, public debt, firms equity and dynamics
LOG( "\n   @ Sav=%.2g Def=%.2g Deb=%.2g cEntry=%.2g cExit=%.2g entryExit=%g", 
	  Sav / GDP, Def / GDP, Deb / GDP, cEntry / GDP, cExit / GDP, entryExit );

if ( Sav / GDP > 0.2 )
{
	LOG( " HIGH-SAVINGS" );
	v[0] = 6;
}

if ( cEntry / GDP > 0.1 )
{
	LOG( " HIGH-EQUITY" );
	v[0] = 7;
}

if ( Deb / GDP > 10 )
{
	LOG( " EXPLOSIVE-DEBT" );
	v[0] = 8;
}

if ( t == v[2] )
	LOG( "\n @@@ TESTING OF COUNTRY MACRO FINISHED" );

RESULT( v[0] )


/*========================== SECTOR-LEVEL TESTS ==============================*/

EQUATION( "testFin" )
/*
Print detailed statistics of financial sector (!=0 if error is found)
Set the time range in 'testFtIni' and 'testFtEnd'
*/

v[1] = V( "testFtIni" );
v[2] = V( "testFtEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

h = v[3] = 1 + v[2] - v[1];						// number of periods

if ( t == v[1] )
	LOG( "\n $$$$ TESTING OF FINANCIAL SECTOR STARTED" );

// scan banks for severe problems
k = v[0] = 0;									// bank accumulator and error flag
v[4] = v[5] = v[6] = v[7] = 0;					// accumulators
objVecT TCerr;									// vector to save TC error banks

CYCLES( FINSECL1, cur, "Bank" )
{
	v[4] += COUNTS( cur, "Cli1" );
	v[5] += COUNTS( cur, "Cli2" );
	v[6] += VS( cur, "_Cl" );
	v[7] += VS( cur, "_fB" );
	
	if ( VS( cur, "_TC" ) < VS( cur, "_TC1free" ) + VS( cur, "_TC2free" ) )
		TCerr.push_back( cur );
	
	++k;
}

double Cl = VS( FINSECL1, "Cl" );
double Depo = VS( FINSECL1, "Depo" );
double DivB = VS( FINSECL1, "DivB" );
double Gbail = VS( FINSECL1, "Gbail" );
double NWb = VS( FINSECL1, "NWb" );
double phi = VS( FINSECL1, "phi" );
double r = VS( FINSECL1, "r" );
double rDeb = VS( FINSECL1, "rDeb" );
double rRes = VS( FINSECL1, "rRes" );
double rD = VS( FINSECL1, "rD" );

double TC = VS( MACSTAL1, "TC" );
double Bda = VS( SECSTAL1, "Bda" );
double Bfail = VS( SECSTAL1, "Bfail" );
double BadDeb = VS( SECSTAL1, "BadDeb" );
double HHb = VS( SECSTAL1, "HHb" );
double HPb = VS( SECSTAL1, "HPb" );
double Loans = VS( SECSTAL1, "Loans" );
double PiB = VS( SECSTAL1, "PiB" );

double SavAcc = VS( PARENT, "SavAcc" );

double F1 = VS( CAPSECL1, "F1" );
double NW1 = VS( CAPSECL1, "NW1" );

double F2 = VS( CONSECL1, "F2" );
double NW2 = VS( CONSECL1, "NW2" );

double nonNeg[ ] = { Depo, DivB, Gbail, phi, rRes, Bda, Bfail, BadDeb, HHb, 
					 HPb, Loans, SavAcc, NW1, NW2 };
double posit[ ] = { Cl, r, rDeb, F1, F2 };
double finite[ ] = { TC, PiB, NW1, NW2 };

dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
all.insert( all.end( ), posit, END_ARR( posit ) );
all.insert( all.end( ), finite, END_ARR( finite ) );

// bank customers and crisis/bail-outs
LOG( "\n  $$$ (t=%d) #Bank=%d #Client1=%g #Client2=%g Bfail=%g Gbail=%.3g phi=%.2g", 
	 t, k, v[4], v[5], Bfail, Gbail, phi );
	 
for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
	if ( nonNeg[ i ] < 0 )
{
	LOG( " NEGATIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 1;
}
	
for ( i = 0; i < LEN_ARR( posit ); ++i )
	if ( posit[ i ] <= 0 )
{
	LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 101;
}

for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
	if ( ! isfinite( *it ) )
{
	LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
	v[0] = - ( it - all.begin( ) ) - 201;
}

if ( F1 != v[4] )
{
	LOG( " INCONSISTENT-CLIENT1" );
	v[0] = 1;
}

if ( F2 != v[5] )
{
	LOG( " INCONSISTENT-CLIENT2" );
	v[0] = 2;
}

if ( F1 + F2 != Cl || v[6] != Cl )
{
	LOG( " INCONSISTENT-CLIENT" );
	v[0] = 3;
}

if ( v[7] < 0.99 || v[7] > 1.01 )
{
	LOG( " INCONSISTENT-SHARES" );
	v[0] = 4;
}

if ( phi >= 1 )
{
	LOG( " INCONSISTENT-PHI" );
	v[0] = 5;
}

// interest rat structure and bank assets and liabilities
LOG( "\n   $$ r=%.2g rDeb=%.2g rRes=%.2g Depo=%.3g Loans=%.3g", 
	 r, rDeb, rRes, Depo, Loans );

if ( rD > r || rRes > r || rDeb < r || rD > rRes || rRes > rDeb )
{
	LOG( " INCONSISTENT-INTEREST-STRUCTURE" );
	v[0] = 6;
}

if ( Depo > NW1 + NW2 + SavAcc )
{
	LOG( " INCONSISTENT-DEPOSITS" );
	v[0] = 7;
}

// banks cash-flow
LOG( "\n   $$ TC=%.3g BadDeb=%.3g PiB=%.3g NWb=%.3g", 
	 TC, BadDeb, PiB, NWb );
	
if ( TC < -1 )
{
	LOG( " NEGATIVE-TOTAL-CREDIT" );
	v[0] = 8;
}

if ( TCerr.size( ) > 0 )
{
	LOG( " INCONSISTENT-TC-FREE(%d)", ( int ) TCerr.size( ) );
	v[0] = 9;
}

if ( t == v[2] )
	LOG( "\n $$$$ TESTING OF FINANCIAL SECTOR FINISHED" );

RESULT( v[0] )


EQUATION( "testLabor" )
/*
Print detailed statistics of the labor supply (!=0 if error is found)
Set the time range in 'testLtIni' and 'testLtEnd'
*/

v[1] = V( "testLtIni" );
v[2] = V( "testLtEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

h = v[3] = 1 + v[2] - v[1];						// number of periods

if ( t == v[1] )
	LOG( "\n +++ TESTING OF LABOR SUPPLY STARTED" );

// scan workers for severe problems
int Tr = VS( LABSUPL1, "Tr" );					// time for retirement
double Lscale = VS( LABSUPL1, "Lscale" );		// labor scaling factor
double tauT = VS( LABSUPL1, "tauT" );			// tenure skills acc. factor
double wMinPol = VS( LABSUPL1, "wMinPol" );		// minimum wage
double wU = VS( LABSUPL1, "wU" );				// unemployment benefit
k = v[0] = 0;									// worker accumulator and error flag
v[4] = v[5] = v[6] = v[7] = v[8] = v[10] = 0;	// accumulators
objVecT Qerr, ageErr, hirErr, srchErr, wzErr, 
		wlErr, sTerr, VintErr;					// vectors to save error workers

CYCLES( LABSUPL1, cur, "Worker" )
{
	v[4] += VS( cur, "_Qp" );
	v[5] += VS( cur, "_Q" );
	v[6] += VS( cur, "_w" );
	
	if ( VS( cur, "_employed" ) > 0 )
	{
		if ( HOOKS( cur, FWRK ) == NULL )
			++v[7];
		else
		{
			++v[8];
			
			if ( HOOKS( cur, VWRK ) != NULL && 
				 HOOKS( cur, FWRK )->up != HOOKS( cur, VWRK )->up->up )
				VintErr.push_back( cur );
		}
	}
	
	if ( VS( cur, "_employed" ) == 2 && VS( cur, "_Qp" ) <= 0 )
		Qerr.push_back( cur );
	
	if ( Tr > 0 && VS( cur, "_age" ) > Tr )
		ageErr.push_back( cur );
	
	if ( VS( cur, "_sT" ) > pow( 1 + tauT, VS( cur, "_age" ) + 1 ) )
		sTerr.push_back( cur );
	
	if ( VS( cur, "_Te" ) > 0 && VS( cur, "_employed" ) == 0 )
		hirErr.push_back( cur );
	
	if ( VS( cur, "_searchProb" ) <= 0 )
		srchErr.push_back( cur );
	
	if ( VS( cur, "_w" ) <= 0 || VS( cur, "_wR" ) <= 0 || 
		 VS( cur, "_wReal" ) <= 0 || VS( cur, "_wRes" ) <= 0 || 
		 VS( cur, "_wS" ) <= 0 )
		wzErr.push_back( cur );
	
	if ( ( VS( cur, "_employed" ) && VS( cur, "_w" ) < wMinPol ) || 
		 VS( cur, "_w" ) < wU )
		wlErr.push_back( cur );
	
	++k;
}

// count worker bridge objects in both sectors
v[9] = COUNTS( CAPSECL1, "Wrk1" );
CYCLES( CONSECL1, cur, "Firm2" )
	v[10] += COUNTS( cur, "Wrk2" );
		
double Gtrain = VS( LABSUPL1, "Gtrain" );
double L = VS( LABSUPL1, "L" );
double Ls = VS( LABSUPL1, "Ls" );
double Ltrain = VS( LABSUPL1, "Ltrain" );
double Ue = VS( LABSUPL1, "Ue" );
double Us = VS( LABSUPL1, "Us" );
double U = VS( LABSUPL1, "U" );
double TeAvg = VS( LABSUPL1, "TeAvg" );
double applAvg = VS( LABSUPL1, "applAvg" );
double dUe = VS( LABSUPL1, "dUe" );
double quits = VS( LABSUPL1, "quits" );
double retires = VS( LABSUPL1, "retires" );
double sAvg = VS( LABSUPL1, "sAvg" );
double sTavg = VS( LABSUPL1, "sTavg" );
double sTmax = VS( LABSUPL1, "sTmax" );
double sTmin = VS( LABSUPL1, "sTmin" );
double sTsd = VS( LABSUPL1, "sTsd" );
double sVavg = VS( LABSUPL1, "sVavg" );
double sVsd = VS( LABSUPL1, "sVsd" );
double searchProb = VS( LABSUPL1, "searchProb" );
double wAvg = VS( LABSUPL1, "wAvg" );
double wAvgEmp = VS( LABSUPL1, "wAvgEmp" );
double wCent = VS( LABSUPL1, "wCent" );
double wLogSDemp = VS( LABSUPL1, "wLogSDemp" );

double TuAvg = VS( LABSTAL1, "TuAvg" );
double Vac = VS( LABSTAL1, "V" );
double part = VS( LABSTAL1, "part" );
double wAvgReal = VS( LABSTAL1, "wAvgReal" );
double wGini = VS( LABSTAL1, "wGini" );
double wLogSD = VS( LABSTAL1, "wLogSD" );
double wMax = VS( LABSTAL1, "wMax" );
double wMin = VS( LABSTAL1, "wMin" );
double wrAvg = VS( LABSTAL1, "wrAvg" );
double wrLogSD = VS( LABSTAL1, "wrLogSD" );
double wsAvg = VS( LABSTAL1, "wsAvg" );
double wsLogSD = VS( LABSTAL1, "wsLogSD" );

double L1 = VS( CAPSECL1, "L1" );
double W1 = VS( CAPSECL1, "W1" );
double L2 = VS( CONSECL1, "L2" );		// total workers before firm exits
double Q2e = VS( CONSECL1, "Q2e" );
double W2 = VS( CONSECL1, "W2" );
double w2oMax = VS( CONSECL1, "w2oMax" );
double w2oMin = VS( CONSECL1, "w2oMin" );

v[11] = SUMS( CONSECL1, "_L2" );		// total workers after firm exits

double nonNeg[ ] = { Gtrain, Ltrain, TeAvg, U, Ue, Us, quits, retires, sTsd, 
					 sVsd, wAvg, wLogSDemp, wMinPol, wU, Vac, wLogSD, wMax, 
					 wMin, wrLogSD, wsLogSD, L1, W1, L2, Q2e, W2, TuAvg };
double posit[ ] = { L, Ls, applAvg, sAvg, sTavg, sTmax, sTmin, sVavg, 
					searchProb, wAvgEmp, wCent, part, w2oMax, w2oMin, wAvgReal, 
					wGini, wrAvg, wsAvg };
double finite[ ] = { dUe };

dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
all.insert( all.end( ), posit, END_ARR( posit ) );
all.insert( all.end( ), finite, END_ARR( finite ) );

// employment summary
LOG( "\n  ++ (t=%d) Ls=%g L=%g Ltrain=%g V=%.2g U=%.2g Us=%.2g Ue=%.2g dUe=%.2g", 
	 t, Ls, L, Ltrain, Vac, U, Us, Ue, dUe );
	 
for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
	if ( nonNeg[ i ] < 0 )
{
	LOG( " NEGATIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 1;
}
	
for ( i = 0; i < LEN_ARR( posit ); ++i )
	if ( posit[ i ] <= 0 )
{
	LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 101;
}

for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
	if ( ! isfinite( *it ) )
{
	LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
	v[0] = - ( it - all.begin( ) ) - 201;
}

if ( Ls < L || Ls < Ltrain )
{
	LOG( " INCONSISTENT-LABOR" );
	v[0] = 1;
}

if ( L1 != v[7] * Lscale || L1 != v[9] * Lscale )
{
	LOG( " INCONSISTENT-LABOR-S1" );
	v[0] = 2;
}

if ( L2 < v[8] * Lscale || v[8] != v[10] || v[11] != v[10] * Lscale )
{
	LOG( " INCONSISTENT-LABOR-S2" );
	v[0] = 3;
}

if ( Us > Ue || Ue > U )
{
	LOG( " INCONSISTENT-UNEMPLOYMENT" );
	v[0] = 4;
}

if ( wzErr.size( ) > 0 )
{
	LOG( " ZERO-WAGE-WORKERS(%d)", ( int ) wzErr.size( ) );
	v[0] = 5;
}

if ( wlErr.size( ) > 0 )
{
	LOG( " LOW-WAGE-WORKERS(%d)", ( int ) wlErr.size( ) );
	v[0] = 6;
}

// labor market
LOG( "\n   + TeAvg=%g TuAvg=%g applAvg=%.2g quits=%g retires=%g", 
	 round( TeAvg ), round( TuAvg ), applAvg, round( quits ), round( retires ) );

if ( ageErr.size( ) > 0 )
{
	LOG( " UNRETIRED-WORKERS(%d)", ( int ) ageErr.size( ) );
	v[0] = 7;
}

if ( hirErr.size( ) > 0 )
{
	LOG( " FAILED-HIRE-WORKERS(%d)", ( int ) hirErr.size( ) );
	v[0] = 8;
}

if ( srchErr.size( ) > 0 )
{
	LOG( " NOT-SEARCH-WORKERS(%d)", ( int ) srchErr.size( ) );
	v[0] = 9;
}

// productivity and production
LOG( "\n   + sAvg=%.2g sVavg=%.2g sVsd=%.2g sTavg=%.2g sTsd=%.2g Qp=%.3g Q=%.3g", 
	 sAvg, sVavg, sVsd, sTavg, sTsd, v[4], v[5] );
	
if ( v[5] > v[4] || Q2e > v[4] || Q2e < 0.99 * v[5] || Q2e > 1.01 * v[5] )
{
	LOG( " INCONSISTENT-PRODUCTION" );
	v[0] = 10;
}

if ( Qerr.size( ) > 0 )
{
	LOG( " ZERO-PROD-WORKERS(%d)", ( int ) Qerr.size( ) );
	v[0] = 11;
}

if ( sTerr.size( ) > 0 )
{
	LOG( " EXCESS-SKILL-WORKERS(%d)", ( int ) sTerr.size( ) );
	v[0] = 12;
}

if ( VintErr.size( ) > 0 )
{
	LOG( " EXCESS-SKILL-WORKERS(%d)", ( int ) VintErr.size( ) );
	v[0] = 13;
}

// wages
LOG( "\n   + wAvg=%.2g wAvgEmp=%.2g wMin=%.2g wMax=%.2g wrAvg=%.2g wsAvg=%.2g", 
	 wAvg, wAvgEmp, wMin, wMax, wrAvg, wsAvg );
	
if ( ( W1 + W2 ) < 0.99 * v[6] || ( W1 + W2 ) > 1.01 * v[6] )
{
	LOG( " INCONSISTENT-PAYROLL" );
	v[0] = 14;
}

if ( wAvg > wAvgEmp || wrAvg < wsAvg )
{
	LOG( " INCONSISTENT-WAGES" );
	v[0] = 15;
}

if ( t == v[2] )
	LOG( "\n +++ TESTING OF LABOR SUPPLY FINISHED" );

RESULT( v[0] )


EQUATION( "test1sec" )
/*
Print detailed statistics of capital-good sector (!=0 if error is found)
Set the time range in 'test1StIni' and 'test1StEnd'
*/

v[1] = V( "test1StIni" );
v[2] = V( "test1StEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

h = v[3] = 1 + v[2] - v[1];						// number of periods

if ( t == v[1] )
	LOG( "\n ^^^ TESTING OF CAPITAL-GOOD SECTOR STARTED" );

// scan firms for severe problems
k = v[0] = 0;									// firm accumulator and error flag
v[4] = 0;										// accumulators
objVecT Aerr, RDerr, c1err;						// vectors to save error firms

CYCLES( CAPSECL1, cur, "Firm1" )
{
	v[4] += VS( cur, "_f1" );
	
	if ( VS( cur, "_Atau" ) <= 0 || VS( cur, "_Btau" ) <= 0 )
		Aerr.push_back( cur );
	
	if ( VS( cur, "_RD" ) <= 0 )
		RDerr.push_back( cur );
	
	if ( VS( cur, "_c1" ) <= 0 )
		c1err.push_back( cur );
	
	++k;
}

double A1 = VS( CAPSECL1, "A1" );
double D1 = VS( CAPSECL1, "D1" );
double Deb1 = VS( CAPSECL1, "Deb1" );
double Div1 = VS( CAPSECL1, "Div1" );
double F1 = VS( CAPSECL1, "F1" );
double JO1 = VS( CAPSECL1, "JO1" );
double L1 = VS( CAPSECL1, "L1" );
double L1d = VS( CAPSECL1, "L1d" );
double L1rd = VS( CAPSECL1, "L1rd" );
double MC1 = VS( CAPSECL1, "MC1" );
double NW1 = VS( CAPSECL1, "NW1" );
double PPI = VS( CAPSECL1, "PPI" );
double Q1 = VS( CAPSECL1, "Q1" );
double Q1e = VS( CAPSECL1, "Q1e" );
double Tax1 = VS( CAPSECL1, "Tax1" );
double W1 = VS( CAPSECL1, "W1" );
double entry1exit = VS( CAPSECL1, "entry1exit" );
double fires1 = VS( CAPSECL1, "fires1" );
double hires1 = VS( CAPSECL1, "hires1" );
double quits1 = VS( CAPSECL1, "quits1" );
double retires1 = VS( CAPSECL1, "retires1" );
double sT1min = VS( CAPSECL1, "sT1min" );
double w1avg = VS( CAPSECL1, "w1avg" );

double HH1 = VS( SECSTAL1, "HH1" );
double HP1 = VS( SECSTAL1, "HP1" );
double Imi = VS( SECSTAL1, "Imi" );
double Inn = VS( SECSTAL1, "Inn" );
double Pi1 = VS( SECSTAL1, "Pi1" );
double S1 = VS( SECSTAL1, "S1" );
double age1avg = VS( SECSTAL1, "age1avg" );
double cred1c = VS( SECSTAL1, "cred1c" );

double nonNeg[ ] = { D1, Deb1, Div1, JO1, L1, L1d, L1rd, Q1, Q1e, Tax1, W1, 
					 fires1, hires1, quits1, retires1, HH1, HP1, Imi, Inn, S1, 
					 age1avg, cred1c };
double posit[ ] = { A1, F1, PPI, sT1min, w1avg };
double finite[ ] = { NW1, entry1exit, Pi1 };

dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
all.insert( all.end( ), posit, END_ARR( posit ) );
all.insert( all.end( ), finite, END_ARR( finite ) );

// innovation, productivity
LOG( "\n  ^^ (t=%d) Inn=%g Imi=%g A1=%.3g D1=%.3g Q1=%.3g Q1e=%.3g", 
	 t, Inn, Imi, A1, D1, Q1, Q1e );
	 
for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
	if ( nonNeg[ i ] < 0 )
{
	LOG( " NEGATIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 1;
}
	
for ( i = 0; i < LEN_ARR( posit ); ++i )
	if ( posit[ i ] <= 0 )
{
	LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 101;
}

for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
	if ( ! isfinite( *it ) )
{
	LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
	v[0] = - ( it - all.begin( ) ) - 201;
}

if ( Aerr.size( ) > 0 )
{
	LOG( " ZERO-PROD-FIRMS(%d)", ( int ) Aerr.size( ) );
	v[0] = 1;
}

if ( RDerr.size( ) > 0 )
{
	LOG( " ZERO-RD-FIRMS(%d)", ( int ) RDerr.size( ) );
	v[0] = 2;
}

if ( Q1e > Q1 || Q1 > D1 )
{
	LOG( " INCONSISTENT-PRODUCTION" );
	v[0] = 3;
}

// labor
LOG( "\n   ^ JO1=%g L1d=%g L1=%g L1rd=%g ret1=%g quit1=%g fire1=%g hire1=%g", 
	 JO1, L1d, L1, L1rd, retires1, quits1, fires1, hires1 );

if ( L1rd > L1 || L1 > L1d || L1d < JO1 || hires1 > L1d + quits1 + retires1 )
{
	LOG( " INCONSISTENT-LABOR" );
	v[0] = 4;
}

// cash flow
LOG( "\n   ^ S1=%.3g W1=%.3g Tax1=%.3g Pi1=%.3g NW1=%.3g", 
	 S1, W1, Tax1, Pi1, NW1 );

if ( Pi1 > 0 && Tax1 > Pi1 )
{
	LOG( " INCONSISTENT-PROFITS" );
	v[0] = 5;
}

if ( S1 < W1 )
{
	LOG( " INCONSISTENT-WAGES" );
	v[0] = 6;
}

if ( c1err.size( ) > 0 )
{
	LOG( " ZERO-COST-FIRMS(%d)", ( int ) c1err.size( ) );
	v[0] = 7;
}

// finance
LOG( "\n   ^ Deb1=%.3g cred1c=%.3g PPI=%.2g", 
	 Deb1, cred1c, PPI );
	
// competition
LOG( "\n   ^ age1avg=%g sT1min=%.2g MC1=%.2g entry1exit=%g HH1=%.2g HP1=%.2g", 
	 age1avg, sT1min, MC1, entry1exit, HH1, HP1 );

if ( v[4] < 0.99 || v[4] > 1.01 )
{
	LOG( " INCONSISTENT-SHARES" );
	v[0] = 8;
}

if ( HH1 > 1 || HP1 > 1 )
{
	LOG( " INCONSISTENT-STATS" );
	v[0] = 9;
}

if ( t == v[2] )
	LOG( "\n ^^^ TESTING OF CAPITAL-GOOD SECTOR FINISHED" );

RESULT( v[0] )


EQUATION( "test2sec" )
/*
Print detailed statistics of consumption-good sector (!=0 if error is found)
Set the time range in 'test2StIni' and 'test2StEnd'
*/

v[1] = V( "test2StIni" );
v[2] = V( "test2StEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

h = v[3] = 1 + v[2] - v[1];						// number of periods

if ( t == v[1] )
	LOG( "\n &&& TESTING OF CONSUMPTION-GOOD SECTOR STARTED" );

// scan firms for severe problems
k = v[0] = 0;									// firm accumulator and error flag
v[4] = 0;										// accumulators
objVecT Kerr, D2err, Q2err, L2err, c2err, mu2err;// vectors to save error firms

CYCLES( CONSECL1, cur, "Firm2" )
{
	v[4] += VS( cur, "_f2" );
	
	if ( VS( cur, "_life2cycle" ) > 0 && VS( cur, "_Kavb" ) <= 0 )
		Kerr.push_back( cur );
	
	if ( VS( cur, "_life2cycle" ) > 0 && VS( cur, "_Q2d" ) <= 0 )
		D2err.push_back( cur );
	
	if ( VS( cur, "_Q2d" ) > 0 && VS( cur, "_Q2e" ) <= 0 )
		Q2err.push_back( cur );
	
	if ( VS( cur, "_Q2" ) > 0 && VS( cur, "_L2" ) <= 0 )
		L2err.push_back( cur );
	
	if ( VS( cur, "_c2" ) <= 0 )
		c2err.push_back( cur );
	
	if ( VS( cur, "_mu2" ) < 0.05 || VS( cur, "_mu2" ) > 1 )
		mu2err.push_back( cur );
	
	++k;
}

double A2 = VS( CONSECL1, "A2" );
double B2 = VS( CONSECL1, "B2" );
double CPI = VS( CONSECL1, "CPI" );
double D2 = VS( CONSECL1, "D2" );
double D2e = VS( CONSECL1, "D2e" );
double Deb2 = VS( CONSECL1, "Deb2" );
double Div2 = VS( CONSECL1, "Div2" );
double F2 = VS( CONSECL1, "F2" );
double JO2 = VS( CONSECL1, "JO2" );
double K = VS( CONSECL1, "K" );
double Kavb = VS( CONSECL1, "Kavb" );
double L2 = VS( CONSECL1, "L2" );
double L2d = VS( CONSECL1, "L2d" );
double MC2 = VS( CONSECL1, "MC2" );
double NW2 = VS( CONSECL1, "NW2" );
double Pi2rateAvg = VS( CONSECL1, "Pi2rateAvg" );
double Q2 = VS( CONSECL1, "Q2" );
double Q2e = VS( CONSECL1, "Q2e" );
double SIr = VS( CONSECL1, "SIr" );
double Tax2 = VS( CONSECL1, "Tax2" );
double W2 = VS( CONSECL1, "W2" );
double dCPI = VS( CONSECL1, "dCPI" );
double entry2exit = VS( CONSECL1, "entry2exit" );
double fires2 = VS( CONSECL1, "fires2" );
double hires2 = VS( CONSECL1, "hires2" );
double l2max = VS( CONSECL1, "l2max" );
double l2min = VS( CONSECL1, "l2min" );
double oldVint = VS( CONSECL1, "oldVint" );
double p2max = VS( CONSECL1, "p2max" );
double p2min = VS( CONSECL1, "p2min" );
double q2max = VS( CONSECL1, "q2max" );
double q2min = VS( CONSECL1, "q2min" );
double quits2 = VS( CONSECL1, "quits2" );
double retires2 = VS( CONSECL1, "retires2" );
double s2avg = VS( CONSECL1, "s2avg" );
double sV2avg = VS( CONSECL1, "sV2avg" );
double w2avg = VS( CONSECL1, "w2avg" );
double w2oAvg = VS( CONSECL1, "w2oAvg" );

double CIr = VS( SECSTAL1, "CIr" );
double EIr = VS( SECSTAL1, "EIr" );
double HH2 = VS( SECSTAL1, "HH2" );
double HP2 = VS( SECSTAL1, "HP2" );
double Kd = VS( SECSTAL1, "Kd" );
double Pi2 = VS( SECSTAL1, "Pi2" );
double Q2d = VS( SECSTAL1, "Q2d" );
double Q2u = VS( SECSTAL1, "Q2u" );
double S2 = VS( SECSTAL1, "S2" );
double age2avg = VS( SECSTAL1, "age2avg" );
double cred2c = VS( SECSTAL1, "cred2c" );
double mu2avg = VS( SECSTAL1, "mu2avg" );
double noWrk2 = VS( SECSTAL1, "noWrk2" );//
double l2norm = VS( SECSTAL1, "l2norm" );
double p2norm = VS( SECSTAL1, "p2norm" );
double q2norm = VS( SECSTAL1, "q2norm" );

double nonNeg[ ] = { B2, CPI, D2, D2e, Deb2, Div2, JO2, Kavb, L2, L2d, Q2, Q2e, 
					 SIr, Tax2, W2, fires2, hires2, quits2, retires2, l2max, 
					 l2min, CIr, EIr, HH2, HP2, K, Kd, Q2d, Q2u, S2, cred2c, 
					 noWrk2, l2norm, p2norm, q2norm };
double posit[ ] = { A2, F2, Pi2rateAvg, oldVint, p2max, p2min, q2max, q2min, 
					s2avg, sV2avg, w2avg, w2oAvg, age2avg, mu2avg };
double finite[ ] = { NW2, dCPI, entry2exit, Pi2 };

dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
all.insert( all.end( ), posit, END_ARR( posit ) );
all.insert( all.end( ), finite, END_ARR( finite ) );

// capital and investment
LOG( "\n  && (t=%d) Kd=%.3g Kavb=%.3g EIr=%.3g SIr=%.3g CIr=%.3g K=%.3g", 
	 t, Kd, Kavb, EIr, SIr, CIr, K );

for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
	if ( nonNeg[ i ] < 0 )
{
	LOG( " NEGATIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 1;
}
	
for ( i = 0; i < LEN_ARR( posit ); ++i )
	if ( posit[ i ] <= 0 )
{
	LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
	v[0] = - i - 101;
}

for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
	if ( ! isfinite( *it ) )
{
	LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
	v[0] = - ( it - all.begin( ) ) - 201;
}

if ( SIr > Kavb || K > Kavb + EIr + SIr - CIr )
{
	LOG( " INCONSISTENT-CAPITAL" );
	v[0] = 1;
}
		 
if ( Kerr.size( ) > 0 )
{
	LOG( " NO-CAPITAL-FIRMS(%d)", ( int ) Kerr.size( ) );
	v[0] = 2;
}

// production
LOG( "\n   & A2=%.3g Q2d=%.3g Q2=%.3g Q2e=%.3g s2avg=%.2g sV2avg=%.2g", 
	 A2, Q2d, Q2, Q2e, s2avg, sV2avg );
	 
if ( Q2e > Q2 || Q2 > Q2d || Q2 > D2 || Q2e > K * s2avg )
{
	LOG( " INCONSISTENT-PRODUCTION" );
	v[0] = 3;
}

if ( c2err.size( ) > 0 )
{
	LOG( " ZERO-COST-FIRMS(%d)", ( int ) c2err.size( ) );
	v[0] = 4;
}

if ( Q2err.size( ) > 0 )
{
	LOG( " NO-PROD-FIRMS(%d)", ( int ) Q2err.size( ) );
	v[0] = 5;
}

// labor
LOG( "\n   & JO2=%g L2d=%g L2=%g ret2=%g quit2=%g fire2=%g hire2=%g", 
	 JO2, L2d, L2, retires2, quits2, fires2, hires2 );

if ( L2 > L2d || L2d < JO2 || hires2 > L2d + quits2 + retires2 )
{
	LOG( " INCONSISTENT-LABOR" );
	v[0] = 6;
}

if ( L2err.size( ) > 0 )
{
	LOG( " NO-LABOR-FIRMS(%d)", ( int ) L2err.size( ) );
	v[0] = 7;
}

// cash flow
LOG( "\n   & W2=%.3g B2=%.3g Tax2=%.3g Pi2=%.3g Pi2rAvg=%.2g NW2=%.3g", 
	 W2, B2, Tax2, Pi2, Pi2rateAvg, NW2 );

if ( ( Pi2 > 0 && Tax2 > Pi2 ) || Pi2rateAvg > 1 )
{
	LOG( " INCONSISTENT-PROFITS" );
	v[0] = 8;
}

if ( S2 < W2 + B2 )
{
	LOG( " INCONSISTENT-WAGES" );
	v[0] = 9;
}

// finance
LOG( "\n   & Deb2=%.3g cred2c=%.3g CPI=%.2g noWrk2=%.2g", 
	 Deb2, cred2c, CPI, noWrk2 );
	 
if ( noWrk2 > 0.2 )
{
	LOG( " BAD-LABOR-DISTRIBUTION" );
	v[0] = 10;
}

// market
LOG( "\n   & mu2avg=%.2g p2min=%.2g p2max=%.2g D2=%.3g D2e=%.3g S2=%.3g", 
	 mu2avg, p2min, p2max, D2, D2e, S2 );

if ( D2e > D2  )
{
	LOG( " INCONSISTENT-DEMAND" );
	v[0] = 11;
}
	 
if ( D2err.size( ) > 0 )
{
	LOG( " NO-DEMAND-FIRMS(%d)", ( int ) D2err.size( ) );
	v[0] = 12;
}

if ( mu2err.size( ) > 0 )
{
	LOG( " BAD-MARKUP-FIRMS(%d)", ( int ) mu2err.size( ) );
	v[0] = 13;
}

// competition
LOG( "\n   & age2avg=%g MC2=%.2g entry2exit=%g HH2=%.2g HP2=%.2g", 
	 age2avg, MC2, entry2exit, HH2, HP2 );
LOG( "\n   & q2min=%.2g q2max=%.2g q2norm=%.2g l2min=%.2g l2max=%.2g l2norm=%.2g", 
	 q2min, q2max, q2norm, l2min, l2max, l2norm );

if ( v[4] < 0.99 || v[4] > 1.01 )
{
	LOG( " INCONSISTENT-SHARES" );
	v[0] = 14;
}

if ( HH2 > 1 || HP2 > 1 )
{
	LOG( " INCONSISTENT-STATS" );
	v[0] = 15;
}

if ( t == v[2] )
	LOG( "\n &&& TESTING OF CONSUMPTION-GOOD SECTOR FINISHED" );

RESULT( v[0] )


/*=========================== FIRM-LEVEL TESTS ===============================*/

EQUATION( "test1firm" )
/*
Print detailed statistics of firms in capital-good sector (!=0 if error)
Set the firm range by firm _ID1 in 'test1idIni' and 'test1idEnd'
Set the time range in 'test1tIni' and 'test1tEnd'
If 'test1idIni' is zero, list up to 'test1idEnd' firms entered from 'test1tIni'
*/

static FILE *firms1 = NULL;						// output file pointer

v[1] = V( "test1tIni" );
v[2] = V( "test1tEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

v[3] = V( "test1idIni" );
v[4] = V( "test1idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static dblVecT iniAtau( i ), iniBtau( i ); 

if ( t == v[1] )
{
	LOG( "\n *** TESTING OF CAPITAL-GOOD FIRMS STARTED" );

	if ( v[3] > 0 )
		LOG( " (t=%g-%g, ID1=%g-%g, file=%s)", 
			 v[1], v[2], v[3], v[4], TEST1FILE )
	else
		LOG( " (t=%g-%g, up to %g entrants, file=%s)", 
			 v[1], v[2], v[4], TEST1FILE )
	
	if ( firms1 == NULL )						// don't reopen if already open
	{
		firms1 = fopen( TEST1FILE, "w" );		// (re)create the file
		fprintf( firms1, "%s,%s,%s,%s\n",		// file header
				 "t,ID1,t1ent,Client",
				 "RD,Atau,Btau,c1,D1,Q1,Q1e,L1d,L1",
				 "Pi1,NW1,Deb1,Deb1max,cred1,cred1c",
				 "HC,NC,BC,p1,S1,f1" );
	}
}

k = v[0] = 0;									// firm accumulator and error flag
CYCLES( CAPSECL1, cur, "Firm1" )
{
	i = VS( cur, "_ID1" );
	h = VS( cur, "_t1ent" );
	
	// print ID range
	if ( v[3] > 0 && ( i < v[3] || i > v[4] ) )	
		continue;
	
	// print entrants in certain period
	if ( v[3] <= 0 && ( h < v[1] || k >= v[4] ) )
		continue;
	
	j = COUNTS( cur, "Cli" );
	
	double _Atau = VS( cur, "_Atau" );
	double _Btau = VS( cur, "_Btau" );
	double _HC = VS( cur, "_HC" );
	double _NC = VS( cur, "_NC" );
	double _RD = VS( cur, "_RD" );
	double _D1 = VS( cur, "_D1" );
	double _Q1 = VS( cur, "_Q1" );
	double _Q1e = VS( cur, "_Q1e" );
	double _BC = VS( cur, "_BC" );
	double _c1 = VS( cur, "_c1" );
	double _L1d = VS( cur, "_L1d" );
	double _L1 = VS( cur, "_L1" );
	double _Pi1 = VS( cur, "_Pi1" );
	double _NW1 = VS( cur, "_NW1" );
	double _Deb1 = VS( cur, "_Deb1" );
	double _Deb1max = VS( cur, "_Deb1max" );
	double _cred1 = VS( cur, "_cred1" );
	double _cred1c = VS( cur, "_cred1c" );
	double _p1 = VS( cur, "_p1" );
	double _S1 = VS( cur, "_S1" );
	double _f1 = VS( cur, "_f1" );
			  
	double nonNeg[ ] = { _HC, _NC, _RD, _D1, _Q1, _Q1e, _BC, _L1d, _Deb1, _Deb1max, 
						 _cred1, _cred1c, _S1 };
	double posit[ ] = { _Atau, _Btau, _c1, _p1, _f1 };
	double finite[ ] = { _NW1, _Pi1 };

	dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
	all.insert( all.end( ), posit, END_ARR( posit ) );
	all.insert( all.end( ), finite, END_ARR( finite ) );

	// first period actions
	if ( t == v[1] )
	{
		iniAtau[ k ] = _Atau;
		iniBtau[ k ] = _Btau;
	}
	
	LOG( "\n  ** (t=%d) ID1=%d t1ent=%d #Client=%d:", t, i, h, j );
	fprintf( firms1, "%d,%d,%d,%d", t, i, h, j );
	
	for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
		if ( nonNeg[ i ] < 0 )
	{
		LOG( " NEGATIVE-VALUE(%d)", i + 1 );
		v[0] = - i - 1;
	}
		
	for ( i = 0; i < LEN_ARR( posit ); ++i )
		if ( posit[ i ] <= 0 )
	{
		LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
		v[0] = - i - 101;
	}

	for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
		if ( ! isfinite( *it ) )
	{
		LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
		v[0] = - ( it - all.begin( ) ) - 201;
	}

	// innovation, productivity
	LOG( "\n   * RD=%g Atau=%.3g Btau=%.3g c1=%.3g D1=%g Q1=%g Q1e=%g L1d=%g L1=%g", 
		 round( _RD ), _Atau, _Btau, _c1, _D1, _Q1, _Q1e, _L1d, _L1 ); 
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g,%g,%g,%g",
			 _RD, _Atau, _Btau, _c1, _D1, _Q1, _Q1e, _L1d, _L1 );
		 
	if ( j != _HC + _NC )
	{
		LOG( " INCONSISTENT-CLIENTS" );
		v[0] = 1;
	}

	// finance
	LOG( "\n   * Pi1=%g NW1=%g Deb1=%g Deb1max=%g cred1=%g cred1c=%g", 
		 round( _Pi1 ), round( _NW1 ), round( _Deb1 ), round( _Deb1max ), 
		 round( _cred1 ), round( _cred1c ) );
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g", 
			 _Pi1, _NW1, _Deb1, _Deb1max, _cred1, _cred1c );
	
	// market and client dynamics
	LOG( "\n   * HC=%g NC=%g BC=%g p1=%.2g S1=%g f1=%.2g", 
		 _HC, _NC, _BC, _p1, round( _S1 ), _f1 );
	fprintf( firms1, ",%g,%g,%g,%g,%g,%g", 
			 _HC, _NC, _BC, _p1, _S1, _f1 );
		  
	// last period actions
	if ( t == v[2] )
	{
		LOG( "\n   * AtauGwth=%.3g BtauGwth=%.3g", 
			 ( log( _Atau + 1 ) - log( iniAtau[ k ] + 1 ) ) / v[5], 
			 ( log( _Btau + 1 ) - log( iniBtau[ k ] + 1 ) ) / v[5] );
	}
	
	fputs( "\n", firms1 );
	++k;
}

if ( t == v[2] )
{
	LOG( "\n *** TESTING OF CAPITAL-GOOD FIRMS FINISHED" );
	fclose( firms1 );
	firms1 = NULL;
}

RESULT( v[0] )


EQUATION( "test2firm" )
/*
Print detailed statistics of firms in consumption-good sector (!=0 if error)
Set the firm range by firm _ID2 in 'test2idIni' and 'test2idEnd'
Set the time range in 'test2tIni' and 'test2tEnd'
If 'test2idIni' is zero, list up to 'test2idEnd' firms entered from 'test2tIni'
*/

static FILE *firms2 = NULL;						// output file pointer

v[1] = V( "test2tIni" );
v[2] = V( "test2tEnd" );

if ( t < v[1] )
	END_EQUATION( 0 )

if ( t == v[2] )
	PARAMETER;									// compute for the last time

v[3] = V( "test2idIni" );
v[4] = V( "test2idEnd" );

h = v[5] = 1 + v[2] - v[1];						// number of periods
i = v[6] = v[3] > 0 ? 1 + v[4] - v[3] : v[4];	// number of firms

static dblVecT iniK( i ), iniNW2( i ), iniDeb2( i ), prevK( i ); 

if ( t == v[1] )
{
	LOG( "\n ### TESTING OF CONSUMER-GOOD FIRMS STARTED" );
	
	if ( v[3] > 0 )
		LOG( " (t=%g-%g, ID2=%g-%g, file=%s)", 
			 v[1], v[2], v[3], v[4], TEST2FILE )
	else
		LOG( " (t=%g-%g, up to %g entrants, file=%s)", 
			 v[1], v[2], v[4], TEST2FILE )
	
	if ( firms2 == NULL )						// don't reopen if already open
	{
		firms2 = fopen( TEST2FILE, "w" );		// (re)create the file
		fprintf( firms2, "%s,%s,%s,%s\n",		// file header
				 "t,ID2,t2ent,Broch,Vint",
				 "Kd,Kavb,EId,SId,EI,SI,CI,K,Q2d,Q2,Q2e,L2d,L2,c2,s2avg",
				 "Pi2,NW2,Deb2,Deb2max,cred2,cred2c",
				 "mu2,p2,D2,S2,f2,N" );
	}
}

k = v[0] = 0;									// firm accumulator and error flag
CYCLES( CONSECL1, cur, "Firm2" )
{
	j = VS( cur, "_ID2" );
	h = VS( cur, "_t2ent" );
	
	// print ID range
	if ( v[3] > 0 && ( j < v[3] || j > v[4] ) )
		continue;
	
	// print entrants in certain period
	if ( v[3] <= 0 && ( h < v[1] || k >= v[4] ) )
		continue;
	
	v[7] = COUNTS( cur, "Broch" );
	v[8] = COUNTS( cur, "Vint" );
	
	double _Kavb = VS( cur, "_Kavb" );
	double _SId = VS( cur, "_SId" );
	double _EI = VS( cur, "_EI" );
	double _SI = VS( cur, "_SI" );
	double _K = VS( cur, "_K" );
	double _Q2d = VS( cur, "_Q2d" );
	double _Q2 = VS( cur, "_Q2" );
	double _Q2e = VS( cur, "_Q2e" );
	double _Kd = VS( cur, "_Kd" );
	double _EId = VS( cur, "_EId" );
	double _c2 = VS( cur, "_c2" );
	double _s2avg = VS( cur, "_s2avg" );
	double _L2d = VS( cur, "_L2d" );
	double _L2 = VS( cur, "_L2" );
	double _CI = VS( cur, "_CI" );
	double _Pi2 = VS( cur, "_Pi2" );
	double _NW2 = VS( cur, "_NW2" );
	double _Deb2 = VS( cur, "_Deb2" );
	double _Deb2max = VS( cur, "_Deb2max" );
	double _cred2 = VS( cur, "_cred2" );
	double _cred2c = VS( cur, "_cred2c" );
	double _mu2 = VS( cur, "_mu2" );
	double _p2 = VS( cur, "_p2" );
	double _D2 = VS( cur, "_D2" );
	double _S2 = VS( cur, "_S2" );
	double _f2 = VS( cur, "_f2" );
	double _N = VS( cur, "_N" );

	double nonNeg[ ] = { _Kavb, _SId, _EI, _SI, _K, _Q2d, _Q2, _Q2e, _Kd, _EId, 
						 _s2avg, _L2d, _L2, _CI, _Deb2, _Deb2max, _cred2, 
						 _cred2c, _D2, _S2, _N };
	double posit[ ] = { _c2, _mu2, _p2, _f2 };
	double finite[ ] = { _NW2, _Pi2 };

	dblVecT all ( nonNeg, END_ARR( nonNeg ) ); 
	all.insert( all.end( ), posit, END_ARR( posit ) );
	all.insert( all.end( ), finite, END_ARR( finite ) );

	// first period actions
	if ( t == v[1] )
	{
		iniK[ k ] = _K;
		iniNW2[ k ] = _NW2;
		iniDeb2[ k ] = _Deb2;
		prevK[ k ] = 0;
	}
	
	LOG( "\n  ## (t=%d) ID2=%d t2ent=%d #Broch=%g #Vint=%g:", t, j, h, 
		 v[7], v[8] );
	fprintf( firms2, "%d,%d,%d,%g,%g", t, j, h, v[7], v[8] );
	
	for ( i = 0; i < LEN_ARR( nonNeg ); ++i )
		if ( nonNeg[ i ] < 0 )
	{
		LOG( " NEGATIVE-VALUE(%d)", i + 1 );
		v[0] = - i - 1;
	}
		
	for ( i = 0; i < LEN_ARR( posit ); ++i )
		if ( posit[ i ] <= 0 )
	{
		LOG( " NON-POSITIVE-VALUE(%d)", i + 1 );
		v[0] = - i - 101;
	}

	for ( dblVecT::iterator it = all.begin( ); it != all.end( ); ++it )
		if ( ! isfinite( *it ) )
	{
		LOG( " NON-FINITE-VALUE(%d)", ( int ) ( it - all.begin( ) + 1 ) );
		v[0] = - ( it - all.begin( ) ) - 201;
	}

	// capital and investment
	LOG( "\n   # Kd=%g Kavb=%g EId=%g SId=%g EI=%g SI=%g CI=%g K=%g", 
		 _Kd, _Kavb, _EId, _SId, _EI, _SI, _CI, _K );
		 
	if ( ( t != v[1] && _Kavb > prevK[ k ] ) || _SId > _Kavb || 
		 _K > _Kavb + _EI + _SI - _CI )
	{
		LOG( " INCONSISTENT-CAPITAL" );
		v[0] = 1;
	}
		 
	prevK[ k ] = _K;
		 
	LOG( "\n   # Q2d=%g Q2=%g Q2e=%g L2d=%g L2=%g c2=%.2g s2avg=%.2g", 
		 _Q2d, _Q2, round( _Q2e ), _L2d, _L2, _c2, _s2avg );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g,%g", 
		 _Kd, _Kavb, _EId, _SId, _EI, _SI, _CI, _K, _Q2d, _Q2, 
		 _Q2e, _L2d, _L2, _c2, _s2avg );
		 
	if ( _Q2 > _Q2d || _Q2e > _K * _s2avg || _Q2e > _Q2 )
	{
		LOG( " INCONSISTENT-PRODUCTION" );
		v[0] = 2;
	}

	// finance
	LOG( "\n   # Pi2=%g NW2=%g Deb2=%g Deb2max=%g cred2=%g cred2c=%g", 
		 round( _Pi2 ), round( _NW2 ), round( _Deb2 ), round( _Deb2max ), 
		 round( _cred2 ), round( _cred2c ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g", 
			 _Pi2, _NW2, _Deb2, _Deb2max, _cred2, _cred2c );
	
	// market
	LOG( "\n   # mu2=%.2g p2=%.2g D2=%g S2=%g f2e=%.2g N=%g", _mu2, _p2, 
		 round( _D2 ), round( _S2 ), _f2, round( _N ) );
	fprintf( firms2, ",%g,%g,%g,%g,%g,%g", _mu2, _p2, _D2, _S2, _f2, _N );
		  
	if( _mu2 > 1 )
	{
		LOG( " EXCESSIVE-MARKUP" );
		v[0] = 3;
	}
		  
	// last period actions
	if ( t == v[2] )
	{
		LOG( "\n   # Kgwth=%.3g NW2gwth=%.3g Deb2gwth=%.3g",
			 ( log( _K + 1 ) - log( iniK[ k ] + 1 ) ) / v[5], 
			 ( log( _NW2 + 1 ) - log( iniNW2[ k ] + 1 ) ) / v[5], 
			 ( log( _Deb2 + 1 ) - log( iniDeb2[ k ] + 1 ) ) / v[5] );
	}
		  
	fputs( "\n", firms2 );
	++k;
}

if ( t == v[2] )
{
	LOG( "\n ### TESTING OF CONSUMER-GOOD FIRMS FINISHED" );
	fclose( firms2 );
	firms2 = NULL;
}

RESULT( v[0] )
