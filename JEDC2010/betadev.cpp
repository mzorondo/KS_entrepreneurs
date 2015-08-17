/*
 *  betadev.cpp
 *  double betadev(double alfa, double beta)
 *  
 *  Returns a Beta(alfa,beta) distributed deviate, using ran1(idum)
 *  as the source of uniform deviates.
 *
 */

#include <math.h>
#include "ran1.h"

double betadev(double alfa, double beta)

{
	double U,V,den;
	
	den=0;
	U=RND;
	V=RND;
	den=pow(U,(1/alfa))+pow(V,(1/beta));
	
	while (den<=0 || den >1)
	{
		den=0;
		U=RND;
		V=RND;
		den=pow(U,(1/alfa))+pow(V,(1/beta));
	}
	return pow(U,(1/alfa))/den;
}


