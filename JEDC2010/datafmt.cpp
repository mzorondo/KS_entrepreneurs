#include <math.h>
#include <string>
#include <sstream>

using std::string;
using std::stringstream;

double ROUND(double x)						// Arrotondamento
{
	double x_floor = floor(x);
	double resto = x - x_floor;
	if (resto > 0.5) x = x_floor + 1;
	else x = x_floor;
	return x;
}

//--------------------------------------------------------------------------------------------

string LONGSTR(long n)						// Convert int to string
{
	stringstream s;
	s << n;									//scrive su string stream
	return s.str();
}
