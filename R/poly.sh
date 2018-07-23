#!/bin/sh
echo "Run polynomial Sobol analysis"
echo "Format: ./poly.sh folder baseName variableName"
echo "Executing... (log file $1/$2_poly_$3.log being created)"
Rscript --vanilla K+S-polynomial-SA.R $1 $2 $3 >$1/$2_poly_$3.log 2>&1 #&
#tail -f $1/$2_poly_$3.log
