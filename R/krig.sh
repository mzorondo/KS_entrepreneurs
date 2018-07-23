#!/bin/sh
echo "Run Kriging Sobol analysis"
echo "Format: ./Kriging.sh folder baseName variableName"
echo "Executing... (log file $1/$2_krig_$3.log being created)"
Rscript --vanilla K+S-kriging-SA.R $1 $2 $3 >$1/$2_krig_$3.log 2>&1 #&
#tail -f $1/$2_krig_$3.log
