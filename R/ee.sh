#!/bin/sh
echo "Run Elementary Effects analysis"
echo "Format: ./EE.sh folder baseName variableName"
echo "Executing... (log file $1/$2_ee_$3.log being created)"
Rscript --vanilla K+S-elementary-effects-SA.R $1 $2 $3 >$1/$2_ee_$3.log 2>&1 #&
#tail -f $1/$2_ee_$3.log
