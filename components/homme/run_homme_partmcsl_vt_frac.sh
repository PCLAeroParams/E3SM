#!/bin/bash

# Vertical Translation sweep with the first-order fraction remap
# (PARTMCSL_VERT_FRAC_REMAP=ON): the vertical step remaps Q5..Q7 with the
# mass-fraction partition s(l,k) from partmcsl_vertical_partition instead
# of PPM.  This tests the fractions particles will use; expect ~1st order.
#
# Wraps run_homme_partmcsl_vt.sh -f, which builds in its own tree
# ($wdir/vt_frac) so the default PPM build is untouched, then checks the
# logs and makes the convergence plot.
#
# Usage:
#   ./run_homme_partmcsl_vt_frac.sh                  # configure, build, run, analyze
#   ./run_homme_partmcsl_vt_frac.sh -a               # analyze existing outputs only
#   ./run_homme_partmcsl_vt_frac.sh -n "20 64" -br   # subset; any of -c -b -r -a
#
# Outputs (in $wdir/vt_frac):
#   movies_vt_frac_nlev*/dcmip2012_test1_vt1.nc
#   homme-out-vt_frac-nlev*.txt
#   convergence_vertical_vt_frac.pdf  (errors and rates also printed)

e3sm=$HOME/e3sm-pclap
homme=$e3sm/components/homme
wdir=/scratch/pabosle/e3sm-pclap/vt_frac   # must match run_homme_partmcsl_vt.sh -f

nlevList="20 64 128 256"

configFlag=
buildFlag=
runFlag=
analyzeFlag=

while getopts 'cbran:' OPTION
do
  case $OPTION in
    c) configFlag=1 ;;
    b) buildFlag=1 ;;
    r) runFlag=1 ;;
    a) analyzeFlag=1 ;;
    n) nlevList=$OPTARG ;;
    ?) printf "Usage: %s: [-cbra] [-n \"nlev1 nlev2 ...\"]\n" $(basename $0) >&2
       exit 2
       ;;
  esac
done
shift $(($OPTIND -1))

# No step flags: do everything.
if [ -z "$configFlag$buildFlag$runFlag$analyzeFlag" ]
then
  configFlag=1; buildFlag=1; runFlag=1; analyzeFlag=1
fi

vtFlags="-f"
[ "$configFlag" ] && vtFlags="${vtFlags}c"
[ "$buildFlag" ]  && vtFlags="${vtFlags}b"
[ "$runFlag" ]    && vtFlags="${vtFlags}r"

if [ "$vtFlags" != "-f" ]
then
  $homme/run_homme_partmcsl_vt.sh $vtFlags -n "$nlevList" || exit 1
fi

if [ "$analyzeFlag" ]
then
  cd $wdir || exit 1

  # Confirm each run used the fraction remap and passed the vertical checks.
  files=
  for nlev in $nlevList
  do
    log=homme-out-vt_frac-nlev${nlev}.txt
    nc=movies_vt_frac_nlev${nlev}/dcmip2012_test1_vt1.nc
    if [ ! -f $log ] || [ ! -f $nc ]
    then
      printf "nlev=%s: missing %s or %s; skipping\n" $nlev $log $nc
      continue
    fi
    if ! grep -q "PARTMCSL_VERT_FRAC_REMAP" $log
    then
      printf "nlev=%s: log does not report the fraction remap; was the build configured with -f?\n" $nlev
      exit 1
    fi
    if grep -q "partmcsl_vertical_partition:" $log
    then
      printf "nlev=%s: vertical partition check failed:\n" $nlev
      grep "partmcsl_vertical_partition:" $log | head -5
      exit 1
    fi
    files="${files}('${nc}', ${nlev}),"
  done

  if [ -z "$files" ]
  then
    printf "No outputs to analyze.\n"
    exit 1
  fi

  PYTHONPATH=$homme python3 -c "
import make_convergence_plots as m
m.vertical_convergence(files=[${files}],
                       output='convergence_vertical_vt_frac.pdf',
                       ref_order=1)
"
  printf "Plot: %s/convergence_vertical_vt_frac.pdf\n" $wdir
fi
