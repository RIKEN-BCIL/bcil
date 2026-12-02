#! /bin/bash

# bcil_blsm.sh - Bayesian lesion-symptom mapping on surface (metric), CIFTI and volume
# Takuya Hayashi, RIKEN Brain Connectomics Imaging Laboratory (BCIL)
# Copyright (c) 2026- RIKEN
# SPDX-License-Identifier: MIT (see LICENSE at the top of this repository)

set -euo pipefail

VERSION="1.0"

BCILDIR=$(cd $(dirname $0); cd ..; pwd)
source $BCILDIR/bcilconf/settings.sh
: "${CARET7DIR:?CARET7DIR is not set (Connectome Workbench wb_command directory)}"
[ -x "$CARET7DIR/wb_command" ] || { echo "ERROR: $CARET7DIR/wb_command not found" >&2 ; exit 1 ; }
WB="$CARET7DIR/wb_command"

Usage () {
cat <<EOF

 bcil_blsm.sh - Bayesian lesion-symptom mapping (version $VERSION)

 Usage: $(basename $0) <groupA_freq> <groupB_freq> <nA> <nB> <out_prefix> [options]

   groupA_freq, groupB_freq : lesion frequency maps of group A (e.g. AOS) and group B
                              (e.g. dysarthria only); same file type and same grid/mapping.
                              Values are proportions (0..1) or counts (0..n), detected from
                              the maximum (max > 1 -> counts) unless --counts/--prop is given.
   nA, nB                   : number of patients in each group
   out_prefix               : prefix of the output files

 File type is detected from the extension:
   .func.gii / .shape.gii -> metric (wb_command -metric-math)
   .dscalar.nii           -> CIFTI  (wb_command -cifti-math)
   .nii / .nii.gz         -> volume (wb_command -volume-math)

 Options:
   --mask <mask>   map of the same type and grid; only elements with mask > 0 are analysed
   --counts        input values are counts (0..n)
   --prop          input values are proportions (0..1)
   --table-only    print the Bayes factor table for nA and nB and exit (no input read;
                   give any placeholder for the file arguments)

 Model (per vertex/grayordinate/voxel), uniform Beta(1,1) priors on each group's lesion
 probability; the default Gunel-Dickey Bayes factor under independent multinomial
 sampling [1]. One-sided Bayes factors from the posterior probability of the direction [2].
 A Bayesian alternative to frequentist lesion-symptom mapping in the sense of [3]:
   BF10  : p_A != p_B vs p_A = p_B (two-sided)
   BF+0  : p_A >  p_B vs p_A = p_B (one-sided; BF for group A, e.g. BF(AOS))
   BF-0  : p_A <  p_B vs p_A = p_B (one-sided; BF for group B, e.g. BF(DYS))
   concord: (a+1)/(nA+2)*(nB-b+1)/(nB+2), posterior expectation of p_A(1-p_B) (descriptive)

 Outputs: <out_prefix>_{BF10,BFplus,BFminus,log10BFplus,log10BFminus,concord}.<ext>
   Elements lesioned in no patient and elements outside the mask are set to 0 (not NaN);
   hide them in Workbench with -disp-zero false.

 Interpretation: BF > 3 (log10 > 0.48) = moderate evidence for the directional hypothesis;
 BF < 1/3 (log10 < -0.48) = moderate evidence for equal frequency. A Bayes factor compares
 lesion frequency between groups; it is NOT the probability that a function is located at
 an element. With nA = nB = 2, BF+0 ranges from 0.33 to 6.33.

 References
  [1] Jamil T, Ly A, Morey RD, Love J, Marsman M, Wagenmakers EJ. Default "Gunel and Dickey"
      Bayes factors for contingency tables. Behav Res Methods. 2017;49:638-652.
      doi:10.3758/s13428-016-0739-8
  [2] Morey RD, Wagenmakers EJ. Simple relation between Bayesian order-restricted and
      point-null hypothesis tests. Stat Probab Lett. 2014;92:121-124.
  [3] Sperber C, Gallucci L, Smaczny S, Umarova R. Bayesian lesion-deficit inference with
      Bayes factor mapping: key advantages, limitations, and a toolbox. NeuroImage.
      2023;271:120008. doi:10.1016/j.neuroimage.2023.120008

EOF
exit 1
}

[ $# -lt 5 ] && Usage
fA=$1; fB=$2; nA=$3; nB=$4; out=$5; shift 5
mask=""; mode=auto; tableonly=0
while [ $# -gt 0 ]; do
  case $1 in
    --mask) [ $# -ge 2 ] || Usage; mask=$2; shift 2 ;;
    --counts|--prop) mode=$1; shift ;;
    --table-only) tableonly=1; shift ;;
    -h|--help) Usage ;;
    *) echo "ERROR: unknown option $1" >&2; Usage ;;
  esac
done
[[ $nA =~ ^[0-9]+$ && $nB =~ ^[0-9]+$ && $nA -ge 1 && $nB -ge 1 ]] || { echo "ERROR: nA and nB must be positive integers" >&2; exit 1; }

# --- Bayes factor table, one row per (a, b) ------------------------------------
# An element's result depends only on its lesion counts (a, b), so the Bayes factors are
# computed once per (a, b) here (closed form; no numerical integration) and then assigned
# to the elements with those counts by a single wb_command math expression.
table=$(awk -v nA="$nA" -v nB="$nB" '
function lf(n,  k,s){s=0; for(k=2;k<=n;k++) s+=log(k); return s}   # log n!
function lB(x,y){return lf(x-1)+lf(y-1)-lf(x+y-1)}                  # log Beta(x,y), integers
BEGIN{
  N=nA+nB
  for(a=0;a<=nA;a++) for(b=0;b<=nB;b++){
    bf10=exp(lB(a+1,nA-a+1)+lB(b+1,nB-b+1)-lB(a+b+1,N-a-b+1))
    a1=a+1; b1=nA-a+1; a2=b+1; b2=nB-b+1
    p=0; for(i=0;i<=a2-1;i++) p+=exp(lB(a1+i,b1+b2)-log(b2+i)-lB(1+i,b2)-lB(a1,b1))  # P(p_B > p_A | data)
    bp=bf10*(1-p)/0.5; bm=bf10*p/0.5
    cc=(a+1)/(nA+2)*(nB-b+1)/(nB+2)
    printf "%d %d %.6f %.6f %.6f %.6f %.6f %.6f\n", a,b,bf10,bp,bm,log(bp)/log(10),log(bm)/log(10),cc
  }
}')
echo "a/nA  b/nB   BF10      BF+0      BF-0      log10BF+0  log10BF-0  concord"
echo "$table" | awk -v nA="$nA" -v nB="$nB" '{printf "%d/%d   %d/%d    %-9.3f %-9.3f %-9.3f %-10.3f %-10.3f %.3f%s\n",
  $1,nA,$2,nB,$3,$4,$5,$6,$7,$8,($1==0&&$2==0)?"  (set to 0)":""}'
[ $tableonly = 1 ] && exit 0

for f in "$fA" "$fB" ${mask:+"$mask"}; do [ -f "$f" ] || { echo "ERROR: file not found: $f" >&2; exit 1; }; done

# --- file type ---------------------------------------------------------------
ftype() {
  case $1 in
    *.dscalar.nii)            echo cifti ;;
    *.dtseries.nii|*.dlabel.nii|*.dconn.nii|*.pscalar.nii|*.ptseries.nii|*.pconn.nii|*.dpconn.nii|*.pdconn.nii) echo unsupported ;;
    *.gii)                    echo metric ;;
    *.nii|*.nii.gz)           echo volume ;;
    *)                        echo unsupported ;;
  esac
}
type=$(ftype "$fA")
[ "$type" = unsupported ] && { echo "ERROR: unsupported file type: $fA (use .func.gii/.shape.gii, .dscalar.nii, or .nii/.nii.gz)"; exit 1; }
[ "$(ftype "$fB")" = "$type" ] || { echo "ERROR: $fA and $fB are of different types"; exit 1; }
[ -z "$mask" ] || [ "$(ftype "$mask")" = "$type" ] || { echo "ERROR: mask must be of the same type as the input maps"; exit 1; }
case $type in
  metric) ext=func.gii;    math=-metric-math; stats=-metric-stats ;;
  cifti)  ext=dscalar.nii; math=-cifti-math;  stats=-cifti-stats ;;
  volume) ext=nii.gz;      math=-volume-math; stats=-volume-stats ;;
esac
echo "type: $type (bcil_blsm.sh $VERSION)"

# --- counts or proportions -------------------------------------------------
scale_of() {  # $1 file, $2 n -> multiplier converting values to counts
  local max s
  max=$("$WB" $stats "$1" -reduce MAX | awk 'NR==1')
  case $mode in
    --counts) s=1 ;;
    --prop)   s=$2 ;;
    *) s=$(awk -v m="$max" -v n="$2" 'BEGIN{print (m>1+1e-6)?1:n}') ;;
  esac
  awk -v m="$max" -v s="$s" -v n="$2" -v f="$1" 'BEGIN{
    if (m*s > n+0.5) {printf "ERROR: %s: counts exceed n=%d (max value %g)\n", f, n, m > "/dev/stderr"; exit 1}
    printf "%s: read as %s (max value %g, n = %d)\n", f, (s==1 && n!=1)?"counts":"proportions", m, n > "/dev/stderr" }'
  echo "$s"
}
sA=$(scale_of "$fA" "$nA")
sB=$(scale_of "$fB" "$nB")

# --- assign values ------------------------------------------------------------
masktxt=""
[ -n "$mask" ] && masktxt="(M>0)*"
paint() {  # $1 column in table, $2 output tag
  local expr
  expr=$(echo "$table" | awk -v k="$1" -v sA="$sA" -v sB="$sB" '
    !($1==0 && $2==0) { printf "%s(abs(A*%s-%d)<0.5)*(abs(B*%s-%d)<0.5)*(%s)", (n++?" + ":""), sA,$1, sB,$2, $k }
    END { if (!n) printf "0" }')
  "$WB" $math "${masktxt}(${expr})" "${out}_$2.${ext}" -var A "$fA" -var B "$fB" ${mask:+-var M "$mask"}
}
paint 3 BF10
paint 4 BFplus
paint 5 BFminus
paint 6 log10BFplus
paint 7 log10BFminus
paint 8 concord
echo "done: ${out}_{BF10,BFplus,BFminus,log10BFplus,log10BFminus,concord}.${ext}"
