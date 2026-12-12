#!/bin/zsh
# usage: fuzz.sh UNISON DIR SEED COUNT [ENV=VAL ...]
# Makes DIR/sSEED.md, runs it on the generic path and compiled (with the given
# settings), and prints the summary. Run from the repository's root.
d=${0:a:h}
unison=$1; dir=$2; seed=$3; count=$4; shift 4
mkdir -p $dir
f=$dir/s$seed
python3 $d/gen.py $seed $count > $f.md
$d/run.sh $unison $f.md UNISON_LOOP_IR=off; cp $f.err $f.off.err
$d/run.sh $unison $f.md UNISON_LOOP_TRACE=where "$@"; cp $f.err $f.on.err
python3 $d/summary.py $f
