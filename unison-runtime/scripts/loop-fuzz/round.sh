#!/bin/zsh
# The verification round: random pipelines (JIT off, on, forced piece loops) and the numeric
# transcripts in every mode, each under the watchdog. Writes .loop-fuzz/round.log, ending ROUND-DONE.
cd ${0:a:h}/../../..
# (the binaries are of the sources: a round on a stale binary says nothing)
if ! stack build --fast unison-cli-main:exe:unison unison-cli:exe:transcripts > .loop-fuzz/build.log 2>&1; then echo "BUILD FAILED: .loop-fuzz/build.log" | tee .loop-fuzz/round.log; exit 1; fi
U=$(ls $PWD/.stack-work/install/*/*/*/bin/unison); D=$PWD/.loop-fuzz; F=unison-runtime/scripts/loop-fuzz; L=$F/limit.pl
(for s in 2 3 4 5; do LOOP_FUZZ_SECONDS=200 $F/fuzz.sh $U $D $s 400 > $D/sum$s.txt 2>&1; head -1 $D/sum$s.txt; done
for s in 6 8; do LOOP_FUZZ_SECONDS=300 $F/fuzz.sh $U $D $s 400 UNISON_JIT=on > $D/sumj$s.txt 2>&1; head -1 $D/sumj$s.txt; done
# (the lowering of IR/Lower.hs alone, and its loops over pieces)
LOOP_FUZZ_SECONDS=300 $F/fuzz.sh $U $D 12 400 UNISON_LOOP_PRODUCERS=off > $D/sumo12.txt 2>&1; head -1 $D/sumo12.txt
for s in 9 11; do LOOP_FUZZ_SECONDS=300 $F/fuzz.sh $U $D $s 400 UNISON_LOOP_PRODUCERS=off UNISON_LOOP_PIECES=only > $D/sump$s.txt 2>&1; head -1 $D/sump$s.txt; done
grep -h "^DIFF\|^KILLED" -A 3 $D/sum[2-5].txt $D/sumj[68].txt $D/sump*.txt $D/sumo12.txt | cut -c1-300 | head -12
grep -h "^--- " -A 4 $D/sum[2-5].txt $D/sumj[68].txt $D/sump*.txt $D/sumo12.txt | cut -c1-300 | head -20
cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md
for e in X=1 UNISON_LOOP_IR=check UNISON_JIT=on UNISON_LOOP_PRODUCERS=off UNISON_OPTIMIZATIONS=-kernels; do r=$($L 1500 8000 env $e stack exec transcripts -- numeric-loops 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200); echo "$r"; if echo "$r" | grep -q KILLED; then echo "KILLED $e"; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; elif [ -f unison-src/transcripts/idempotent/numeric-loops.output.md ]; then echo "FAILED $e (kept: $D/nl.$e.failed.md)"; mv unison-src/transcripts/idempotent/numeric-loops.output.md $D/nl.$e.failed.md; elif cmp -s unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md; then echo "SAME $e"; else echo "DIFFERS $e (kept: $D/nl.$e.md)"; cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.$e.md; diff unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md | cut -c1-240 | head -8; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; fi; done
$L 1500 8000 stack exec transcripts -- numeric 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200
# (that ran numeric-loops again, compiled: its record is the generic path's)
cmp -s unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md || { echo "DIFFERS numeric (compiled; kept: $D/nl.numeric.md)"; cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.numeric.md; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; }
$L 1500 8000 stack exec transcripts -- README 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200
git status --short | grep -v "^??"; echo ROUND-DONE) > $D/round.log 2>&1
