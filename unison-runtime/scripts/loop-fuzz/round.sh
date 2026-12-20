#!/bin/zsh
# The verification round: random pipelines (JIT off, on), each run on the generic path and
# compiled and compared, then the numeric transcripts in every mode, each under the watchdog.
# Writes .loop-fuzz/round.log, ending ROUND-DONE, and exits 1 if anything differs, failed or
# was killed. (Loop/development.md says when to run it, and how big.)
#
# usage: round.sh [--count N] [--seeds LIST] [--jit-seeds LIST] [--fuzz-only] [--ucm PATH] [--ci]
#   --count N         pipelines in each seed's transcript (default 400)
#   --seeds LIST      seeds run with the JIT off, comma-separated (default 2,3,4,5)
#   --jit-seeds LIST  seeds run with the JIT on (default 6,8,9,11,12)
#   --fuzz-only       only the random pipelines, not the transcripts
#   --ucm PATH        the unison to test, in place of a build of the sources (--fast)
#   --ci              a small round for CI: --count 150, one seed each way from the commit
#                     ($GITHUB_SHA, else HEAD), --fuzz-only
cd ${0:a:h}/../../..
count=400; seeds=(2 3 4 5); jseeds=(6 8 9 11 12); fuzzonly=0; ucm=""
while [[ $# -gt 0 ]]; do
  case $1 in
    --count) count=$2; shift 2 ;;
    --seeds) seeds=(${(s:,:)2}); shift 2 ;;
    --jit-seeds) jseeds=(${(s:,:)2}); shift 2 ;;
    --fuzz-only) fuzzonly=1; shift ;;
    --ucm) ucm=$2; shift 2 ;;
    --ci)
      sha=${GITHUB_SHA:-$(git rev-parse HEAD)}
      s=$(( 16#${sha[1,6]} % 100000 + 100 ))
      count=150; seeds=($s); jseeds=($(( s + 1 ))); fuzzonly=1; shift ;;
    *) echo "round.sh: unknown argument $1" >&2; exit 2 ;;
  esac
done
D=$PWD/.loop-fuzz; F=unison-runtime/scripts/loop-fuzz; L=$F/limit.pl
mkdir -p $D
if [[ -z $ucm ]]; then
  # (the binaries are of the sources: a round on a stale binary says nothing)
  if ! stack build --fast unison-cli-main:exe:unison unison-cli:exe:transcripts > $D/build.log 2>&1; then echo "BUILD FAILED: $D/build.log" | tee $D/round.log; exit 1; fi
  ucm=$(ls $PWD/.stack-work/install/*/*/*/bin/unison)
fi
echo "round: seeds ${seeds[*]} (JIT off), ${jseeds[*]} (JIT on), $count pipelines each"
(for s in $seeds; do LOOP_FUZZ_SECONDS=$(( 60 + count / 2 )) $F/fuzz.sh $ucm $D $s $count > $D/sum$s.txt 2>&1; echo "seed $s: $(head -1 $D/sum$s.txt)"; done
for s in $jseeds; do LOOP_FUZZ_SECONDS=$(( 120 + count )) $F/fuzz.sh $ucm $D $s $count UNISON_JIT=on > $D/sumj$s.txt 2>&1; echo "seed $s, JIT on: $(head -1 $D/sumj$s.txt)"; done
sums=($D/sum${^seeds}.txt $D/sumj${^jseeds}.txt)
grep -h "^DIFF\|^KILLED" -A 3 $sums | cut -c1-300 | head -12
grep -h "^--- " -A 4 $sums | cut -c1-300 | head -20
if [[ $fuzzonly == 0 ]]; then
  cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md
  for e in X=1 UNISON_LOOP_IR=check UNISON_JIT=on UNISON_OPTIMIZATIONS=-kernels; do r=$($L 1500 8000 env $e stack exec transcripts -- numeric-loops 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200); echo "$r"; if echo "$r" | grep -q KILLED; then echo "KILLED $e"; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; elif [ -f unison-src/transcripts/idempotent/numeric-loops.output.md ]; then echo "FAILED $e (kept: $D/nl.$e.failed.md)"; mv unison-src/transcripts/idempotent/numeric-loops.output.md $D/nl.$e.failed.md; elif cmp -s unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md; then echo "SAME $e"; else echo "DIFFERS $e (kept: $D/nl.$e.md)"; cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.$e.md; diff unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md | cut -c1-240 | head -8; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; fi; done
  $L 1500 8000 stack exec transcripts -- numeric 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200
  # (that ran numeric-loops again, compiled: its record is the generic path's)
  cmp -s unison-src/transcripts/idempotent/numeric-loops.md $D/nl.before.md || { echo "DIFFERS numeric (compiled; kept: $D/nl.numeric.md)"; cp unison-src/transcripts/idempotent/numeric-loops.md $D/nl.numeric.md; cp $D/nl.before.md unison-src/transcripts/idempotent/numeric-loops.md; }
  $L 1500 8000 stack exec transcripts -- README 2>&1 | grep "passed\|FAILURE\|KILLED" | cut -c1-200
  git status --short | grep -v "^??"
fi
echo ROUND-DONE) > $D/round.log 2>&1
cat $D/round.log
# (a pipeline that differs from the generic path, a run the watchdog killed, a transcript
# that failed or changed: the round fails)
if grep -q "^DIFF\|^KILLED\|^FAILED\|^DIFFERS\|FAILURE" $D/round.log; then exit 1; fi
