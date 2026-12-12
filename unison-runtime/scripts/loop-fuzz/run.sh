#!/bin/zsh
# usage: run.sh UNISON FILE.md [ENV=VAL ...]: runs the transcript; its stderr goes to FILE.err.
# Under a watchdog (limit.pl): LOOP_FUZZ_SECONDS (default 120) and LOOP_FUZZ_MB (default 4000).
# (Each setting is its own argument: zsh doesn't split an unquoted variable.)
d=${0:a:h}
unison=$1; f=$2; shift 2
$d/limit.pl ${LOOP_FUZZ_SECONDS:-120} ${LOOP_FUZZ_MB:-4000} env "$@" $unison transcript "$f" > "${f%.md}.log" 2> "${f%.md}.err"
grep -h "^KILLED" "${f%.md}.log" "${f%.md}.err" | sort -u
