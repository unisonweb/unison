#!/bin/zsh
# usage: try.sh UNISON DIR NAME 'body lines' [ENV=VAL ...]
# One test with the given body (the last line a Text), with gen.py's helpers:
# prints its result and where the compiled path refused.
d=${0:a:h}
unison=$1; dir=$2; name=$3; body=$4; shift 4
mkdir -p $dir
python3 - "$d" "$dir" "$name" "$body" <<'PY'
import subprocess, sys
d, out, name, body = sys.argv[1:5]
pre = subprocess.check_output(["python3", d + "/gen.py", "0", "0"]).decode()
pre = pre[: pre.index("all : '{IO} ()")]
lines = "\n".join("  " + l for l in body.split("\n"))
open(f"{out}/try_{name}.md", "w").write(pre + f"{name} : '{{IO, Exception}} Text\n{name} = do\n{lines}\n\nall : '{{IO}} ()\nall = do\n  _ = guard \"{name}\" {name}\n  ()\n```\n\n``` ucm\nscratch/main> run all\n```\n")
PY
$d/run.sh $unison $dir/try_$name.md "$@"
grep -v "^## \|CallStack\|Walk.hs:2" $dir/try_$name.err
grep -A12 "🛑" $dir/try_$name.log | tail -10
