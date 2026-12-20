#!/bin/bash
# kills the writer before each of the 60 writes and checks the disk each time; $1 = binary
cd $(dirname $0); B=$PWD/$1   # usage: crashorder.sh <binary built from CrashOrder.hs, next to this script>; fail=0
for k in $(seq 1 60); do
  rm -rf .tcachedata; MODE=write K=$k $B >/dev/null 2>&1
  MODE=check $B > chk.out || { echo "k=$k FAIL"; cat chk.out; fail=1; break; }
done
echo "kill points tried: $k, last check: $(cat chk.out)"; rm -rf .tcachedata
MODE=cycle timeout 20 $B || fail=1
[ $fail = 0 ] && echo PASS || echo FAIL
