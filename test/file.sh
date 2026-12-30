#!/bin/bash
# An open store in a file: killed at random moments, full, in use by another program, read by another program
set -u
folder=$(mktemp -d) && trap 'rm -rf "$folder"' EXIT
fpm build --profile release > "$folder/build" 2>&1 || { cat "$folder/build"; exit 1; }
stress=$(fpm run fortstor-stress --profile release --runner echo 2> /dev/null | tail -1)
store=$folder/store
fail() { echo "FAILS: $*"; exit 1; }
count() { "$stress" "$store" 1 check 2000 "$1" > "$folder/out" 2>&1 || fail "check after $2: $(cat "$folder/out")"
          sed -n 's/.*count: *\([0-9]*\) .*/\1/p' "$folder/out"; }

"$stress" "$store" 1 write 1000000 300 100 > /dev/null 2>&1 &
made() { for i in $(seq 200); do [ "$(stat -c %s "$store" 2> /dev/null || echo 0)" -gt 134217728 ] && break; sleep 0.05; done; }
made                                    # both start records and the first change
"$stress" "$store" 1 check 1 300 > "$folder/second" 2>&1 && fail "two programs have the store"
grep -q 'another program' "$folder/second" || fail "$(cat "$folder/second")"
kill -9 $!
wait $! 2> /dev/null
echo "right: one program at a time"

last=0
for round in $(seq "${ROUNDS:-12}"); do
  "$stress" "$store" 1 write 1000000 300 100 > /dev/null 2>&1 &
  sleep "0.$((RANDOM % 9))$((RANDOM % 10))"
  kill -9 $! 2> /dev/null
  wait $! 2> /dev/null
  new=$(count 300 "kill $round") || { echo "$new"; exit 1; }
  [ "$new" -ge "$last" ] || fail "kill $round: $new contents after $last"
  last=$new
done
echo "right: ${ROUNDS:-12} kills, $last contents"
[ "$last" -gt 0 ] || fail "nothing was written"
python3 test/format.py stress "$store" 300 || exit 1

"$stress" "$store" 1 threads 50000 300 16 > "$folder/out" 2>&1 || fail "threads: $(cat "$folder/out")"
grep -qx 'with the lock: 0' "$folder/out" || fail "a content that is here was read with the lock: $(cat "$folder/out")"
sed -n 's/^reads per s/right: 16 threads, reads per s/p' "$folder/out"

store=$folder/full_store
"$stress" "$store" 1 write 1000000 3000 > "$folder/full" 2>&1 && fail "a full store takes contents"
grep -q 'a change fails' "$folder/full" || fail "$(cat "$folder/full")"
full=$(count 3000 "a full store") || { echo "$full"; exit 1; }
[ "$full" -gt 100000 ] || fail "a store of 1 GiB is full with $full contents"
echo "right: a full store with $full contents"
