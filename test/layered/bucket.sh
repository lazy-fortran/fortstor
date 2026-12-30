#!/bin/bash
# A store in a bucket with a small file above it: killed at random moments, its file lost, and never above its limit
set -u
folder=$(mktemp -d -p "${TMPDIR:-/tmp}"); server=
trap 'kill $server 2> /dev/null; rm -rf "$folder"' EXIT
nice fpm build --profile release > "$folder/build" 2>&1 || { cat "$folder/build"; exit 1; }
stress=$(fpm run fortstor-stress --profile release --runner echo 2> /dev/null | tail -1)
fail() { echo "FAILS: $*"; exit 1; }
DELAY=${DELAY:-0.01} python3 test/s3/server.py > "$folder/port" & server=$!
until [ -s "$folder/port" ]; do sleep 0.1; done
export FORTSTOR_URL=http://127.0.0.1:$(cat "$folder/port") FORTSTOR_BUCKET=pages FORTSTOR_REGION=default FORTSTOR_KEY=some-key
export FORTSTOR_SECRET=wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY FORTSTOR_PREFIX=store/ FORTSTOR_LOCAL_MIB=64
store=$folder/store
count() { "$stress" "$store" 64 check "${2:-300}" 3000 > "$folder/out" 2>&1 || fail "check after $1: $(cat "$folder/out")"
          sed -n 's/.*count: *\([0-9]*\) .*/\1/p' "$folder/out"; }
within() { local kib; kib=$(du -k "$store" | cut -f1); [ "$kib" -le $((64*1024 + 1024)) ] || fail "$1: $kib KiB in the file"; }

last=0
for round in $(seq "${ROUNDS:-8}"); do
  "$stress" "$store" 64 write 10000000 3000 200 > "$folder/write" 2>&1 &
  sleep "$((RANDOM % 4)).$((RANDOM % 10))"
  within "while writing"
  kill -9 $! 2> /dev/null; wait $! 2> /dev/null
  new=$(count "kill $round") || { echo "$new"; exit 1; }
  within "after kill $round"
  [ "$new" -ge "$last" ] || fail "kill $round: $new contents after $last"
  last=$new
done
echo "right: ${ROUNDS:-8} kills, $last contents of 3 KB, file of $(du -m "$store" | cut -f1) MiB"
"$stress" "$store" 64 write 2000 3000 200 > "$folder/out" 2>&1 || fail "last write: $(cat "$folder/out")"
rm "$store" "$store.journal"
new=$(count "the loss of the file" 1000) || { echo "$new"; exit 1; }
[ "$new" = $((last + 2000)) ] || fail "$new contents instead of $((last + 2000)) without the file"
within "after the loss"
tail -1 "$folder/out"
rm "$store" "$store.journal"
for threads in 1 16; do                 # with an answer after 10 ms, one after the other could not read more than 100 a second
  "$stress" "$store" 64 threads 1600 3000 $threads > "$folder/out" 2>&1 || fail "$threads threads: $(cat "$folder/out")"
  tail -1 "$folder/out"
  within "$threads threads"
done
rate=$(sed -n 's/^reads per s: *\([0-9]*\).*/\1/p' "$folder/out")
[ "$rate" -gt 200 ] || fail "$rate reads per s by 16 threads: they wait for each other"
echo "right: all is made again from the objects"
