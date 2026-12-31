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
  grep '^reads per s' "$folder/out"
  within "$threads threads"
done
rate=$(sed -n 's/^reads per s: *\([0-9]*\).*/\1/p' "$folder/out")
[ "$rate" -gt 200 ] || fail "$rate reads per s by 16 threads: they wait for each other"

# Who goes through it once leaves nothing in the file, and what stands alone costs few bytes. A block would be 64 KiB
sent() { kill -USR2 $server; sleep 1; tail -1 "$folder/port"; }
rm "$store" "$store.journal"
before=$(sent)
"$stress" "$store" 64 once 100 3000 64 > "$folder/out" 2>&1 || fail "read once: $(cat "$folder/out")"
grep '^read once' "$folder/out"
read -r contents missed < <(sed -n 's/^read once: \([0-9]*\) .*not read: \([0-9]*\)$/\1 \2/p' "$folder/out")
[ "$contents" -gt 0 ] && [ "$missed" = 0 ] || fail "$missed of $contents contents are not read"
bytes=$((($(sent) - before)/contents))
echo "bytes for each: $bytes, also for the lists that lead to it"
[ "$bytes" -lt 40000 ] || fail "$bytes bytes from the bucket for each content of 3 KB"

# What the store tells of its size, for a new one. The list of its objects is one more, and the file system adds some blocks
in_objects() { kill -USR1 $server; sleep 1; tail -1 "$folder/port"; }
before=$(in_objects)
FORTSTOR_PREFIX=other/ "$stress" "$folder/other" 64 write 40000 3000 200 > "$folder/out" 2>&1 || fail "another store: $(cat "$folder/out")"
read -r here stored < <(sed -n 's/^bytes here: \([0-9]*\)  in objects: \([0-9]*\)$/\1 \2/p' "$folder/out")
file=$(($(du -k "$folder/other" | cut -f1)*1024)) objects=$(($(in_objects) - before))
echo "told: $here bytes here, $stored in objects. There are $file and $objects"
[ $((here - file)) -le 1048576 ] && [ $((file - here)) -le 1048576 ] || fail "wrong bytes here"
[ $((objects - stored)) -ge 0 ] && [ $((objects - stored)) -le 65536 ] || fail "wrong bytes in objects"
echo "right: all is made again from the objects"
