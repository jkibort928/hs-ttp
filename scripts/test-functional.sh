#!/usr/bin/env bash
set -u

PORT=18089
TMPDIR=$(mktemp -d "${TMPDIR:-/tmp}/hsttp_func.XXXXXX")
HS_PID=""
FAILURES=0

cleanup() {
  [[ -n "$HS_PID" ]] && kill "$HS_PID" 2>/dev/null || true
  rm -rf "$TMPDIR"
}
trap cleanup EXIT

mkdir -p "$TMPDIR/sub dir"
printf "hello world\n" > "$TMPDIR/small.txt"
printf "space file ok\n" > "$TMPDIR/sub dir/file with spaces.txt"
printf "secret\n" > "$TMPDIR/.hidden"
dd if=/dev/urandom of="$TMPDIR/payload_5mb.bin" bs=1M count=5 status=none

hs-ttp -p "$PORT" "$TMPDIR" >/dev/null 2>&1 &
HS_PID=$!
sleep 0.4

if ! kill -0 "$HS_PID" 2>/dev/null; then
  echo "FAIL: hs-ttp failed to start" >&2
  exit 1
fi

check_code() {
  local label=$1 expected=$2 url=$3 extra=${4:-}
  local code
  # shellcheck disable=SC2086
  code=$(curl $extra -s -o /dev/null -w "%{http_code}" "$url")
  if [[ "$code" == "$expected" ]]; then
    printf "PASS  %-26s HTTP %s\n" "$label" "$code"
  else
    printf "FAIL  %-26s expected HTTP %s, got %s\n" "$label" "$expected" "$code"
    FAILURES=$((FAILURES + 1))
  fi
}

echo "=== FUNCTIONAL CHECKS ($(hs-ttp --version 2>&1 || echo hs-ttp)) ==="
check_code "GET / (auto-index)"      "200" "http://127.0.0.1:$PORT/"
check_code "GET /small.txt"          "200" "http://127.0.0.1:$PORT/small.txt"
check_code "GET URL-encoded space"   "200" "http://127.0.0.1:$PORT/sub%20dir/file%20with%20spaces.txt"
check_code "GET /nonexistent"        "404" "http://127.0.0.1:$PORT/does_not_exist"
check_code "GET /.hidden (blocked)"  "403" "http://127.0.0.1:$PORT/.hidden"
check_code "GET /../etc/passwd"      "403" "http://127.0.0.1:$PORT/../../../../etc/passwd" "--path-as-is"
check_code "HEAD /small.txt"         "200" "http://127.0.0.1:$PORT/small.txt" "-I"

# Verify HEAD returns empty body
HEAD_BYTES=$(curl -I -s "http://127.0.0.1:$PORT/small.txt" | tr -d '\r' | awk 'BEGIN{body=0} /^$/{body=1;next} body{len+=length($0)} END{print len+0}')
if [[ "$HEAD_BYTES" -eq 0 ]]; then
  printf "PASS  %-26s 0 body bytes\n" "HEAD empty body"
else
  printf "FAIL  %-26s expected 0 body bytes, got %s\n" "HEAD empty body" "$HEAD_BYTES"
  FAILURES=$((FAILURES + 1))
fi

# Verify HTTP/1.1 keep-alive (two requests over one connection: 1st opens 1, 2nd opens 0)
KA_CONNS=$(curl -s -o /dev/null -o /dev/null -w "%{num_connects} " "http://127.0.0.1:$PORT/small.txt" "http://127.0.0.1:$PORT/small.txt")
if [[ "$KA_CONNS" == "1 0 " ]]; then
  printf "PASS  %-26s reused 1 connection\n" "HTTP/1.1 keep-alive"
else
  printf "FAIL  %-26s expected '1 0 ', got '%s'\n" "HTTP/1.1 keep-alive" "$KA_CONNS"
  FAILURES=$((FAILURES + 1))
fi

# Verify 5MB binary integrity
ORIG_SHA=$(sha256sum "$TMPDIR/payload_5mb.bin" | awk '{print $1}')
DOWN_SHA=$(curl -s "http://127.0.0.1:$PORT/payload_5mb.bin" | sha256sum | awk '{print $1}')
if [[ "$ORIG_SHA" == "$DOWN_SHA" ]]; then
  printf "PASS  %-26s %s\n" "5MB Binary SHA256" "$ORIG_SHA"
else
  printf "FAIL  %-26s orig=%s vs down=%s\n" "5MB Binary SHA256" "$ORIG_SHA" "$DOWN_SHA"
  FAILURES=$((FAILURES + 1))
fi

# Verify small.txt body matches exactly
SMALL_BODY=$(curl -s "http://127.0.0.1:$PORT/small.txt")
if [[ "$SMALL_BODY" == "hello world" ]]; then
  printf "PASS  %-26s exact match\n" "small.txt body"
else
  printf "FAIL  %-26s got '%s'\n" "small.txt body" "$SMALL_BODY"
  FAILURES=$((FAILURES + 1))
fi

# Verify symlink inside root is allowed, external symlink is blocked (403)
OUTSIDE_FILE=$(mktemp "$(dirname "$TMPDIR")/hsttp_outside.XXXXXX")
printf "outside secret\n" > "$OUTSIDE_FILE"
ln -s "$TMPDIR/small.txt" "$TMPDIR/link_inside.txt"
ln -s "$OUTSIDE_FILE" "$TMPDIR/link_outside.txt"

check_code "GET internal symlink"      "200" "http://127.0.0.1:$PORT/link_inside.txt"
check_code "GET external symlink 403"  "403" "http://127.0.0.1:$PORT/link_outside.txt"

# Verify --follow-symlinks allows external symlink and delivers exact content
PORT_SYM=$((PORT + 1))
hs-ttp --follow-symlinks -p "$PORT_SYM" "$TMPDIR" >/dev/null 2>&1 &
SYM_PID=$!
sleep 0.4

SYM_CODE=$(curl -s -o /dev/null -w "%{http_code}" "http://127.0.0.1:$PORT_SYM/link_outside.txt")
SYM_BODY=$(curl -s "http://127.0.0.1:$PORT_SYM/link_outside.txt")
kill "$SYM_PID" 2>/dev/null || true
wait "$SYM_PID" 2>/dev/null || true
rm -f "$OUTSIDE_FILE"

if [[ "$SYM_CODE" == "200" && "$SYM_BODY" == "outside secret" ]]; then
  printf "PASS  %-26s HTTP 200 + exact match\n" "--follow-symlinks"
else
  printf "FAIL  %-26s HTTP %s, body='%s'\n" "--follow-symlinks" "$SYM_CODE" "$SYM_BODY"
  FAILURES=$((FAILURES + 1))
fi

echo ""
if [[ "$FAILURES" -gt 0 ]]; then
  echo "$FAILURES check(s) failed."
  exit 1
fi
echo "All functional checks passed."
