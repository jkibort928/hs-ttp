#!/usr/bin/env bash
set -u

# --- Default Configuration ---
BASE_PORT=18080
DURATION="5s"
CONC_LOW=50
CONC_HIGH=250
BULK_MB=50
MODE="standard"

for arg in "$@"; do
  case "$arg" in
    --light)
      DURATION="2s"
      CONC_LOW=10
      CONC_HIGH=50
      BULK_MB=10
      MODE="light"
      ;;
    -h|--help)
      echo "Usage: $0 [--light]"
      echo "  --light   Use lower concurrency (10c/50c), 2s runs, and 10MB payload for low-RAM/mobile devices"
      exit 0
      ;;
    *)
      echo "Unknown option: $arg" >&2
      exit 1
      ;;
  esac
done

# --- Require wrk ---
if ! command -v wrk >/dev/null 2>&1; then
  echo "Error: 'wrk' is required for keep-alive benchmarking but was not found on PATH." >&2
  echo "See scripts/README.md for Debian apt and source build instructions." >&2
  exit 1
fi

# Prefer RAM disk (/dev/shm) to avoid SD/flash I/O bottlenecks
if [[ -d /dev/shm && -w /dev/shm ]]; then
  TMPDIR=$(mktemp -d /dev/shm/hsttp_bench.XXXXXX)
else
  TMPDIR=$(mktemp -d "${TMPDIR:-/tmp}/hsttp_bench.XXXXXX")
fi

WEBROOT="$TMPDIR/www"
mkdir -p "$WEBROOT"
printf "hello world\n" > "$WEBROOT/small.txt"
dd if=/dev/urandom of="$WEBROOT/bulk.bin" bs=1M count="$BULK_MB" status=none

CURRENT_PID=""
cleanup() {
  if [[ -n "$CURRENT_PID" ]]; then
    kill -- -"$CURRENT_PID" "$CURRENT_PID" 2>/dev/null || true
  fi
  rm -rf "$TMPDIR"
}
trap cleanup EXIT

# --- Detect Apache Binary & Modules ---
APACHE_BIN=""
for candidate in apache2 httpd; do
  if command -v "$candidate" >/dev/null 2>&1 && "$candidate" -v 2>/dev/null | grep -qi "Apache"; then
    APACHE_BIN="$candidate"
    break
  fi
done

APACHE_MOD_DIR=""
for dir in /usr/lib/apache2/modules "${PREFIX:-}/libexec/apache2" /usr/lib64/httpd/modules /usr/lib/httpd/modules; do
  if [[ -d "$dir" ]]; then
    APACHE_MOD_DIR="$dir"
    break
  fi
done

echo "=== ENVIRONMENT ==="
printf "Host:        %s (%s)\n" "$(hostname 2>/dev/null || echo unknown)" "$(uname -srm)"
printf "Profile:     %s (%s per test, %sc/%sc, %sMB bulk)\n" "$MODE" "$DURATION" "$CONC_LOW" "$CONC_HIGH" "$BULK_MB"
printf "Load tool:   wrk\n"
printf "Temp dir:    %s\n\n" "$TMPDIR"

# --- Detect Available Servers ---
CANDIDATES=(hs-ttp darkhttpd lighttpd miniserve caddy nginx apache2 busybox python3)
AVAILABLE=()
MISSING=()

for srv in "${CANDIDATES[@]}"; do
  if [[ "$srv" == "apache2" ]]; then
    if [[ -n "$APACHE_BIN" && -n "$APACHE_MOD_DIR" ]]; then
      AVAILABLE+=("apache2")
    else
      MISSING+=("apache2")
    fi
  elif command -v "$srv" >/dev/null 2>&1; then
    AVAILABLE+=("$srv")
  else
    MISSING+=("$srv")
  fi
done

if [[ ${#MISSING[@]} -gt 0 ]]; then
  echo "Skipping (not installed): ${MISSING[*]}"
  echo ""
fi

# --- Helpers ---
get_mem_kb() {
  local pid=$1 field=$2
  awk -v f="$field:" '$1 == f {print $2}' "/proc/$pid/status" 2>/dev/null || echo "0"
}

fmt_mb() {
  awk -v kb="$1" 'BEGIN { if (kb > 0) printf "%.1fM", kb / 1024; else printf "N/A" }'
}

# Runs RPS benchmark; outputs "<rps> <p99>"
run_rps() {
  local url=$1 conc=$2
  local threads=4
  (( conc < threads )) && threads=$conc
  wrk -t"$threads" -c"$conc" -d"$DURATION" --latency "$url" 2>/dev/null | awk '
    /Requests\/sec:/ { rps = $2 }
    /99%/ { p99 = $2 }
    END { printf "%.0f %s", rps, (p99 ? p99 : "N/A") }
  '
}

# Runs bulk throughput benchmark; outputs "<MB/s>"
run_bulk() {
  local url=$1 conc=$2
  local threads=2
  (( conc < threads )) && threads=$conc
  wrk -t"$threads" -c"$conc" -d"$DURATION" "$url" 2>/dev/null | awk '
    /Transfer\/sec:/ {
      val = $2
      if (val ~ /GB$/) { sub(/GB$/, "", val); printf "%.1f", val * 1024 }
      else if (val ~ /MB$/) { sub(/MB$/, "", val); printf "%.1f", val }
      else if (val ~ /KB$/) { sub(/KB$/, "", val); printf "%.1f", val / 1024 }
      else { printf "0.0" }
    }
  '
}

start_server() {
  local srv=$1 port=$2
  local prefix=()
  command -v setsid >/dev/null 2>&1 && prefix=(setsid)

  case "$srv" in
    hs-ttp)
      "${prefix[@]}" hs-ttp -p "$port" "$WEBROOT" >/dev/null 2>&1 &
      ;;
    darkhttpd)
      "${prefix[@]}" darkhttpd "$WEBROOT" --port "$port" --addr 127.0.0.1 >/dev/null 2>&1 &
      ;;
    lighttpd)
      printf 'server.document-root = "%s"\nserver.port = %s\nserver.bind = "127.0.0.1"\n' \
        "$WEBROOT" "$port" > "$TMPDIR/lighttpd.conf"
      "${prefix[@]}" lighttpd -D -f "$TMPDIR/lighttpd.conf" >/dev/null 2>&1 &
      ;;
    miniserve)
      "${prefix[@]}" miniserve -i 127.0.0.1 -p "$port" "$WEBROOT" >/dev/null 2>&1 &
      ;;
    caddy)
      "${prefix[@]}" caddy file-server --listen "127.0.0.1:$port" --root "$WEBROOT" >/dev/null 2>&1 &
      ;;
    nginx)
      mkdir -p "$TMPDIR/nginx_tmp"
      cat > "$TMPDIR/nginx.conf" <<CONF
worker_processes auto;
pid $TMPDIR/nginx.pid;
error_log /dev/null crit;
events { worker_connections 1024; }
http {
  access_log off;
  sendfile on;
  tcp_nopush on;
  client_body_temp_path $TMPDIR/nginx_tmp/client_body;
  proxy_temp_path $TMPDIR/nginx_tmp/proxy;
  fastcgi_temp_path $TMPDIR/nginx_tmp/fastcgi;
  uwsgi_temp_path $TMPDIR/nginx_tmp/uwsgi;
  scgi_temp_path $TMPDIR/nginx_tmp/scgi;
  server {
    listen 127.0.0.1:$port;
    root $WEBROOT;
  }
}
CONF
      "${prefix[@]}" nginx -p "$TMPDIR" -e /dev/null -c "$TMPDIR/nginx.conf" -g "daemon off;" >/dev/null 2>&1 &
      ;;
    apache2)
      local conf="$TMPDIR/apache.conf"
      : > "$conf"
      if [[ -f "$APACHE_MOD_DIR/mod_mpm_event.so" ]]; then
        echo "LoadModule mpm_event_module $APACHE_MOD_DIR/mod_mpm_event.so" >> "$conf"
      elif [[ -f "$APACHE_MOD_DIR/mod_mpm_prefork.so" ]]; then
        echo "LoadModule mpm_prefork_module $APACHE_MOD_DIR/mod_mpm_prefork.so" >> "$conf"
      fi
      [[ -f "$APACHE_MOD_DIR/mod_unixd.so" ]] && echo "LoadModule unixd_module $APACHE_MOD_DIR/mod_unixd.so" >> "$conf"
      [[ -f "$APACHE_MOD_DIR/mod_authz_core.so" ]] && echo "LoadModule authz_core_module $APACHE_MOD_DIR/mod_authz_core.so" >> "$conf"
      cat >> "$conf" <<CONF
ServerRoot "$TMPDIR"
PidFile "$TMPDIR/apache.pid"
ErrorLog /dev/null
Listen 127.0.0.1:$port
ServerName localhost
DocumentRoot "$WEBROOT"
<Directory "$WEBROOT">
  Require all granted
</Directory>
CONF
      "${prefix[@]}" "$APACHE_BIN" -DFOREGROUND -f "$conf" >/dev/null 2>&1 &
      ;;
    busybox)
      "${prefix[@]}" busybox httpd -f -p "127.0.0.1:$port" -h "$WEBROOT" >/dev/null 2>&1 &
      ;;
    python3)
      "${prefix[@]}" python3 -m http.server "$port" --bind 127.0.0.1 --directory "$WEBROOT" >/dev/null 2>&1 &
      ;;
  esac
  CURRENT_PID=$!
}

# --- Execute Benchmarks ---
RESULTS=()
idx=0

for srv in "${AVAILABLE[@]}"; do
  port=$((BASE_PORT + idx))
  idx=$((idx + 1))

  echo "Benchmarking $srv on port $port..."
  start_server "$srv" "$port"
  sleep 0.4

  if ! kill -0 "$CURRENT_PID" 2>/dev/null; then
    echo "  [!] Failed to start $srv, skipping."
    CURRENT_PID=""
    continue
  fi

  # Warmup
  curl -s -o /dev/null "http://127.0.0.1:$port/small.txt"
  idle_kb=$(get_mem_kb "$CURRENT_PID" "VmRSS")

  read -r rps_low p99_low <<< "$(run_rps "http://127.0.0.1:$port/small.txt" "$CONC_LOW")"
  read -r rps_high _      <<< "$(run_rps "http://127.0.0.1:$port/small.txt" "$CONC_HIGH")"
  bulk_1=$(run_bulk "http://127.0.0.1:$port/bulk.bin" 1)
  bulk_8=$(run_bulk "http://127.0.0.1:$port/bulk.bin" 8)

  peak_kb=$(get_mem_kb "$CURRENT_PID" "VmHWM")
  [[ "$peak_kb" -eq 0 ]] && peak_kb=$(get_mem_kb "$CURRENT_PID" "VmRSS")

  kill -- -"$CURRENT_PID" "$CURRENT_PID" 2>/dev/null || true
  wait "$CURRENT_PID" 2>/dev/null || true
  CURRENT_PID=""

  RESULTS+=("$(printf "%-11s | %8s | %8s | %10s | %8s | %11s | %10s | %10s" \
    "$srv" "$(fmt_mb "$idle_kb")" "$(fmt_mb "$peak_kb")" \
    "$rps_low" "$p99_low" "$rps_high" "${bulk_1} MB/s" "${bulk_8} MB/s")")
done

echo ""
echo "=== BENCHMARK RESULTS ($MODE | tool: wrk) ==="
printf "%-11s | %8s | %8s | %10s | %8s | %11s | %10s | %10s\n" \
  "Server" "Idle RSS" "Peak RSS" "${CONC_LOW}c RPS" "p99 Lat" "${CONC_HIGH}c RPS" "Bulk (1c)" "Bulk (8c)"
printf "%-11s-+-%8s-+-%8s-+-%10s-+-%8s-+-%11s-+-%10s-+-%10s\n" \
  "-----------" "--------" "--------" "----------" "--------" "-----------" "----------" "----------"

for row in "${RESULTS[@]}"; do
  echo "$row"
done
