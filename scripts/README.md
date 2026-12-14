# Scripts

## `test-functional.sh`

Verifies directory indexing, static file delivery, URL-decoded spaces, 404s, hidden-file/path-traversal blocking, `HEAD` responses, HTTP/1.1 keep-alive connection reuse, and 5 MB binary SHA-256 integrity. Exits non-zero on failure.

    ./scripts/test-functional.sh

## `bench.sh`

Benchmarks `hs-ttp` against installed local HTTP servers (`darkhttpd`, `lighttpd`, `miniserve`, `caddy`, `nginx`, `apache2`/`httpd`, `busybox`, `python3`) using `wrk` keep-alive connections, skipping any missing servers.

    ./scripts/bench.sh          # Standard: 5s runs, 50c/250c concurrency, 50MB bulk payload
    ./scripts/bench.sh --light  # Low-RAM/mobile: 2s runs, 10c/50c concurrency, 10MB bulk payload

### Parameters & Metrics

* **Config variables** (top of `scripts/bench.sh`): `BASE_PORT` (`18080`), `DURATION`, `CONC_LOW`, `CONC_HIGH`, `BULK_MB`. Uses `/dev/shm` when writable to avoid disk I/O bottlenecks.
* **RSS (Resident Set Size)**: Physical RAM actively used by the server process (`/proc/<pid>/status`). `Idle RSS` (`VmRSS`) is measured right after warmup; `Peak RSS` (`VmHWM`) is peak physical RAM during the run.
* **RPS (Requests Per Second)**: Completed HTTP requests per second at baseline (`CONC_LOW`) and high (`CONC_HIGH`) concurrency, alongside `p99 Lat` (99th-percentile latency) and `Bulk (1c)` / `Bulk (8c)` throughput (`MB/s`).

## Dependencies

Ensure `hs-ttp` and `wrk` are on your `PATH` (e.g., `~/.local/bin`).

**Raspberry Pi OS / Debian:**

    sudo apt update && sudo apt install -y wrk apache2 darkhttpd lighttpd nginx caddy busybox python3

**Fedora:**

    sudo dnf install -y gcc make perl-core git httpd lighttpd nginx caddy busybox python3
    git clone [https://github.com/wg/wrk.git](https://github.com/wg/wrk.git) /tmp/wrk && make -C /tmp/wrk -j"$(nproc)"
    mkdir -p ~/.local/bin && cp /tmp/wrk/wrk ~/.local/bin/ && rm -rf /tmp/wrk

**Termux (Android):**

    pkg update && pkg install -y clang make git openssl luajit apache2 darkhttpd lighttpd nginx miniserve busybox python
    git clone [https://github.com/wg/wrk.git](https://github.com/wg/wrk.git) "$TMPDIR/wrk"
    make -C "$TMPDIR/wrk" -j"$(nproc)" CC=clang WITH_OPENSSL="$PREFIX" WITH_LUAJIT="$PREFIX"
    cp "$TMPDIR/wrk/wrk" "$PREFIX/bin/" && rm -rf "$TMPDIR/wrk"
