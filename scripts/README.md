# Scripts

## `test-functional.sh`

Verifies directory indexing, static file delivery, URL-decoded spaces, 404s, hidden-file/path-traversal blocking, `HEAD` responses, HTTP/1.1 keep-alive connection reuse, and 5 MB binary SHA-256 integrity. Exits non-zero on failure.

    ./scripts/test-functional.sh

## `bench.sh`

Benchmarks `hs-ttp` (by default) or all installed comparison servers (`darkhttpd`, `lighttpd`, `miniserve`, `caddy`, `nginx`, `apache2`/`httpd`, `busybox`, `python3`) using `wrk` keep-alive connections, and writes a timestamped CSV to `scripts/runs/`.

    ./scripts/bench.sh                    # Standard: hs-ttp only (5s runs, 50c/250c, 50MB bulk)
    ./scripts/bench.sh --light            # Low-RAM/mobile: hs-ttp only (2s runs, 10c/50c, 10MB bulk)
    ./scripts/bench.sh --light --all      # Benchmark hs-ttp + all installed opponents
    ./scripts/bench.sh --label nodelay    # Tag the CSV and plot point with a custom label

### Parameters & Metrics

* **CSV output (`scripts/runs/`)**: Git-ignored CSV files capturing `timestamp`, `host`, `arch`, `hsttp_version`, `git_rev`, `label`, `mode`, `server`, `idle_rss_kb`, `peak_rss_kb`, `rps_low`, `p99_low_ms`, `rps_high`, `p99_high_ms`, `bulk_1c_mbps`, and `bulk_8c_mbps`.
* **RSS (Resident Set Size)**: Physical RAM actively used by the server process (`/proc/<pid>/status`). `Idle RSS` (`VmRSS`) is measured right after warmup; `Peak RSS` (`VmHWM`) is peak physical RAM during the run.
* **RPS & Bulk**: Completed requests/sec (`CONC_LOW` and `CONC_HIGH`), 99th-percentile latency (`p99 Lat`), and bulk transfer throughput (`Bulk (1c)` and `Bulk (8c)` in `MB/s`).

## `plot.py`

Reads CSVs from `scripts/runs/`, prints ASCII bar comparisons in the terminal, and writes an HTML/SVG progression report (`scripts/runs/report.html`) plotting `hs-ttp` chronologically across runs against horizontal reference lines from the latest opponent run on the same host and profile.

    ./scripts/plot.py                     # Plot all runs grouped by host and profile
    ./scripts/plot.py --log               # Use logarithmic Y-axis (helpful before TCP_NODELAY)
    ./scripts/plot.py --mode light        # Filter to light runs only

## Dependencies

Ensure `hs-ttp` and `wrk` are on your `PATH` (e.g., `~/.local/bin`).

**Raspberry Pi OS / Debian:**

    sudo apt update && sudo apt install -y wrk apache2 darkhttpd lighttpd nginx caddy busybox python3

**Fedora (`dev` Distrobox):**

    sudo dnf install -y gcc make perl-core git darkhttpd httpd lighttpd nginx caddy busybox python3
    git clone https://github.com/wg/wrk.git /tmp/wrk && make -C /tmp/wrk -j"$(nproc)"
    mkdir -p ~/.local/bin && cp /tmp/wrk/wrk ~/.local/bin/ && rm -rf /tmp/wrk

*(Optional: `cargo install miniserve` if Rust/Cargo is installed.)*

**Termux (Android):**

    pkg update && pkg install -y clang make git openssl luajit apache2 darkhttpd lighttpd nginx miniserve caddy busybox python
    git clone https://github.com/wg/wrk.git "$TMPDIR/wrk"
    make -C "$TMPDIR/wrk" -j"$(nproc)" CC=clang WITH_OPENSSL="$PREFIX" WITH_LUAJIT="$PREFIX" CFLAGS="-I$PREFIX/include/luajit-2.1"
    cp "$TMPDIR/wrk/wrk" "$PREFIX/bin/" && rm -rf "$TMPDIR/wrk"
