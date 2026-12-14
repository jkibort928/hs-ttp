# Benchmark Scripts

Benchmarks `hs-ttp` against other local HTTP servers (`darkhttpd`, `lighttpd`, `miniserve`, `caddy`, `nginx`, `apache2`/`httpd`, `busybox`, `python3`), skipping any that aren't installed.

## Usage

    ./scripts/bench.sh          # Standard: 5s runs, 50c/250c concurrency, 50MB bulk payload
    ./scripts/bench.sh --light  # Low-RAM/mobile: 2s runs, 10c/50c concurrency, 10MB bulk payload

## Parameters & Metrics

* **Config variables** (top of `scripts/bench.sh`): `BASE_PORT` (`18080`), `DURATION`, `CONC_LOW`, `CONC_HIGH`, `BULK_MB`.
* **Storage & load tool**: Uses `/dev/shm` when available to avoid disk bottlenecks, and selects the first available generator from `wrk` -> `hey` -> `ab` -> `curl`.
* **Columns**: `Idle RSS` / `Peak RSS` (from `/proc/<pid>/status`), baseline & high-concurrency `RPS`, `p99 Lat`, and `Bulk (1c)` / `Bulk (8c)` throughput (`MB/s`).

## Dependencies

Ensure `hs-ttp` is on your `PATH` (e.g., `~/.local/bin`).

**Raspberry Pi OS / Debian:**

    sudo apt update && sudo apt install -y wrk hey apache2-utils apache2 darkhttpd lighttpd nginx caddy busybox python3

**Fedora (`dev` Distrobox):**

    sudo dnf install -y wrk hey httpd-tools httpd lighttpd nginx caddy busybox python3

**Termux (Android):**

    pkg update && pkg install -y wrk hey apache2 darkhttpd lighttpd nginx miniserve busybox python
