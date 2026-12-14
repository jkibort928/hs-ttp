#!/usr/bin/env python3
import argparse
import csv
import glob
import html
import math
import os
import sys
from collections import Counter, defaultdict

OPPONENT_COLORS = {
    "nginx": "#dc2626",
    "lighttpd": "#ea580c",
    "caddy": "#7c3aed",
    "apache2": "#2563eb",
    "darkhttpd": "#0891b2",
    "miniserve": "#db2777",
    "busybox": "#ca8a04",
    "python3": "#6b7280",
}

def load_runs(pattern):
    runs = []
    for path in sorted(glob.glob(pattern)):
        with open(path, newline="") as f:
            rows = list(csv.DictReader(f))
        if rows:
            runs.append((path, rows))
    # Order chronologically by timestamp field
    runs.sort(key=lambda item: item[1][0].get("timestamp", os.path.basename(item[0])))
    return runs

def make_point_label(hs_row):
    ver = hs_row.get("hsttp_version") or "unknown"
    rev = hs_row.get("git_rev") or "nogit"
    lbl = hs_row.get("label") or ""
    default_tag = f"v{ver}@{rev}"
    if lbl and lbl != default_tag and lbl != rev:
        return f"{lbl} ({default_tag})"
    return default_tag

def disambiguate_labels(points):
    counts = Counter(p["base_label"] for p in points)
    seen = Counter()
    for p in points:
        base = p["base_label"]
        if counts[base] > 1:
            seen[base] += 1
            p["display_label"] = f"{base} #{seen[base]}"
        else:
            p["display_label"] = base

def ascii_summary(title, points, opponents, metric_key, unit):
    print(f"\n=== {title} ===")
    all_vals = [p[metric_key] for p in points] + list(opponents.values())
    max_val = max(all_vals, default=0) or 1
    width = 34
    for p in points:
        val = p[metric_key]
        bar = "#" * max(int(round((val / max_val) * width)), 1 if val > 0 else 0)
        print(f"  [hs-ttp] {p['display_label']:<24} | {bar:<34} {val:>10.2f} {unit}")
    for srv, val in sorted(opponents.items(), key=lambda kv: kv[1], reverse=True):
        bar = "-" * max(int(round((val / max_val) * width)), 1 if val > 0 else 0)
        print(f"  [ref]    {srv:<24} | {bar:<34} {val:>10.2f} {unit}")

def svg_line_chart(title, points, opponents, metric_key, unit, lower_better=False, log_scale=False):
    if not points:
        return ""

    w, h = 820, 320
    pad_l, pad_r, pad_t, pad_b = 78, 175, 44, 72
    plot_w = w - pad_l - pad_r
    plot_h = h - pad_t - pad_b

    raw_vals = [p[metric_key] for p in points] + list(opponents.values())
    raw_vals = [v for v in raw_vals if v > 0] or [1.0]

    if log_scale:
        min_v = min(raw_vals) * 0.7
        max_v = max(raw_vals) * 1.4
        lo = math.log10(max(min_v, 1e-3))
        hi = math.log10(max(max_v, 1e-2))
        if hi - lo < 0.5:
            hi = lo + 0.5
        def y_pos(v):
            lv = math.log10(max(v, 1e-3))
            return pad_t + plot_h - ((lv - lo) / (hi - lo)) * plot_h
        ticks = []
        p10 = math.floor(lo)
        while p10 <= math.ceil(hi):
            val = 10 ** p10
            if 10 ** lo <= val <= 10 ** hi:
                ticks.append(val)
            p10 += 1
        if len(ticks) < 2:
            ticks = [min(raw_vals), max(raw_vals)]
    else:
        max_v = max(raw_vals) * 1.12
        if max_v <= 0:
            max_v = 1.0
        def y_pos(v):
            return pad_t + plot_h - (v / max_v) * plot_h
        ticks = [max_v * i / 4.0 for i in range(5)]

    n = len(points)
    def x_pos(i):
        if n == 1:
            return pad_l + plot_w / 2.0
        return pad_l + (i / (n - 1)) * plot_w

    direction = "lower is better" if lower_better else "higher is better"
    scale_note = " | log scale" if log_scale else ""
    out = [
        f'<svg width="{w}" height="{h}" viewBox="0 0 {w} {h}" xmlns="http://www.w3.org/2000/svg" '
        f'style="background:#fff;border:1px solid #e5e7eb;border-radius:8px;margin:12px 0;font-family:system-ui,sans-serif;">',
        f'<text x="16" y="26" font-size="14" font-weight="600" fill="#111827">{html.escape(title)} ({direction}{scale_note})</text>',
        f'<rect x="{pad_l}" y="{pad_t}" width="{plot_w}" height="{plot_h}" fill="#fafafa" stroke="#e5e7eb"/>',
    ]

    # Gridlines & Y-axis ticks
    for tv in ticks:
        yp = y_pos(tv)
        out.append(f'<line x1="{pad_l}" y1="{yp:.1f}" x2="{pad_l + plot_w}" y2="{yp:.1f}" stroke="#e5e7eb" stroke-dasharray="2,2"/>')
        lbl = f"{tv:.0f}" if tv >= 10 else f"{tv:.2f}"
        out.append(f'<text x="{pad_l - 8}" y="{yp + 4:.1f}" font-size="11" text-anchor="end" fill="#6b7280">{lbl}</text>')

    # Opponent horizontal reference lines
    sorted_opps = sorted(opponents.items(), key=lambda kv: kv[1], reverse=True)
    legend_y = pad_t + 14
    out.append(f'<line x1="{pad_l + plot_w + 14}" y1="{legend_y - 4}" x2="{pad_l + plot_w + 34}" y2="{legend_y - 4}" stroke="#16a34a" stroke-width="3"/>')
    out.append(f'<text x="{pad_l + plot_w + 40}" y="{legend_y}" font-size="11" font-weight="600" fill="#111827">hs-ttp</text>')
    legend_y += 18

    for srv, val in sorted_opps:
        yp = y_pos(val)
        col = OPPONENT_COLORS.get(srv, "#6b7280")
        out.append(f'<line x1="{pad_l}" y1="{yp:.1f}" x2="{pad_l + plot_w}" y2="{yp:.1f}" stroke="{col}" stroke-width="1.5" stroke-dasharray="6,4" opacity="0.85"/>')
        out.append(f'<line x1="{pad_l + plot_w + 14}" y1="{legend_y - 4}" x2="{pad_l + plot_w + 34}" y2="{legend_y - 4}" stroke="{col}" stroke-width="1.5" stroke-dasharray="5,3"/>')
        out.append(f'<text x="{pad_l + plot_w + 40}" y="{legend_y}" font-size="11" fill="#374151">{html.escape(srv)} ({val:.1f})</text>')
        legend_y += 17

    # hs-ttp progression line & markers
    coords = [(x_pos(i), y_pos(p[metric_key]), p) for i, p in enumerate(points)]
    if len(coords) > 1:
        poly = " ".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
        out.append(f'<polyline fill="none" stroke="#16a34a" stroke-width="2.5" points="{poly}"/>')

    for i, (xp, yp, p) in enumerate(coords):
        val = p[metric_key]
        tip = f"{p['display_label']} | {p['timestamp']} | {val:.2f} {unit}"
        out.append(f'<circle cx="{xp:.1f}" cy="{yp:.1f}" r="4.5" fill="#16a34a" stroke="#fff" stroke-width="1.5"><title>{html.escape(tip)}</title></circle>')
        out.append(f'<text x="{xp:.1f}" y="{yp - 9:.1f}" font-size="11" font-weight="600" text-anchor="middle" fill="#15803d">{val:.1f}</text>')
        # X-axis label (rotated slightly if crowded)
        lbl = p["display_label"]
        if len(lbl) > 22:
            lbl = lbl[:20] + ".."
        out.append(
            f'<text x="{xp:.1f}" y="{pad_t + plot_h + 16}" font-size="10" text-anchor="end" '
            f'transform="rotate(-25 {xp:.1f},{pad_t + plot_h + 16})" fill="#374151">{html.escape(lbl)}</text>'
        )

    out.append("</svg>")
    return "\n".join(out)

def main():
    script_dir = os.path.dirname(os.path.abspath(__file__))
    default_glob = os.path.join(script_dir, "runs", "*.csv")

    ap = argparse.ArgumentParser(description="Visualize hs-ttp progression against static opponent baselines")
    ap.add_argument("files", nargs="*", help="Specific CSV files (defaults to all scripts/runs/*.csv)")
    ap.add_argument("--mode", choices=["light", "standard"], help="Filter by benchmark profile")
    ap.add_argument("--host", help="Filter by hostname")
    ap.add_argument("--log", action="store_true", help="Use logarithmic Y-axis scale")
    ap.add_argument("--out", default=os.path.join(script_dir, "runs", "report.html"), help="Output HTML report path")
    args = ap.parse_args()

    if args.files:
        runs = []
        for p in sorted(args.files):
            with open(p, newline="") as f:
                rows = list(csv.DictReader(f))
            if rows:
                runs.append((p, rows))
        runs.sort(key=lambda item: item[1][0].get("timestamp", os.path.basename(item[0])))
    else:
        runs = load_runs(default_glob)

    if args.mode:
        runs = [(p, r) for p, r in runs if r[0].get("mode") == args.mode]
    if args.host:
        runs = [(p, r) for p, r in runs if r[0].get("host") == args.host]

    if not runs:
        print("No matching CSV runs found in scripts/runs/.", file=sys.stderr)
        sys.exit(1)

    # Group by (host, arch, mode)
    groups = defaultdict(list)
    for path, rows in runs:
        m = rows[0]
        groups[(m.get("host", "unknown"), m.get("arch", "unknown"), m.get("mode", "unknown"))].append((path, rows))

    html_sections = []
    for (host, arch, mode), group_runs in sorted(groups.items()):
        points = []
        latest_opponents = {}  # server -> latest row

        for path, rows in group_runs:
            for r in rows:
                srv = r["server"]
                if srv == "hs-ttp":
                    points.append({
                        "timestamp": r.get("timestamp", ""),
                        "base_label": make_point_label(r),
                        "conc_low": r.get("conc_low", "?"),
                        "conc_high": r.get("conc_high", "?"),
                        "rps_low": float(r["rps_low"]),
                        "rps_high": float(r["rps_high"]),
                        "p99_low_ms": float(r["p99_low_ms"]),
                        "bulk_1c_mbps": float(r["bulk_1c_mbps"]),
                        "bulk_8c_mbps": float(r["bulk_8c_mbps"]),
                        "peak_rss_mb": float(r["peak_rss_kb"]) / 1024.0,
                    })
                else:
                    latest_opponents[srv] = r

        if not points:
            continue

        disambiguate_labels(points)
        conc_lo = points[-1]["conc_low"]
        conc_hi = points[-1]["conc_high"]

        def opp_metric(key):
            return {srv: float(row[key]) for srv, row in latest_opponents.items()}

        print(f"\n############################################################")
        print(f"Environment: {host} ({arch}) | Profile: {mode} | Runs: {len(points)}")
        print(f"############################################################")

        ascii_summary(f"High-Concurrency Throughput ({conc_hi}c RPS)", points, opp_metric("rps_high"), "rps_high", "req/s")
        ascii_summary(f"Tail Latency p99 ({conc_lo}c)", points, opp_metric("p99_low_ms"), "p99_low_ms", "ms")
        ascii_summary("Bulk Throughput (8 connections)", points, opp_metric("bulk_8c_mbps"), "bulk_8c_mbps", "MB/s")

        html_sections.append(f"<h2>{html.escape(host)} ({html.escape(arch)}) &mdash; {html.escape(mode)} profile ({len(points)} run(s))</h2>")
        html_sections.append(svg_line_chart(f"High-Concurrency Throughput ({conc_hi}c)", points, opp_metric("rps_high"), "rps_high", "RPS", log_scale=args.log))
        html_sections.append(svg_line_chart(f"Low-Concurrency Throughput ({conc_lo}c)", points, opp_metric("rps_low"), "rps_low", "RPS", log_scale=args.log))
        html_sections.append(svg_line_chart(f"Tail Latency p99 ({conc_lo}c)", points, opp_metric("p99_low_ms"), "p99_low_ms", "ms", lower_better=True, log_scale=args.log))
        html_sections.append(svg_line_chart("Bulk Throughput (8 connections)", points, opp_metric("bulk_8c_mbps"), "bulk_8c_mbps", "MB/s", log_scale=args.log))
        html_sections.append(svg_line_chart("Bulk Throughput (1 connection)", points, opp_metric("bulk_1c_mbps"), "bulk_1c_mbps", "MB/s", log_scale=args.log))
        html_sections.append(svg_line_chart("Peak Memory (RSS)", points, {s: float(r["peak_rss_kb"]) / 1024.0 for s, r in latest_opponents.items()}, "peak_rss_mb", "MB", lower_better=True))

    os.makedirs(os.path.dirname(os.path.abspath(args.out)), exist_ok=True)
    doc = (
        "<!DOCTYPE html><html><head><meta charset='utf-8'>"
        "<title>hs-ttp Benchmark Progression</title></head>"
        "<body style='max-width:860px;margin:24px auto;padding:0 16px;background:#f9fafb;"
        "font-family:system-ui,sans-serif;color:#111827;'>"
        "<h1>hs-ttp Benchmark Progression</h1>"
        "<p style='color:#4b5563;font-size:14px;'>Green solid line tracks <code>hs-ttp</code> chronologically across commits/labels. "
        "Dashed horizontal lines show the latest baseline recorded for each opponent on the same host and profile.</p>"
        + "\n".join(html_sections) + "</body></html>\n"
    )
    with open(args.out, "w") as f:
        f.write(doc)
    print(f"\nWrote HTML/SVG report: {args.out}")

if __name__ == "__main__":
    main()
