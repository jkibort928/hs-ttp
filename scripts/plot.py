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
    "apache2": "#0284c7",
    "darkhttpd": "#0d9488",
    "miniserve": "#db2777",
    "busybox": "#ca8a04",
    "python3": "#64748b",
}

def load_runs(pattern):
    runs = []
    for path in sorted(glob.glob(pattern)):
        with open(path, newline="") as f:
            rows = list(csv.DictReader(f))
        if rows:
            runs.append((path, rows))
    runs.sort(key=lambda item: item[1][0].get("timestamp", os.path.basename(item[0])))
    return runs

def split_point_lines(hs_row):
    ver = hs_row.get("hsttp_version") or "unknown"
    rev = hs_row.get("git_rev") or "nogit"
    short_rev = rev.replace("-dirty", "*")
    lbl = hs_row.get("label") or ""
    default_tag = f"v{ver}@{rev}"

    if lbl and lbl != default_tag and lbl != rev:
        line1 = lbl
        line2 = f"v{ver} · {short_rev}"
    else:
        line1 = f"v{ver}"
        line2 = short_rev
    return line1, line2

def disambiguate_labels(points):
    counts = Counter((p["line1"], p["line2"]) for p in points)
    seen = Counter()
    for p in points:
        key = (p["line1"], p["line2"])
        if counts[key] > 1:
            seen[key] += 1
            p["line2_disp"] = f"{p['line2']} #{seen[key]}"
        else:
            p["line2_disp"] = p["line2"]
        p["display_label"] = f"{p['line1']} ({p['line2_disp']})"

def ascii_summary(title, points, opponents, metric_key, unit, lower_better=False):
    direction = "lower is better" if lower_better else "higher is better"
    print(f"\n=== {title} ({direction}) ===")
    all_vals = [p[metric_key] for p in points] + list(opponents.values())
    max_val = max(all_vals, default=0) or 1
    width = 34
    for p in points:
        val = p[metric_key]
        bar = "#" * max(int(round((val / max_val) * width)), 1 if val > 0 else 0)
        print(f"  [hs-ttp] {p['display_label']:<24} | {bar:<34} {val:>10.2f} {unit}")
    for srv, val in sorted(opponents.items(), key=lambda kv: kv[1], reverse=lower_better):
        bar = "-" * max(int(round((val / max_val) * width)), 1 if val > 0 else 0)
        print(f"  [ref]    {srv:<24} | {bar:<34} {val:>10.2f} {unit}")

def render_chart_card(title, points, opponents, metric_key, unit, lower_better=False, log_scale=False):
    if not points:
        return ""

    w, h = 540, 242
    pad_l, pad_r, pad_t, pad_b = 64, 28, 18, 56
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
        max_v = max(raw_vals) * 1.15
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

    delta_html = ""
    if n >= 2:
        prev_v = points[-2][metric_key]
        curr_v = points[-1][metric_key]
        if prev_v > 0:
            pct = ((curr_v - prev_v) / prev_v) * 100.0
            improved = (pct < -1.0) if lower_better else (pct > 1.0)
            regressed = (pct > 1.0) if lower_better else (pct < -1.0)
            color = "#15803d" if improved else ("#b91c1c" if regressed else "#64748b")
            sign = "+" if pct >= 0 else ""
            delta_html = f'<span title="Latest run vs. previous run" style="font-size:12px;font-weight:600;color:{color};">{sign}{pct:.1f}%</span>'

    direction = "lower is better" if lower_better else "higher is better"
    scale_note = " &middot; log" if log_scale else ""
    line_color = "#2563eb"

    grad_id = f"barGrad_{abs(hash((title, metric_key, lower_better)))}"
    top_hex = "#ef4444" if lower_better else "#22c55e"
    bot_hex = "#22c55e" if lower_better else "#ef4444"

    svg = [
        f'<svg viewBox="0 0 {w} {h}" xmlns="http://www.w3.org/2000/svg" '
        f'style="width:100%;height:auto;display:block;font-family:system-ui,-apple-system,sans-serif;">',
        f'<defs><linearGradient id="{grad_id}" x1="0" y1="0" x2="0" y2="1">'
        f'<stop offset="0%" stop-color="{top_hex}"/>'
        f'<stop offset="50%" stop-color="#eab308"/>'
        f'<stop offset="100%" stop-color="{bot_hex}"/>'
        f'</linearGradient></defs>',
        # Thin vertical gradient bar on left edge of plot
        f'<rect x="{pad_l + plot_w + 4}" y="{pad_t}" width="4" height="{plot_h}" rx="2" fill="url(#{grad_id})" opacity="0.85">'
        f'<title>{html.escape(direction.capitalize())} (green = better, red = worse)</title></rect>',
        f'<line x1="{pad_l}" y1="{pad_t + plot_h}" x2="{pad_l + plot_w}" y2="{pad_t + plot_h}" stroke="#cbd5e1"/>',
    ]

    for tv in ticks:
        yp = y_pos(tv)
        svg.append(f'<line x1="{pad_l}" y1="{yp:.1f}" x2="{pad_l + plot_w}" y2="{yp:.1f}" stroke="#f1f5f9"/>')
        lbl = f"{tv:.0f}" if tv >= 10 else f"{tv:.2f}"
        svg.append(f'<text x="{pad_l - 8}" y="{yp + 3.5:.1f}" font-size="10" text-anchor="end" fill="#64748b">{lbl}</text>')

    sorted_opps = sorted(opponents.items(), key=lambda kv: kv[1], reverse=not lower_better)
    for srv, val in sorted_opps:
        yp = y_pos(val)
        col = OPPONENT_COLORS.get(srv, "#64748b")
        svg.append(f'<line x1="{pad_l}" y1="{yp:.1f}" x2="{pad_l + plot_w}" y2="{yp:.1f}" stroke="{col}" stroke-width="1.25" stroke-dasharray="4,4" opacity="0.65"/>')

    coords = [(x_pos(i), y_pos(p[metric_key]), p) for i, p in enumerate(points)]
    if len(coords) > 1:
        poly = " ".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
        svg.append(f'<polyline fill="none" stroke="{line_color}" stroke-width="2.25" points="{poly}"/>')

    for i, (xp, yp, p) in enumerate(coords):
        val = p[metric_key]
        tip = f"{p['display_label']} | v{p['version']} @ {p['git_rev']} | {p['timestamp']} | {val:.2f} {unit}"
        escaped_tip = html.escape(tip)
        anchor = "start" if (n > 1 and i == 0) else ("end" if (n > 1 and i == n - 1) else "middle")

        # Visible dot + larger invisible hit target for easy hover
        svg.append(f'<circle cx="{xp:.1f}" cy="{yp:.1f}" r="3.8" fill="{line_color}" stroke="#fff" stroke-width="1.5"/>')
        svg.append(f'<circle cx="{xp:.1f}" cy="{yp:.1f}" r="12" fill="transparent" style="cursor:pointer;"><title>{escaped_tip}</title></circle>')

        # Value label above dot
        svg.append(f'<text x="{xp:.1f}" y="{yp - 8:.1f}" font-size="10.5" font-weight="600" text-anchor="middle" fill="#0f172a">{val:.1f}<title>{escaped_tip}</title></text>')

        # Two-line X-axis label (line 1: version/label, line 2: short hash) with tooltip
        l1 = p["line1"] if len(p["line1"]) <= 16 else p["line1"][:14] + ".."
        l2 = p["line2_disp"] if len(p["line2_disp"]) <= 16 else p["line2_disp"][:14] + ".."
        base_y = pad_t + plot_h + 15
        svg.append(
            f'<text x="{xp:.1f}" y="{base_y}" font-size="10" text-anchor="{anchor}" style="cursor:help;">'
            f'<title>{escaped_tip}</title>'
            f'<tspan x="{xp:.1f}" dy="0" font-weight="600" fill="#334155">{html.escape(l1)}</tspan>'
            f'<tspan x="{xp:.1f}" dy="12" font-family="ui-monospace,SFMono-Regular,Menlo,monospace" font-size="9.5" fill="#64748b">{html.escape(l2)}</tspan>'
            f'</text>'
        )

    svg.append("</svg>")

    legend_items = [
        f'<span style="display:inline-flex;align-items:center;gap:5px;font-weight:600;color:#0f172a;">'
        f'<span style="width:12px;height:2.5px;background:{line_color};display:inline-block;"></span>hs-ttp</span>'
    ]
    for srv, val in sorted_opps:
        col = OPPONENT_COLORS.get(srv, "#64748b")
        legend_items.append(
            f'<span style="display:inline-flex;align-items:center;gap:5px;color:#475569;">'
            f'<span style="width:12px;border-top:1.5px dashed {col};display:inline-block;"></span>'
            f'{html.escape(srv)} <span style="color:#94a3b8;">({val:.0f})</span></span>'
        )

    return (
        f'<div style="background:#fff;border:1px solid #e2e8f0;border-radius:8px;padding:14px 16px;">'
        f'<div style="display:flex;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:4px;">'
        f'<div><span style="font-size:13.5px;font-weight:600;color:#0f172a;">{html.escape(title)}</span> '
        f'<span style="font-size:11.5px;color:#64748b;">({direction}{scale_note})</span></div>'
        f'{delta_html}</div>'
        + "\n".join(svg)
        + f'<div style="display:flex;flex-wrap:wrap;gap:6px 12px;margin-top:6px;padding-top:8px;border-top:1px solid #f1f5f9;font-size:11px;">'
        + "".join(legend_items)
        + "</div></div>"
    )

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

    groups = defaultdict(list)
    for path, rows in runs:
        m = rows[0]
        groups[(m.get("host", "unknown"), m.get("arch", "unknown"), m.get("mode", "unknown"))].append((path, rows))

    html_sections = []
    for (host, arch, mode), group_runs in sorted(groups.items()):
        points = []
        latest_opponents = {}

        for path, rows in group_runs:
            for r in rows:
                srv = r["server"]
                if srv == "hs-ttp":
                    l1, l2 = split_point_lines(r)
                    points.append({
                        "timestamp": r.get("timestamp", ""),
                        "version": r.get("hsttp_version", "unknown"),
                        "git_rev": r.get("git_rev", "nogit"),
                        "line1": l1,
                        "line2": l2,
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
        ascii_summary(f"Tail Latency p99 ({conc_lo}c)", points, opp_metric("p99_low_ms"), "p99_low_ms", "ms", lower_better=True)
        ascii_summary("Bulk Throughput (8 connections)", points, opp_metric("bulk_8c_mbps"), "bulk_8c_mbps", "MB/s")

        cards = [
            render_chart_card(f"High-Concurrency Throughput ({conc_hi}c)", points, opp_metric("rps_high"), "rps_high", "RPS", log_scale=args.log),
            render_chart_card(f"Low-Concurrency Throughput ({conc_lo}c)", points, opp_metric("rps_low"), "rps_low", "RPS", log_scale=args.log),
            render_chart_card(f"Tail Latency p99 ({conc_lo}c)", points, opp_metric("p99_low_ms"), "p99_low_ms", "ms", lower_better=True, log_scale=args.log),
            render_chart_card("Bulk Throughput (8 connections)", points, opp_metric("bulk_8c_mbps"), "bulk_8c_mbps", "MB/s", log_scale=args.log),
            render_chart_card("Bulk Throughput (1 connection)", points, opp_metric("bulk_1c_mbps"), "bulk_1c_mbps", "MB/s", log_scale=args.log),
            render_chart_card("Peak Memory (RSS)", points, {s: float(r["peak_rss_kb"]) / 1024.0 for s, r in latest_opponents.items()}, "peak_rss_mb", "MB", lower_better=True),
        ]

        html_sections.append(
            f'<section style="margin-bottom:32px;">'
            f'<h2 style="font-size:17px;font-weight:600;color:#0f172a;margin:0 0 12px 0;">'
            f'{html.escape(host)} <span style="font-weight:400;color:#64748b;">({html.escape(arch)} &middot; {html.escape(mode)} &middot; {len(points)} runs)</span></h2>'
            f'<div style="display:grid;grid-template-columns:repeat(auto-fit,minmax(440px,1fr));gap:16px;">'
            + "\n".join(cards)
            + "</div></section>"
        )

    os.makedirs(os.path.dirname(os.path.abspath(args.out)), exist_ok=True)
    doc = (
        "<!DOCTYPE html><html><head><meta charset='utf-8'>"
        "<title>hs-ttp Benchmark Progression</title></head>"
        "<body style='max-width:1480px;margin:24px auto;padding:0 20px;background:#f8fafc;"
        "font-family:system-ui,-apple-system,sans-serif;color:#0f172a;'>"
        "<div style='margin-bottom:20px;'>"
        "<h1 style='font-size:21px;font-weight:700;margin:0 0 4px 0;'>hs-ttp Benchmark Progression</h1>"
        "<p style='color:#64748b;font-size:13px;margin:0;'>Solid blue line tracks <code>hs-ttp</code> chronologically across runs (percentage shows latest vs. previous run); dashed lines indicate latest opponent baselines. Hover any point or commit label for timestamps.</p>"
        "</div>"
        + "\n".join(html_sections) + "</body></html>\n"
    )
    with open(args.out, "w") as f:
        f.write(doc)
    print(f"\nWrote HTML/SVG report: {args.out}")

if __name__ == "__main__":
    main()
