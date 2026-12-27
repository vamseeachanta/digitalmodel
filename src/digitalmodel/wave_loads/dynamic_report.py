"""Regenerate public unit response CSVs, monochrome SVGs and table views."""
import argparse
import csv
import json
from pathlib import Path
import numpy as np
from digitalmodel import __version__
from .dynamic import study, summarize


def write_csv(path, rows):
    with path.open('w', newline='', encoding='utf-8') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def chart(path, rows, metric, title):
    groups = ['wind', 'wave_current', 'combined']
    damping_values = sorted({r['damping_ratio'] for r in rows})
    patterns = ['', '8,4', '2,3', '8,3,2,3', '12,4,3,4,3,4']
    if len(damping_values) > len(patterns):
        raise ValueError('charts support at most five damping curves')
    lo, hi = min(r['period_s'] for r in rows), max(r['period_s'] for r in rows)
    if lo == hi:
        lo, hi = lo/2, hi*2
    svg = ['<svg xmlns="http://www.w3.org/2000/svg" width="1050" height="400" viewBox="0 0 1050 400">',
           '<rect width="1050" height="400" fill="white"/>',
           f'<text x="25" y="24" font-size="18">{title}</text>']
    for panel, case in enumerate(groups):
        group = [r for r in rows if r['case'] == case]
        ymax = max(r[metric+'_mean'] for r in group)*1.1
        x0 = 50+panel*345
        x = lambda t: x0+270*np.log(t/lo)/np.log(hi/lo)
        y = lambda v: 310-240*v/ymax
        svg.append(f'<text x="{x0}" y="50">{case}</text>')
        for value in np.linspace(0, ymax, 5):
            svg.append(f'<path d="M{x0} {y(value)}h270" stroke="#ddd"/><text x="{x0-35}" y="{y(value)}" font-size="10">{value:.2g}</text>')
        for t in sorted({lo, hi} | {t for t in [1, 10, 100, 200] if lo < t < hi}):
            svg.append(f'<text x="{x(t)-8}" y="330" font-size="11">{t}</text>')
        for damping, dash in zip(damping_values, patterns):
            data = sorted([r for r in group if r['damping_ratio'] == damping], key=lambda r:r['period_s'])
            points = ' '.join(f"{x(r['period_s']):.2f},{y(r[metric+'_mean']):.2f}" for r in data)
            svg.append(f'<polyline points="{points}" fill="none" stroke="black" stroke-width="1.5" stroke-dasharray="{dash}"/>')
        svg.append(f'<text x="{x0+60}" y="350">Natural period (s), log scale</text>')
    for i, (damping, dash) in enumerate(zip(damping_values, patterns)):
        label = f'{damping:g}' if damping == 0 else f'{100*damping:g}%'
        svg.append(f'<path d="M{100+i*180} 380h55" stroke="black" stroke-dasharray="{dash}"/><text x="{160+i*180}" y="385">{label}</text>')
    path.write_text('\n'.join(svg+['</svg>']), encoding='utf-8')


def main():
    parser = argparse.ArgumentParser(__doc__)
    parser.add_argument('--input', type=Path, required=True)
    parser.add_argument('--output', type=Path, default=Path('docs/domains/environmental-loads'))
    parser.add_argument('--duration-check', action='store_true', help='compare 1, 2 and 4 hour wind at 200 s and 1 percent damping')
    args = parser.parse_args()
    config = json.loads(args.input.read_text())
    if args.duration_check:
        results = []
        for duration in (3600, 7200, 14400):
            cfg = dict(config, periods_s=[200], damping_ratios=[.01], duration_s=duration)
            row = next(r for r in summarize(study(cfg)) if r['case'] == 'wind')
            results.append(dict(duration_s=duration, **row))
        args.output.mkdir(parents=True, exist_ok=True)
        write_csv(args.output/'dynamic-duration.csv', results)
        return
    rows = study(config)
    summary = summarize(rows)
    args.output.mkdir(parents=True, exist_ok=True)
    write_csv(args.output/'dynamic-seeds.csv', rows)
    write_csv(args.output/'dynamic-lookup.csv', summary)
    for metric, title in [('amplification_peak', 'Peak response / static response to peak force'),
                          ('amplification_30s', 'Peak response / static response to steady 30 s wind')]:
        chart(args.output/(metric+'.svg'), summary, metric, title)
    table = ['# Dynamic response table views', '', '| Case | T (s) | Damping | Mean x (m) | Peak x (m) | Peak/static peak, mean +/- SD | Peak/static 30 s, mean +/- SD |', '|---|---:|---:|---:|---:|---:|---:|']
    for r in summary:
        table.append(f"| {r['case']} | {r['period_s']} | {100*r['damping_ratio']:g}% | {r['mean_response_m_mean']:.5g} | {r['peak_response_m_mean']:.5g} | {r['amplification_peak_mean']:.4f} +/- {r['amplification_peak_sd']:.4f} | {r['amplification_30s_mean']:.4f} +/- {r['amplification_30s_sd']:.4f} |")
    table += ['', 'Table 1. Both figures in numerical form. Peak displacement is the seed mean of absolute peaks. CSV includes force statistics and min/max scatter. Wave-current repeats identically across seeds.']
    (args.output/'dynamic-tables.md').write_text('\n'.join(table)+'\n', encoding='utf-8')
    report = args.output/'dynamic-check.md'
    if report.exists():
        selected = [table[2], table[3]]
        for row, line in zip(summary, table[4:]):
            if row['period_s'] in (16, 200) and row['damping_ratio'] in (.01, .2):
                selected.append(line)
        text = report.read_text(encoding='utf-8')
        start, end = '<!-- generated:dynamic-summary -->', '<!-- /generated:dynamic-summary -->'
        before, rest = text.split(start)
        _, after = rest.split(end)
        report.write_text(before+start+'\n'+'\n'.join(selected)+'\n'+end+after, encoding='utf-8')
    print('digitalmodel', __version__, 'rows', len(rows))


if __name__ == '__main__':
    main()
