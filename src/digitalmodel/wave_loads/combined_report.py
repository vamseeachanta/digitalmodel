"""Print a unit storm comparison; --write regenerates public tables and charts."""
from __future__ import annotations

import argparse
import csv
import json
from html import escape
from pathlib import Path

from digitalmodel import __version__
from digitalmodel.wave_loads.combined import comparison, profile_rows
from digitalmodel.wind.benchmark_report import render

DOCS = Path('docs/domains/environmental-loads')


def table(rows, columns):
    def cell(value):
        return f'{value:.3f}' if isinstance(value, float) else str(value)
    return '\n'.join(['| ' + ' | '.join(columns) + ' |',
                      '| ' + ' | '.join(['---']*len(columns)) + ' |'] +
                     ['| ' + ' | '.join(cell(r[c]) for c in columns) + ' |' for r in rows])


def chart(rows, label, first, second, title, legend):
    """Black outlines, solid and open bars; numerical labels and table in report."""
    scale = 540/max(r[k] for r in rows for k in (first, second))
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1100" height="{110+len(rows)*65}" role="img">',
           f'<title>{escape(title)}</title><desc>{escape(legend)}</desc>',
           '<rect width="100%" height="100%" fill="white"/>',
           '<style>text {font:14px sans-serif;fill:black}</style>',
           f'<text x="15" y="25">{escape(title)}</text>',
           f'<text x="15" y="48">{escape(legend)}</text>']
    for i, r in enumerate(rows):
        y = 70+i*65
        out.append(f'<text x="15" y="{y+20}">{escape(r[label])}</text>')
        for j, (key, fill) in enumerate(((first, 'black'), (second, 'white'))):
            width = r[key]*scale
            out.append(f'<rect x="240" y="{y+j*24}" width="{width:.3f}" height="18" fill="{fill}" stroke="black"/>')
            out.append(f'<text x="{250+width:.3f}" y="{y+j*24+14}">{r[key]:.3f}</text>')
    return '\n'.join(out+['</svg>'])


def write():
    """Always publish the fixed reference, independent of CLI project inputs."""
    DOCS.mkdir(parents=True, exist_ok=True)
    flow, storm = profile_rows(), comparison()
    for name, rows in (('flow-unit-lookup.csv', [r for d in (50., 100., 200.)
                                              for s in (.5, 1., 2.) for r in profile_rows(d, s)]),
                       ('combined-unit-lookup.csv', storm)):
        with (DOCS/name).open('w', newline='', encoding='utf-8') as stream:
            writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator='\n')
            writer.writeheader()
            writer.writerows(rows)
    (DOCS/'flow-comparison.svg').write_text(chart(flow, 'profile', 'force_over_slab', 'moment_over_slab',
        'Profile effect at common surface speed', 'Solid: force / slab; open: seabed moment / slab'), encoding='utf-8')
    (DOCS/'combined-comparison.svg').write_text(chart(storm, 'case', 'simple_force_N', 'peak_force_N',
        'Unit storm shear (N)', 'Solid: sum of separate maxima; open: phase-resolved maximum'), encoding='utf-8')
    page = DOCS/'combined-loads.md'
    last = storm[-1]
    answer = (f"Do not add separate maximum loads when waves act with a current. In this synthetic case the "
              f"simple sum gives {last['simple_force_N']/1000:.1f} kN shear and "
              f"{last['simple_moment_Nm']/1e6:.2f} MN m seabed moment. Calculated together, the loads reach "
              f"{last['peak_force_N']/1000:.1f} kN and {last['peak_moment_Nm']/1e6:.2f} MN m, so the simple sum is "
              f"{-last['force_bias_percent']:.0f}% and {-last['moment_bias_percent']:.0f}% too low. "
              "Drag follows the square of the combined velocity, and the simple sum leaves out the product of "
              "current and wave velocity. This is a load comparison, not a capacity check.")
    page.write_text(render(page.read_text(encoding='utf-8'), {
        'answer': answer,
        'profiles': table(flow, ['profile', 'force_N', 'moment_Nm', 'force_over_slab', 'moment_over_slab']),
        'storm': table(storm, list(storm[0])),
        'sources': table(flow, ['profile', 'source']),
    }), encoding='utf-8')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--input', type=Path)
    parser.add_argument('--write', action='store_true')
    args = parser.parse_args()
    if args.write:
        write()
    inputs = json.loads(args.input.read_text(encoding='utf-8')) if args.input else {}
    rows = comparison(**inputs)
    print(f'digitalmodel {__version__}; synthetic unit comparison; SI units')
    print('Airy to SWL; uniform aligned current; steady 60 s wind; no capacity verdict.')
    print('Code combination compliance and return period: not established. See combined-loads.md.')
    print(table(rows, list(rows[0])))


if __name__ == '__main__':
    main()
