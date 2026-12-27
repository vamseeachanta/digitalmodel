# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Watch-list pilot: fatpack 1.3.0 public rainflow call with residue="half"
# ABOUTME: against digitalmodel.fatigue.rainflow on the P15 matched-case histories.
"""fatpack 1.3.0 ``residue="half"`` against the repository rainflow count.

fatpack (ISC, https://github.com/gunnstein/fatpack) 1.0 to 1.3 were released
between 22 and 26 Dec 2026. Two changes matter to this repository:

* ``find_rainflow_ranges`` takes ``residue="half"`` and returns counts, so the
  residue is counted as half cycles as in ASTM E1049. In 0.8.3 the public call
  always closed the residue as full cycles, and the matched-case adapter
  (``fatpack_matched_cases.fatpack_exact``) had to call the kernel
  ``find_rainflow_cycles`` on exact reversals to get the ASTM convention.
* The default number of load classes ``k`` rose from 64 to 5000, so a default
  call shifts ranges by at most (max - min) / 5000 instead of / 64.

This script compares the public call (binned into ``k`` load classes) with
``digitalmodel.fatigue.rainflow.rainflow_count`` (exact turning points) on
the seeded histories of ``fatpack_matched_cases.random_histories`` and the
ASTM E1049 Fig. 6 history. fatpack is optional and never a dependency.

Run with fatpack 1.3.0 in an isolated environment::

    uv run --no-project --python 3.12 --no-sources \
        --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
        --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with fatpack==1.3.0 \
        python scripts/oss_pilots/fatpack_v1_half_residue.py
"""

from __future__ import annotations

import importlib.util
import inspect
import sys
from pathlib import Path

import numpy as np

_HERE = Path(__file__).resolve().parent
_spec = importlib.util.spec_from_file_location("fatpack_matched_cases", _HERE / "fatpack_matched_cases.py")
mc = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("fatpack_matched_cases", mc)
_spec.loader.exec_module(mc)

#: Load-class counts compared: the 1.x default and a fine grid.
K_VALUES = (5000, 2**16)
DETAIL, ENV = "D", "air"


def has_half_residue(fp) -> bool:
    """True when ``find_rainflow_ranges`` accepts ``residue`` (fatpack >= 1.0)."""
    return "residue" in inspect.signature(fp.find_rainflow_ranges).parameters


def fatpack_half(y, k: int) -> list[tuple[float, float, float]]:
    """(range, mean, count) rows from the public call with ``residue="half"``."""
    import fatpack

    ranges, means, counts = fatpack.find_rainflow_ranges(
        np.asarray(y, float), k=k, return_means=True, residue="half")
    return list(zip(np.asarray(ranges, float), np.asarray(means, float), np.asarray(counts, float)))


def compare(y, k: int) -> dict:
    """Totals, Miner damage ratio and the range shift bound for one history."""
    y = np.asarray(y, float)
    ours = mc.ours_rows(y)
    theirs = fatpack_half(y, k)
    r_o, n_o = np.array([r for r, _m, _n in ours]), np.array([n for _r, _m, n in ours])
    r_f, n_f = np.array([r for r, _m, _n in theirs]), np.array([n for _r, _m, n in theirs])
    d_o = mc.ours_miner(DETAIL, ENV, r_o, n_o)
    d_f = mc.ours_miner(DETAIL, ENV, r_f, n_f)
    return {
        "k": k,
        "cycles_ours": float(n_o.sum()),
        "cycles_fatpack": float(n_f.sum()),
        "max_range_ours": float(r_o.max()),
        "max_range_fatpack": float(r_f.max()),
        "class_width": float((y.max() - y.min()) / k),
        "damage_ratio": d_f / d_o,
    }


def astm_fig6_default() -> tuple[dict[float, float], dict[float, float]]:
    """Fig. 6 range table from the default-k call with half residue, and the hand table."""
    rows = fatpack_half(mc.ASTM_FIG6, k=5000)
    got: dict[float, float] = {}
    for r, _m, n in rows:
        key = round(float(r), 2)
        got[key] = got.get(key, 0.0) + n
    return dict(sorted(got.items())), mc.ASTM_FIG6_TABLE


def main() -> int:
    import fatpack

    if not has_half_residue(fatpack):
        print(f"fatpack {fatpack.__version__} has no residue argument; needs 1.0 or later")
        return 1
    print(f"fatpack {fatpack.__version__}; Miner damage with DNV-RP-C203 {DETAIL} {ENV} (repository curve)")
    got, hand = astm_fig6_default()
    print(f"ASTM Fig. 6, k=5000, half residue (ranges to 0.01): {got}; hand: {hand}")
    print("| history | k | cycles, repository | cycles, fatpack | max range, repository | max range, fatpack | class width | damage fatpack / repository |")
    print("|---|---:|---:|---:|---:|---:|---:|---:|")
    for name, y in mc.random_histories().items():
        for k in K_VALUES:
            c = compare(y, k)
            print(f"| {name} | {k} | {c['cycles_ours']:.1f} | {c['cycles_fatpack']:.1f} | "
                  f"{c['max_range_ours']:.4f} | {c['max_range_fatpack']:.4f} | "
                  f"{c['class_width']:.2e} | {c['damage_ratio']:.6f} |")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
