"""Compare the GM-only screen with sampled integrated GZ roll (#9478).

For random GZ curves with a first-exit limit at 0.9-1.1 x GM phi, the script
runs `damaged_ship_roll` twice on the same case: with GM and the verified 10% limit
(screening answer) and with the GZ table (time integration). The integration
lifts the 15 deg and wall-rise bounds so that only steady peaks are compared, and
also starts from 1.0 and 1.5 x the screening roll to look for an upper branch.
It reports, for screening answers inside the engine's limits, the smallest
reported/integrated ratio (below 1 means not bounded) and the largest difference.

    python scripts/reusable/damaged_roll_band_sweep.py --cases 2400 --seed 4
    python scripts/reusable/damaged_roll_band_sweep.py --cases 1600 --seed 5 --edge
"""

from __future__ import annotations

import argparse
import json
import math
import random
import warnings
from multiprocessing import Pool

warnings.filterwarnings("ignore")

from digitalmodel.naval_architecture import damaged_ship_roll as roll  # noqa: E402
from digitalmodel.naval_architecture.vessel_stability_screening import (  # noqa: E402
    GZCurve,
)

GM = 3.0
RADIUS = 9.5
KINDS = {
    "soft_sin": (0.5, 2.0),
    "hard_cubic": (0.5, 6.0),
    "soft_cubic": (0.5, 6.0),
    "flat_lower": (0.0, 0.02),
    "step_upper": (0.0, 0.02),
}
EDGE = ("flat_lower", "step_upper", "flat_lower", "step_upper", "hard_cubic")
ORIGINAL = roll._steady_roll


def _multi_start(equation, natural, start=(0.0, 0.0)):
    best = ORIGINAL(equation, natural)
    others = []
    for angle in _multi_start.starts:
        try:
            others.append(ORIGINAL(equation, natural, (angle, 0.0))[0])
        except ValueError:
            others.append(float("nan"))
    _multi_start.other = max(others, default=float("nan"))
    return best


def _curve(kind, p, step):
    heel = list(range(0, 61, step))
    first = math.radians(step)
    shape = {
        "soft_sin": lambda x: math.sin(x) * (1 - p * x),
        "hard_cubic": lambda x: x * (1 + p * x * x),
        "soft_cubic": lambda x: x * (1 - p * x * x),
        "flat_lower": lambda x: x if x <= first else max(0.9 * x, x - p),
        "step_upper": lambda x: x if x <= first else min(1.1 * x, x + p),
    }[kind]
    return GZCurve(tuple(heel), tuple(GM * shape(math.radians(a)) for a in heel))


def _case(job):
    kind, p, step, period_ratio, zeta, fraction, depth, edge = job
    curve = _curve(kind, p, step)
    gm = curve.gz_m[1] / math.radians(step)
    limit = roll._linear_limit(curve, gm)
    natural = math.tau * RADIUS / math.sqrt(9.81 * gm)
    water = roll.Floodwater(20, 10, depth, 0.95, 1025, 0.1)
    base = dict(
        displacement_t=12000,
        damping=zeta,
        effective_radius_m=RADIUS,
        wave_period_s=period_ratio * natural,
        heading_deg=90,
        speed_m_s=0,
        floodwater=water,
    )
    try:
        unit = roll.damaged_ship_roll(
            **base, wave_height_m=1.0, damaged_gm_m=gm, linear_limit_deg=89
        )
    except ValueError:
        return None
    target = min(limit, 12) if edge else limit
    height = fraction * target / unit.linear_amplitude_deg
    out = dict(job=job, limit=limit, height=height)
    try:
        screen = roll.damaged_ship_roll(
            **base, wave_height_m=height, damaged_gm_m=gm, linear_limit_deg=limit
        )
    except ValueError as exc:
        out["refused"] = str(exc)[:40]
        return out
    out["reported"] = screen.roll_amplitude_deg
    _, gain, _ = roll._flood_response(water, math.tau / base["wave_period_s"])
    wall = math.degrees(0.4 * depth / 10 / abs(gain))
    out["inside"] = out["reported"] < min(15, wall, limit)
    _multi_start.starts = tuple(math.radians(f * out["reported"]) for f in (1.0, 1.5))
    try:
        result = roll.damaged_ship_roll(**base, wave_height_m=height, gz_curve=curve)
        out["integrated"] = result.integrated_amplitude_deg
        out["other_start"] = math.degrees(_multi_start.other)
    except ValueError as exc:
        out["integration_refused"] = str(exc)[:60]
    return out


def _init():
    roll._steady_roll = _multi_start
    _multi_start.starts = ()
    # Only GZ integrations have a table end here. Preserve the real wall
    # and angle limits for the GM-only checks, including the coverage test.
    original = roll._governing_limit
    roll._governing_limit = lambda end, name, wall: (
        original(end, name, wall)
        if end is None
        else (math.radians(min(end, 60)) * 0.999, "lifted")
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--cases", type=int, default=400)
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--edge", action="store_true", help="band-edge GZ families")
    parser.add_argument("--workers", type=int, default=8)
    parser.add_argument("--json", help="write every case to this file")
    args = parser.parse_args()
    rng = random.Random(args.seed)
    jobs = []
    for _ in range(args.cases):
        kind = rng.choice(EDGE if args.edge else list(KINDS))
        low, high = KINDS[kind]
        ratio = rng.uniform(0.6, 1.6) if rng.random() < 0.6 else rng.uniform(1.6, 6.0)
        jobs.append(
            (
                kind,
                rng.uniform(low, high),
                rng.choice((1, 5)),
                ratio,
                rng.choice((0.02, 0.05, 0.1, 0.2, 0.3, 0.5)),
                rng.uniform(0.2, 1.1),
                rng.choice((2.0, 5.0)),
                args.edge,
            )
        )
    with Pool(args.workers, initializer=_init) as pool:
        cases = [c for c in pool.map(_case, jobs, chunksize=4) if c]
    if args.json:
        with open(args.json, "w", encoding="utf-8") as handle:
            json.dump(cases, handle)
    both = [c for c in cases if c.get("inside") and "integrated" in c]
    print(f"cases {len(cases)}, screening answers inside limits {len(both)}")
    if not both:
        return
    closest = min(both, key=lambda c: c["reported"] / c["integrated"])
    widest = max(both, key=lambda c: c["reported"] - c["integrated"])
    upper = [
        c
        for c in both
        if math.isfinite(c["other_start"]) and c["other_start"] > 1.01 * c["integrated"]
    ]
    print(
        "smallest reported/integrated "
        f"{closest['reported'] / closest['integrated']:.4f} {closest['job']}"
    )
    print(
        f"largest reported - integrated {widest['reported'] - widest['integrated']:.3f}"
        f" deg ({widest['reported']:.3f} vs {widest['integrated']:.3f}) {widest['job']}"
    )
    ratio = max(both, key=lambda c: c["reported"] / c["integrated"])
    print(
        "largest reported/integrated "
        f"{ratio['reported'] / ratio['integrated']:.3f} {ratio['job']}"
    )
    print(f"upper branch from a higher start: {len(upper)}")


if __name__ == "__main__":
    main()
