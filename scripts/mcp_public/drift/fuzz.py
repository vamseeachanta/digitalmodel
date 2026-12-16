"""Random valid inputs, live server vs digitalmodel adapters (seeded)."""

import json
import random
import sys
from pathlib import Path
import importlib
from drift import live, leaves, rel, CACHE

sys.path.insert(0, ".")
R = random.Random(20261216)


def u(a, b):
    return round(R.uniform(a, b), 4)


def gen(tool):
    if tool == "pipe_burst":
        d = u(0.1, 1.2)
        t = u(0.005, d / 6)
        y = u(200, 550)
        return dict(
            outside_diameter_m=d,
            wall_thickness_m=t,
            smys_mpa=y,
            smts_mpa=y + u(20, 150),
        )
    if tool == "submerged_pipe_weight":
        d = u(0.1, 1.2)
        return dict(
            outside_diameter_m=d,
            wall_thickness_m=u(0.006, d / 5),
            steel_density_kg_m3=7850,
            coating_density_kg_m3=u(900, 3000),
            coating_thickness_m=u(0, 0.12),
            contents_density_kg_m3=u(0, 1025),
            water_density_kg_m3=1025,
        )
    if tool == "stability_weight":
        a = dict(
            submerged_weight_n_per_m=u(50, 3000),
            horizontal_peak_n_per_m=u(0, 1500),
            lift_peak_n_per_m=u(0, 800),
            mu_soil=u(0.2, 1.0),
            gamma_sc=u(1.0, 1.6),
        )
        if R.random() < 0.4:
            a.update(
                passive_resistance_n_per_m=u(0, 400),
                passive_resistance_basis="prior_loading",
            )
        return a
    if tool == "mooring_catenary":
        h = u(20, 2500)
        w = u(20, 400)
        return dict(H=u(100, 5000), height=h, length=u(h * 4, h * 10), weight=w)
    if tool == "scatter_workability":
        Hs = sorted(R.sample([0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 5], 5))
        Tp = sorted(R.sample([4, 5, 6, 7, 8, 9, 10, 12, 14], 4))
        counts = [[R.randint(0, 50) for _ in Tp] for _ in Hs]
        k = R.choice(["s", "v", "c"])
        lim = (
            u(1, 3)
            if k == "s"
            else [u(1, 3) for _ in Tp]
            if k == "v"
            else {"Tp": [5, 9, 13], "Hs": [u(1, 3), u(1, 3), u(1, 3)]}
        )
        return dict(Hs=Hs, Tp=Tp, counts=counts, limits=lim)
    if tool == "sn_fatigue_life":
        return dict(
            detail_class=R.choice(["B1", "C", "D", "E", "F", "F3", "G", "W1", "W3"]),
            environment=R.choice(["air", "seawater_cp", "free_corrosion"]),
            thickness_mm=u(10, 80),
            stress_histogram=[
                {"stress_range_mpa": u(5, 60), "cycles": R.choice([0, u(1e3, 1e6)])}
                for _ in range(5)
            ],
            histogram_period_years=u(0.5, 2),
            design_life_years=u(10, 30),
            allowable_damage=R.choice([1, 0.5, 0.333, 0.1]),
        )


tools = sys.argv[1:]
N = 8
cache = json.loads(CACHE.read_text()) if CACHE.exists() else {}
out = []
for tool in tools:
    mod = importlib.import_module(f"adapters.{tool}")
    for i in range(N):
        a = gen(tool)
        res = live(tool, a, cache)
        CACHE.write_text(json.dumps(cache))
        try:
            py = mod.run(a)
            perr = None
        except Exception as e:
            py = None
            perr = f"{type(e).__name__}: {e}"[:120]
        if res.get("isError") or py is None:
            print(
                tool,
                i,
                "live_err=",
                res.get("isError") and res["content"][0]["text"][:100],
                "| py_err=",
                perr,
            )
            out.append([tool, a, "err"])
            continue
        L = dict(leaves(res["structuredContent"]["result"]))
        P = dict(leaves(py))
        worst = max(
            [
                rel(L[k], P[k])
                for k in L
                if k in P and isinstance(L[k], float) and isinstance(P[k], float)
            ]
            or [0]
        )
        mism = [k for k in L if k in P and not isinstance(L[k], float) and L[k] != P[k]]
        print(f"{tool:24s} {i} n={sum(k in P for k in L)} max_rel={worst:.2e} {mism}")
        out.append([tool, a, worst, mism])
json.dump(
    out,
    open(
        Path(__file__).parent / "results" / ("fuzz_" + "_".join(tools) + ".json"), "w"
    ),
    indent=1,
)
