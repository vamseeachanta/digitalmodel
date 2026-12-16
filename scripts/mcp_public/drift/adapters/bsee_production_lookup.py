"""No digitalmodel port. Independent pandas recompute from the bundled CSV, plus a
raw OGOR-A cross-check where worldenergydata holds a raw extract (GC478, 2024)."""

import pandas as pd
import os
from pathlib import Path

# Sibling checkouts by default; override with ACEENGINEER_WEBSITE_DIR and WORLDENERGYDATA_DIR.
_WS = Path(__file__).resolve().parents[5]
CSV = (
    Path(os.environ.get("ACEENGINEER_WEBSITE_DIR", _WS / "aceengineer-website"))
    / "mcp-server/data/bsee_annual_production.csv"
)
RAW_2024_GC478 = (
    Path(os.environ.get("WORLDENERGYDATA_DIR", _WS / "worldenergydata"))
    / "examples/workflows/bsee-production-summary/ogora2024_GC478.csv"
)
_df = None


def _raw(code, by):
    raw = pd.read_csv(RAW_2024_GC478, dtype=str)
    col = "BOEM_FIELD" if by == "field" else "LEASE_NUMBER"
    sel = raw[raw[col] == code]
    return [
        int(pd.to_numeric(sel[c]).sum())
        for c in ("OIL_PRODUCTION", "GAS_PRODUCTION", "WATER_PRODUCTION")
    ]


def run(a):
    global _df
    if _df is None:
        _df = pd.read_csv(CSV, dtype={"lease": str, "field": str})
    col = a["lookup_by"]
    sel = (
        _df[_df[col] == a["code"]]
        .groupby("year")[["oil_bbl", "gas_mcf", "water_bbl"]]
        .sum()
    )
    rows = []
    for y in range(a["first_year"], a["last_year"] + 1):
        if y in sel.index:
            o, g, w = (int(v) for v in sel.loc[y])
            if y == 2024 and (a["code"] == "GC478" or a["code"] == "G35662"):
                ro, rg, rw = _raw(a["code"], col)
                assert (ro, rg, rw) == (o, g, w), (
                    "raw OGOR-A 2024 differs",
                    (ro, rg, rw),
                    (o, g, w),
                )
            rows.append({"year": y, "oil_bbl": o, "gas_mcf": g, "water_bbl": w})
        else:
            rows.append(
                {"year": y, "oil_bbl": None, "gas_mcf": None, "water_bbl": None}
            )
    rep = [r for r in rows if r["oil_bbl"] is not None]
    tot = {
        k: (sum(r[k] for r in rep) if rep else None)
        for k in ("oil_bbl", "gas_mcf", "water_bbl")
    }
    return {
        "lookup_by": col,
        "code": a["code"],
        "annual_production": rows,
        "total": tot,
    }
