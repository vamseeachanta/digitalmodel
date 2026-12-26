"""Cross-check the derived NREL 5 MW rotor table against HAWCStab2 steady data.

    python scripts/fowt/crosscheck_nrel5mw_rotor_hawc2.py <operational_data.opt> <output_file>

Source, verified by SHA-256 before parsing (any other bytes are refused):
OpenFAST/openfast_toolbox at revision 29901f25b30d5445b74ebce8b0701a173fc65861
(Apache License 2.0), ``data/NREL5MW/hawc2/data/operational_data.opt``. The
file is the HAWCStab2 steady operational data of the DTU HAWC2 NREL 5 MW model
(``NREL_5MW_reference_wind_turbine_hs2.htc`` in the same folder: air density
1.225 kg/m3, ``genspeed`` 670 to 1173.7 rpm, ``gearratio`` 97, ``opt_lambda``
7.55, ``maxpow`` 5296.61 kW). Columns: wind speed m/s, pitch degree, rotor
speed rpm, aerodynamic power kW, aerodynamic thrust kN.

The derived table (``rotor_performance.yml``, ROSCO v2.10.2 Cp/Ct surfaces) is
interpolated linearly at each HAWCStab2 wind speed with the same ``thrust_at``
the OC4 operating cases use. Both tables are blade-element-momentum results,
so the comparison is cross-code (comparator class ``cross-code``): it is not a
measurement and not an independent validation of either code.
Part of #7307.
"""
from __future__ import annotations

import hashlib
import sys
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.floating_wind.iea15_orcaflex_spec import thrust_at  # noqa: E402
from digitalmodel.floating_wind.oc4_orcaflex_spec import load_rotor_performance  # noqa: E402

REPOSITORY = "OpenFAST/openfast_toolbox"
REVISION = "29901f25b30d5445b74ebce8b0701a173fc65861"
PATH = "data/NREL5MW/hawc2/data/operational_data.opt"
SHA256 = "ffb0716959b9b5d2d9e3c2a92df7ca8f792c0287f7e0a71fa770908df3659a55"


def read_opt(path: Path) -> list[list[float]]:
    raw = path.read_bytes()
    digest = hashlib.sha256(raw).hexdigest()
    if digest != SHA256:
        raise SystemExit(f"{path}: SHA-256 {digest} does not match the pinned {SHA256}")
    lines = raw.decode("ascii").splitlines()
    count = int(lines[0].split()[0])
    rows = [[float(x) for x in line.split()] for line in lines[1:1 + count]]
    if len(rows) != count or any(len(r) != 5 for r in rows):
        raise SystemExit(f"{path}: expected {count} rows of 5 columns")
    return rows


def crosscheck(rows: list[list[float]]) -> dict:
    data = load_rotor_performance()
    diffs = []
    for wind, _pitch, _rpm, _power, thrust_kn in rows:
        derived_kn = thrust_at(data, wind) / 1000.0
        diffs.append([wind, round(derived_kn, 6),
                      round((derived_kn - thrust_kn) / thrust_kn * 100.0, 4)])
    above_7 = [abs(d[2]) for d in diffs if d[0] >= 7.0]
    below_7 = [abs(d[2]) for d in diffs if d[0] < 7.0]
    return {
        "description": "Cross-code check of the ROSCO-derived NREL 5 MW steady thrust "
                       "(rotor_performance.yml) against HAWCStab2 steady operational data "
                       "(part of #7307).",
        "derivation": "scripts/fowt/crosscheck_nrel5mw_rotor_hawc2.py",
        "source": {
            "repository": REPOSITORY, "revision": REVISION, "path": PATH, "sha256": SHA256,
            "licence": "Apache License 2.0 (openfast_toolbox LICENSE at the pinned revision)",
            "model": "DTU HAWC2 NREL 5 MW model, HAWCStab2 operational data; "
                     "data/NREL5MW/hawc2/NREL_5MW_reference_wind_turbine_hs2.htc lines 303-313 "
                     "(genspeed 670-1173.7 rpm, gearratio 97, opt_lambda 7.55, maxpow 5296.61 kW); "
                     "line 262 density 1.225 kg/m3",
        },
        "comparator": {
            "class": "cross-code",
            "statement": "Both tables are blade-element-momentum steady results from different "
                         "codes and blade models (ROSCO/CCBlade Cp-Ct surfaces with the ROSCO "
                         "DISCON schedule; HAWCStab2 with the DTU HAWC2 model and its own "
                         "schedule). Agreement is a representation check, not a measurement "
                         "or an independent validation. No acceptance limit for the difference "
                         "is established; the differences are reported, not judged.",
        },
        "hawc2_rows": {
            "columns": ["wind speed m/s", "blade pitch degree", "rotor speed rpm",
                        "aerodynamic power kW", "aerodynamic thrust kN"],
            "value": rows,
            "source": f"{REPOSITORY}@{REVISION}:{PATH}, lines 2-23",
        },
        "differences": {
            "columns": ["wind speed m/s", "derived thrust kN",
                        "derived minus HAWCStab2, percent of HAWCStab2"],
            "value": diffs,
        },
        "summary": {
            "max_abs_difference_percent_7_to_25_m_s": round(max(above_7), 4),
            "max_abs_difference_percent_4_to_6_m_s": round(max(below_7), 4),
            "notes": [
                "4-6 m/s: the schedules differ. HAWCStab2 holds the minimum generator speed "
                "670 rpm (6.9 rpm rotor) with pitch 0.56 degree at 4 m/s; the derived table "
                "uses ROSCO VS_MinOMSpd (3.41 rpm rotor), so it tracks the optimal tip-speed "
                "ratio down to 3 m/s. The two schedules differ there, so the -14.7 % to "
                "-0.2 % differences at 4-6 m/s are not a like-for-like aerodynamic comparison.",
                "Rated wind speed: derived 11.45 m/s (ROSCO VS_TSRopt 7.5); HAWCStab2 "
                "reaches rated rotor speed by 11 m/s and pitches from 12 m/s "
                "(opt_lambda 7.55).",
                "7-11 m/s (region 2): derived thrust +0.7 % to +1.9 % of HAWCStab2. Above "
                "rated it is higher up to 14 m/s (+2.9 % at 12 m/s) and lower from 15 m/s, "
                "reaching -4.1 % at 25 m/s; the derived pitch that holds rated power is "
                "0.2 to 1.2 degree above the HAWCStab2 pitch.",
                "ROSCO peak shaving is not applied in the derived table; with it, the "
                "derived thrust near rated would be lower.",
            ],
        },
    }


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        print(__doc__)
        return 2
    rows = read_opt(Path(argv[1]))
    out = crosscheck(rows)
    Path(argv[2]).write_text(yaml.safe_dump(out, sort_keys=False, width=100), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
