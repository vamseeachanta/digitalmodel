"""Extract numerical reference levels from the public GSW-Python v3.6.23 check casts.

Supply gsw/tests/gsw_cv_v3_0.npz on stdin. See data/seawater_profiles/sources.yml.
"""
import hashlib
import io
import json
import sys
from pathlib import Path

import numpy as np

DIRECTORY = Path(__file__).resolve().parents[2] / "data/seawater_profiles"
SHA256 = "402d9aa4aced457b53402839708a40ebd9f7af2f7c02604a4af4ce57f7daa1ee"
CASTS = ("western-north-pacific", "central-north-pacific", "baltic-sea")


def build(source: bytes) -> dict:
    if hashlib.sha256(source).hexdigest() != SHA256:
        raise ValueError("expected the GSW-Python v3.6.23 check archive")
    records = []
    with np.load(io.BytesIO(source), allow_pickle=False) as data:
        for column, region in enumerate(CASTS):
            levels = []
            # The Baltic column has eight levels followed by missing-value padding.
            for index in range(8 if region == "baltic-sea" else 45):
                cell = (index, column)
                levels.append({
                    "sea_pressure_dbar": int(data["p_chck_cast"][cell]),
                    "depth_m": round(float(-data["z_from_p"][cell]), 6),
                    "temperature_c": round(float(data["t_chck_cast"][cell]), 6),
                    "absolute_salinity_g_kg": round(float(data["SA_chck_cast"][cell]), 6),
                    "density_kg_m3": round(float(data["rho_t_exact"][cell]), 6),
                })
            records.append({
                "id": region,
                "status": "cited",
                "citation_id": "gsw-3-6-23",
                "column": column + 1,
                "latitude_deg_n": float(data["lat_chck_cast"][column]),
                "longitude_deg_e": int(data["long_chck_cast"][column]),
                "levels": levels,
            })
    return {
        "schema_version": 1,
        "database": "seawater_profiles",
        "units": {
            "sea_pressure_dbar": "dbar", "depth_m": "m below surface",
            "temperature_c": "degC (in situ, ITS-90)",
            "absolute_salinity_g_kg": "g/kg", "density_kg_m3": "kg/m3 (in situ)",
        },
        "records": records,
    }


if __name__ == "__main__":
    document = json.dumps(build(sys.stdin.buffer.read()), indent=2, allow_nan=False)
    (DIRECTORY / "data.json").write_text(document + "\n", encoding="utf-8")
