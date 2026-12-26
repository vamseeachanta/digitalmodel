# ABOUTME: Standard seawater density and viscosity by temperature from data/seawater_properties (#7314).
# ABOUTME: Looks up ITTC 7.5-02-01-03 (2011) Table 3 rows and expands them into solver-neutral water blocks.
"""Standard seawater properties for analysis inputs (#7314).

``seawater_at`` returns the ITTC 7.5-02-01-03 (2011, rev. 02) Table 3 row for
one tabulated temperature (1 to 30 degC in 1 degC steps, absolute salinity
35.16504 g/kg). A temperature that is not a row is ``not established`` here:
the table is not interpolated, and other salinities (Table 4) and the 0.1 degC
rows of Appendix B are not held.

``seawater_environment_cases`` expands temperatures and water depths into
solver-neutral case specs with an ``environment.water`` block. The water
properties are uniform over the depth; a temperature or salinity profile with
depth is not established in this catalogue.
"""

from __future__ import annotations

from itertools import product
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import load_seawater_properties

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "seawater_properties"
NOT_ESTABLISHED = "not established"
SOURCE = "ITTC 7.5-02-01-03 (2011) Table 3"
_FIELDS = (
    "temperature_c", "absolute_salinity_g_kg", "density_kg_m3",
    "dynamic_viscosity_pa_s", "kinematic_viscosity_m2_s", "vapour_pressure_mpa",
)


def seawater_at(temperature_c: float, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return the Table 3 row at ``temperature_c`` (degC), with its citation.

    Raises:
        ValueError: The temperature is not a tabulated row (not established).
    """
    for row in load_seawater_properties(directory):
        if row["temperature_c"] == float(temperature_c):
            return row
    raise ValueError(
        f"seawater properties at {temperature_c} degC: {NOT_ESTABLISHED} in "
        f"data/seawater_properties ({SOURCE} rows are 1 to 30 degC in 1 degC steps)"
    )


def seawater_environment_cases(
    temperatures_c: list[float],
    water_depths_m: list[float],
    directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand temperatures x water depths into solver-neutral case specs.

    Each case carries ``environment.water`` with the depth, the Table 3
    properties at that temperature and the source locator. Cases run in
    temperature order, then depth order.
    """
    if any(depth <= 0 for depth in water_depths_m):
        raise ValueError("water depth must be positive")
    cases = []
    for temperature, depth in product(temperatures_c, water_depths_m):
        row = seawater_at(temperature, directory)
        water = {"depth_m": float(depth), **{key: row[key] for key in _FIELDS}, "source": SOURCE}
        cases.append({
            "case_id": f"sw-t{round(temperature):02d}-d{round(depth):04d}",
            "environment": {"water": water},
        })
    return cases
