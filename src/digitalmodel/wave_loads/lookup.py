"""CSV lookup table of wave load on a unit vertical member (wave only).

Rows: wave height x period x water depth. Member D = 1 m from the seabed to the
instantaneous surface, rho = 1025 kg/m3, kinematics factor 1.0, no current.
The theory is the selection-chart choice (:func:`select_theory`); breaking
rows keep their inputs and chart values and leave the loads blank.

Columns (maxima over the wave cycle, found separately for shear and moment):

* ``drag_shear_kN``, ``drag_otm_kNm``: drag only, Cd = 1 (scale by Cd x D);
* ``inertia_shear_kN``, ``inertia_otm_kNm``: inertia only, Cm = 1 (scale by Cm x D^2);
* ``smooth_*``: Cd 0.65, Cm 1.6; ``rough_*``: Cd 1.05, Cm 1.2 (API RP 2A-WSD /
  ISO 19902 storm values, register ``api2a.cd.*``, ``api2a.cm.*``).

Drag and inertia maxima occur at different phases, so the combined columns are
not the sum of the single-term columns. The inertia columns use the local
acceleration du/dt at a fixed point. Dean (1974, CERC SR-1) uses the total
acceleration Du/Dt, so Dean's inertia values differ from these columns
(``docs/domains/wave/README.md``, "Worked-job check"). Regenerate with
``python -m digitalmodel.wave_loads.lookup <out.csv>``.
"""

from __future__ import annotations

import csv
import math
import sys
from pathlib import Path

from digitalmodel.common import validate
from digitalmodel.wave_loads.loads import RHO_SEAWATER, morison_member_load
from digitalmodel.wave_loads.theory import make_wave, select_theory

HEIGHTS = (2.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0)
PERIODS = (6.0, 8.0, 10.0, 12.0, 14.0, 16.0)
DEPTHS = (25.0, 50.0, 100.0, 200.0)
DIAMETER = 1.0
ORDER = 18
N_PHASE = 360
COMBOS = {"smooth": (0.65, 1.6), "rough": (1.05, 1.2)}

COLUMNS = (
    "height_m", "period_s", "depth_m", "chart_region", "method", "H_over_Hb", "ursell", "wavelength_m",
    "crest_elevation_m", "u_crest_m_per_s",
    "drag_shear_kN", "drag_otm_kNm", "inertia_shear_kN", "inertia_otm_kNm",
    "smooth_shear_kN", "smooth_otm_kNm", "rough_shear_kN", "rough_otm_kNm",
)


def build_row(h: float, t: float, d: float) -> dict[str, str]:
    ch = select_theory(h, t, d)
    row = {c: "" for c in COLUMNS}
    row.update(height_m=f"{h:g}", period_s=f"{t:g}", depth_m=f"{d:g}", chart_region=ch.region,
               method=ch.method, H_over_Hb=f"{ch.relative_height:.4f}", ursell=f"{ch.ursell:.3f}")
    if ch.method == "none":
        return row
    try:
        wave = make_wave(ch.method, h, t, d, ORDER)
    except RuntimeError:
        row["method"] = "no convergence"
        return row
    row["wavelength_m"] = f"{wave.wavelength:.3f}"
    row["crest_elevation_m"] = f"{wave.top(0.0):.3f}"
    loads = {
        "drag": morison_member_load(wave, DIAMETER, 1.0, 0.0, n_phase=N_PHASE),
        "inertia": morison_member_load(wave, DIAMETER, 0.0, 1.0, n_phase=N_PHASE),
        **{k: morison_member_load(wave, DIAMETER, cd, cm, n_phase=N_PHASE) for k, (cd, cm) in COMBOS.items()},
    }
    row["u_crest_m_per_s"] = f"{loads['drag'].u_crest:.4f}"
    for k, ld in loads.items():
        row[f"{k}_shear_kN"] = f"{ld.base_shear / 1e3:.3f}"
        row[f"{k}_otm_kNm"] = f"{ld.overturning_moment / 1e3:.2f}"
    return row


def dean_scales(height: float, period: float, depth: float, rho: float = RHO_SEAWATER) -> dict[str, float]:
    """Dean (1974) dimensionalizing constants for the four single-term columns.

    Dividing a column by its constant gives Dean's dimensionless value
    (CERC Special Report No. 1, Vol. I, Tables V to VIII, "SURFACE" rows), for
    the table's member (D = 1 m, Cd = 1 or Cm = 1)::

        drag force     rho (H/T)^2 h / 2          drag moment     rho (H/T)^2 h^2 / 2
        inertia force  rho pi (H/T^2) h / 4       inertia moment  rho pi (H/T^2) h^2 / 4

    Values are in kN and kN m, the units of the CSV columns, keyed by column
    name. ``height``, ``period``, ``depth`` and ``rho`` are finite real scalars
    > 0 (NumPy integers accepted); bool, None, text, complex, NaN, infinity,
    masked values, datetime and timedelta raise ``TypeError`` or ``ValueError``
    (``digitalmodel.common.validate.positive``). Finite inputs whose constants
    underflow to 0 or overflow to infinity (e.g. 5e-324 or 1e308) raise
    ``ValueError``.
    """
    h = validate.positive("height", height)
    t = validate.positive("period", period)
    d = validate.positive("depth", depth)
    r = validate.positive("rho", rho)
    try:
        drag = r * (h / t) ** 2 * d / 2.0 / 1e3
        inertia = r * math.pi * (h / t**2) * d / 4.0 / 1e3
        scales = {"drag_shear_kN": drag, "drag_otm_kNm": drag * d,
                  "inertia_shear_kN": inertia, "inertia_otm_kNm": inertia * d}
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError(f"dean_scales out of float range for H={h!r}, T={t!r}, h={d!r}, rho={r!r}") from exc
    # Inputs such as 5e-324 or 1e308 are finite but give 0 or inf here.
    return {k: validate.positive(k, v) for k, v in scales.items()}


def grid() -> list[tuple[float, float, float]]:
    return [(h, t, d) for d in DEPTHS for t in PERIODS for h in HEIGHTS]


def build_rows() -> list[dict[str, str]]:
    return [build_row(*g) for g in grid()]


def write_csv(path: str | Path) -> Path:
    path = Path(path)
    with open(path, "w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=COLUMNS, lineterminator="\n")
        w.writeheader()
        w.writerows(build_rows())
    return path


if __name__ == "__main__":  # pragma: no cover
    write_csv(sys.argv[1] if len(sys.argv) > 1 else "wave-unit-member-lookup.csv")
