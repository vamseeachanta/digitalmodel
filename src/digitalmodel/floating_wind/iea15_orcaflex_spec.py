"""IEA 15 MW / VolturnUS-S spec for the OrcaFlex modular generator.

Builds a ``ProjectInputSpec`` dictionary of model type ``fowt`` from the two
sourced files in ``docs/domains/orcaflex/wind/fowt-volturnus/``:
``basis.yml`` (system mass, geometry, mooring, environment) and
``generator_data.yml`` (turbine geometry, WAMIT hydrostatics and radiation,
HydroDyn quadratic damping). Units are converted to OrcaFlex units
(te, kN, m, s).

Conventions and simplifications, all stated in the returned ``source_note``:

* Rigid representation: hull mass properties are the whole-system values of
  ``basis.yml`` (platform, tower and RNA, adopted tower-top RNA reading).
* The IEA 15 MW WAMIT table retains full source matrices at periods passing
  reciprocity and upper-triangle damping passivity checks. Dynamic response
  across the excluded frequencies is not established.
* OrcaFlex other-damping is diagonal; the HydroDyn surge-pitch coupling
  entries of ``AddBQuad`` are not represented.
* Seabed contact stiffness and line hydrodynamic settings that are model
  settings rather than reference-design values are labelled as such.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

import numpy as np
import yaml

from digitalmodel.common.validate import finite_values, positive

ROOT = Path(__file__).resolve().parents[3]
FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-volturnus"
ORCAFLEX_GRAVITY = 9.80665  # OrcaFlex default; the generated General section does not override it


def load_sources(folder: Path = FOLDER) -> tuple[dict, dict]:
    basis = yaml.safe_load((folder / "basis.yml").read_text(encoding="utf-8"))
    data = yaml.safe_load((folder / "generator_data.yml").read_text(encoding="utf-8"))
    return basis, data


def _finite(value: Any, name: str, *, lower: float | None = None, strict: bool = False) -> float:
    """Return ``value`` as a float; refuse booleans, non-numbers and non-finite values,
    and values below ``lower`` (or equal to it when ``strict``)."""
    bound = "" if lower is None else f" {'>' if strict else '>='} {lower:g}"
    try:
        valid = not isinstance(value, bool) and isinstance(value, (int, float)) and math.isfinite(value)
    except OverflowError as exc:
        raise ValueError(f"{name} is outside the finite float range") from exc
    if not valid:
        raise ValueError(f"{name} must be a finite number{bound}; got {value!r}")
    if lower is not None and (value <= lower if strict else value < lower):
        raise ValueError(f"{name} must be a finite number{bound}; got {value!r}")
    return float(value)


def _v(node: dict) -> Any:
    return node["value"]


# Positive periods retained by extract_iea15_generator_data.read_wamit1 at
# e4993d6. Pin the sequence independently of the supplied table and its labels.
_IEA15_PERIODS_S = (
    2.371015, 2.416611, 2.463995, 2.513275, 2.564567, 2.617995, 2.673697,
    2.855994, 2.922413, 2.991994, 3.06497, 3.141594, 3.222148, 3.306941,
    3.396318, 3.49066, 3.590393, 3.695993, 3.807992, 3.926992, 4.053669,
    4.188791, 4.333232, 4.48799, 4.654212, 4.83322, 5.026549, 5.235988,
    5.46364, 5.711987, 5.983986, 6.283185, 6.613878, 6.981316, 7.391982,
    7.853981, 8.37758, 8.975978, 9.666438, 10.47197, 11.42397, 12.56637,
    13.96263,
)


def _radiation_rows(hydro: dict, *, require_screened: bool = False) -> list:
    """Read positive periods and finite real coefficients from a hydrodynamics mapping.

    A boolean flag selects the pinned IEA table even without coverage metadata.
    Screened rows require reciprocal 6x6 matrices and passive mirrored damping.
    Other designs supply eleven real values per reduced row, including the period.
    """
    if not isinstance(require_screened, bool):
        raise TypeError("require_screened must be a boolean")
    table = hydro["radiation_by_period_nondimensional"]
    if (not require_screened and table.get("coverage") != "diagnostic subset"
            and "screened_radiation_nondimensional" not in hydro):
        rows = table["value"]
        for row in rows:
            if finite_values("reduced radiation row", row).shape != (11,):
                raise ValueError("reduced radiation rows require 11 values")
            positive("radiation period", row[0])
        return rows

    screened = hydro.get("screened_radiation_nondimensional")
    rows = screened.get("value") if isinstance(screened, dict) else None
    if not isinstance(rows, list) or any(not isinstance(row, list) or len(row) != 3 for row in rows):
        raise ValueError("IEA 15 MW radiation requires screened source matrices")
    periods = tuple(positive("radiation period", row[0]) for row in rows)
    if periods != _IEA15_PERIODS_S:
        raise ValueError("screened radiation periods must match the pinned IEA 15 MW sequence")

    # Repeat the extractor's dimensional checks at the reference density.
    # Both directions matter for reciprocity. OrcaFlex mirrors the upper
    # triangle, so passivity must be checked on that symmetric matrix.
    for period, (_, mass, damping) in zip(periods, rows):
        for label, matrix, factor in (("added mass", mass, 1.025),
                                      ("damping", damping, 1.025 * math.tau / period)):
            name = f"radiation {label} at {period:g} s"
            values = finite_values(name, matrix)
            if values.shape != (6, 6):
                raise ValueError(f"{name} must be 6x6, got shape {values.shape}")
            dimensional = values * factor
            if not np.isfinite(dimensional).all():
                raise ValueError(f"{name} overflows at the reference density")
            scale = np.sqrt(np.abs(dimensional.diagonal()))
            if np.any(np.abs(dimensional - dimensional.T) > 0.01 * np.outer(scale, scale) + 1e-9):
                raise ValueError(f"{name} fails reciprocity")
            if label == "damping":
                eigenvalues = np.linalg.eigvalsh(dimensional, UPLO="U")
                if not np.isfinite(eigenvalues).all() or eigenvalues[0] < 0:
                    raise ValueError(f"{name} fails passivity")
    return rows


def _expand(row: list) -> tuple[list[list[float]], list[list[float]]]:
    """6x6 added mass and damping (non-dimensional) from one radiation row."""
    if len(row) == 3:
        return row[1], row[2]
    # Other reference designs use the reduced, axisymmetric table.
    _, a11, a33, a55, a15, a66, b11, b33, b55, b15, b66 = row
    a = [[0.0] * 6 for _ in range(6)]
    b = [[0.0] * 6 for _ in range(6)]
    for m, d11, d33, d55, d15, d66 in ((a, a11, a33, a55, a15, a66),
                                        (b, b11, b33, b55, b15, b66)):
        m[0][0] = m[1][1] = d11
        m[2][2] = d33
        m[3][3] = m[4][4] = d55
        m[5][5] = d66
        m[0][4] = m[4][0] = d15
        m[1][3] = m[3][1] = -d15
    return a, b


def _dimensional(matrix: list[list[float]], rho: float, factor: float = 1.0) -> list[list[float]]:
    """WAMIT non-dimensional to dimensional with L = 1 m (rho in te/m3)."""
    return [[rho * factor * value for value in row] for row in matrix]


def radiation_entries(data: dict, rho: float, *, require_screened: bool = False) -> list[dict]:
    """Dimensional radiation entries, infinite frequency first.

    The generator data mapping must supply a unit WAMIT length scale, finite
    6x6 infinite-frequency added mass and valid radiation rows. Density in
    te/m³ and periods in seconds must be finite positive reals. The boolean
    require_screened flag enforces the IEA period and matrix checks.
    """
    hydro = data["hydrodynamics"]
    rho = positive("water_density", rho)
    if positive("WAMIT length scale", _v(hydro["wamit_length_scale"])) != 1.0:
        raise ValueError("conversion assumes WAMITULEN = 1 m")
    infinite = finite_values("infinite-frequency added mass",
                             _v(hydro["added_mass_infinite_frequency_nondimensional"]))
    if infinite.shape != (6, 6):
        raise ValueError("infinite-frequency added mass must be 6x6")
    entries = [{
        "period": 0.0,
        "added_mass": _dimensional(infinite.tolist(), rho),
        "damping": [[0.0] * 6 for _ in range(6)],
    }]
    for row in _radiation_rows(hydro, require_screened=require_screened):
        period = positive("radiation period", row[0])
        omega = 2.0 * math.pi / period
        a, b = _expand(row)
        entries.append({"period": period,
                        "added_mass": _dimensional(a, rho),
                        "damping": _dimensional(b, rho, omega)})
    return entries


def hull_length(basis: dict) -> float:
    """Fore-aft extent of the column footprint (m)."""
    g = basis["geometry"]
    radius = _v(g["outer_column_radius"])
    return radius * 1.5 + _v(g["outer_column_diameter"])


IEA15_DESIGN: dict[str, Any] = {
    "hull_name": "VolturnUS-S",
    "line_type_name": "Chain R3 185mm",
    # MoorDyn input LINE TYPES at the pinned revision: Cd, CdAx, Ca, CaAx.
    "mooring_coefficients": {"normal_drag": 2.0, "axial_drag": 0.4,
                             "normal_added_mass": 0.82, "axial_added_mass": 0.27},
    # The reduced 11-column table omits sway, roll and coupling entries, so this
    # design always uses the screened full matrices, whatever the data's labels say.
    "screened_radiation": True,
    "description": "IEA 15 MW reference turbine on the UMaine VolturnUS-S "
                   "semi-submersible; rigid floating wind model",
    "source_note": (
        "basis.yml and generator_data.yml (IEA-15-240-RWT at {commit}; Allen et al. 2020 "
        "NREL/TP-5000-76773). Hull mass properties are whole-system values (rigid "
        "representation). WAMIT screening retains 43 of 100 finite periods. "
        "55 fail reciprocity and two more have indefinite mirrored damping. "
        "Dynamic response across excluded periods is not established. AddBQuad "
        "off-diagonals dropped (OrcaFlex other damping is diagonal). Mooring Cd 2.0/0.4 and "
        "Ca 0.82/0.27 from the MoorDyn input LINE TYPES at the same revision. "
        "Nominal chain diameter {nominal} m is not used for hydrodynamics. "
        "Basis readiness {readiness}; use for analysis {use_for_analysis}. "
        "System inertia assumes the RNA tensor is about tower top with CG tensor F-P. "
        "Retaining F24:K24 as trusted endpoint is an additional assumption; L24:Q24 "
        "remains the independent published comparator. The tensor-reference "
        "discrepancy remains unresolved."
    ),
}


def build_spec(basis: dict, data: dict, *, thrust_kN: float | None = None,
               wind_speed: float | None = None, name: str = "iea15_volturnus_s_lc0_statics",
               stages: list[float] | None = None, time_step: float = 0.1,
               design: dict[str, Any] | None = None) -> dict:
    """Return a ProjectInputSpec dictionary for a rigid three-line semi-submersible FOWT.

    ``design`` holds the names, mooring hydrodynamic coefficients and notes
    that differ between reference designs; the default is the IEA 15 MW one.
    A design may give ``hull_length`` directly; otherwise it is derived from
    the column footprint in ``basis['geometry']``.
    """
    design = design or IEA15_DESIGN
    env = basis["environment"]
    system = basis["system"]
    mooring = basis["mooring"]
    count = _v(mooring["line_count"])
    fairleads, anchors = _v(mooring["fairleads"]), _v(mooring["anchors"])
    if not len(fairleads) == len(anchors) == count:
        raise ValueError("fairleads and anchors must both match mooring line_count")
    turbine = data.get("turbine", {})
    hydro = data["hydrodynamics"]
    # Check the source before division can turn True into 0.001 t/m^3.
    rho = _finite(_v(env["water_density"]), "water_density", lower=0.0, strict=True) / 1000.0
    if rho == 0.0:
        raise ValueError("water_density underflows in t/m^3")
    g = ORCAFLEX_GRAVITY
    hst = _v(hydro["hydrostatic_stiffness_nondimensional"])
    block = [[rho * g * hst[i][j] for j in (2, 3, 4)] for i in (2, 3, 4)]
    radiation = radiation_entries(data, rho, require_screened=bool(design.get("screened_radiation")))
    matrices = [block] + [entry[key] for entry in radiation for key in ("added_mass", "damping")]
    if not all(math.isfinite(x) for matrix in matrices for row in matrix for x in row):
        raise ValueError("water_density and hydrodynamic inputs must give finite dimensional matrices")
    quad = _v(hydro["additional_quadratic_damping"])
    nominal = _v(mooring["nominal_diameter"]) if "nominal_diameter" in mooring else None
    mbl = mooring.get("minimum_breaking_load")
    coefficients = design["mooring_coefficients"]
    line_type = design["line_type_name"]
    fowt: dict[str, Any] = {
        "representation": "rigid",
        "gravity": g,
        "hull": {
            "name": design["hull_name"],
            "length": design.get("hull_length") or hull_length(basis),
            "mass": _v(system["mass"]) / 1000.0,
            "centre_of_mass": list(_v(system["center_of_gravity"])),
            "inertia_about_centre_of_mass": [[x / 1000.0 for x in row]
                                             for row in _v(system["inertia_cg"])],
            "displaced_volume": _v(hydro["reference_volume"]),
            "centre_of_buoyancy": list(_v(basis["published"]["center_of_buoyancy"])),
            "hydrostatic_stiffness_excluding_gravity": block,
            "radiation": radiation,
            "other_quadratic_damping": [quad[i][i] / 1000.0 for i in range(6)],
        },
        "mooring_line_types": [{
            "name": line_type,
            "outer_diameter": _v(mooring["volume_equivalent_diameter"]),
            "mass_per_length": _v(mooring["mass_per_length"]) / 1000.0,
            "axial_stiffness": _v(mooring["axial_stiffness"]) / 1000.0,
            "minimum_breaking_load": None if mbl is None else _v(mbl) / 1000.0,
            "normal_drag_coefficient": coefficients["normal_drag"],
            "axial_drag_coefficient": coefficients["axial_drag"],
            "normal_added_mass_coefficient": coefficients["normal_added_mass"],
            "axial_added_mass_coefficient": coefficients["axial_added_mass"],
        }],
        "mooring_lines": [
            {"name": f"Mooring{k + 1}", "line_type": line_type,
             "fairlead": list(fair), "anchor_xy": [anchor[0], anchor[1]],
             "anchor_height_above_seabed": anchor[2] + _v(env["water_depth"]),
             "length": _v(mooring["unstretched_length"])}
            for k, (fair, anchor) in enumerate(zip(fairleads, anchors))
        ],
        "source_note": design["source_note"].format(
            commit=data["reference_commit"][:7], nominal=nominal,
            **basis.get("qualification", {})),
    }
    if thrust_kN is not None:
        if not {"hub_overhang", "hub_height", "shaft_tilt"}.issubset(turbine):
            raise ValueError("thrust requires turbine hub geometry and shaft tilt")
        fowt["rotor_thrust"] = {
            "thrust": thrust_kN,
            "hub_position": [_v(turbine["hub_overhang"]), 0.0, _v(turbine["hub_height"])],
            "shaft_tilt": _v(turbine["shaft_tilt"]),
            "wind_speed": wind_speed,
        }
    return {
        "metadata": {
            "name": name,
            "description": design["description"],
            "structure": "floating_wind_turbine",
            "operation": "in-place",
            "project": "public reference design",
        },
        "environment": {
            "water": {"depth": _v(env["water_depth"]), "density": rho},
            # Seabed contact stiffness is a model setting (Orcina K03 example
            # value), not a reference-design value.
            "seabed": {"stiffness": {"normal": 100, "shear": 100}},
        },
        "fowt": fowt,
        "simulation": {"time_step": time_step, "stages": stages or [10, 100]},
    }


def thrust_at(data: dict, wind_speed: float) -> float:
    """Steady rotor thrust (N) by linear interpolation of the WISDEM table."""
    rows = data["rotor_performance"]["value"]
    for lower, upper in zip(rows, rows[1:]):
        if lower[0] <= wind_speed <= upper[0]:
            f = (wind_speed - lower[0]) / (upper[0] - lower[0])
            return lower[3] + f * (upper[3] - lower[3])
    raise ValueError(f"wind speed {wind_speed} m/s outside the rotor performance table")


def _sea_state(hs: float, tp: float, gamma: float, direction: float = 0.0) -> dict:
    """JONSWAP train given by Hs, Tp and gamma.

    The environment builder writes ``tp`` as ``WaveTp``. Gamma goes through
    the raw wave-train layer so that gamma = 1.0 is kept, which the
    spec-level gamma field (gamma > 1) does not accept.
    """
    return {
        "waves": {"type": "jonswap", "height": hs, "tp": tp, "direction": direction},
        "raw_properties": {"WaveTrains": [{
            "Name": "Wave 1", "WaveJONSWAPParameters": "Partially specified",
            "WaveTp": tp, "WaveGamma": gamma}]},
    }


# Load cases whose run needs the licensed WAMIT import. The generated vessel
# type carries no load RAOs, so first-order wave loading stays off in the
# generated model (the schema rejects it without RAOs); run.md switches it on
# after the import supplies them.
WAVE_CASES = ("LC4_operating", "LC5_parked_extreme")


def load_case_specs(basis: dict, data: dict, equilibrium: dict) -> dict[str, dict]:
    """Load-case matrix for the licensed runs.

    ``equilibrium`` holds the still-water position from the licence-free
    checks: ``surge`` (m), ``heave`` (m) and ``pitch`` (deg). Decay cases
    start from that position plus the stated offset and are excluded from
    statics so the offset is held at the start of dynamics.
    """
    env = basis["environment"]
    rated = _v(basis["turbine"]["rated_rotor_thrust"]) / 1000.0
    op, ext = env["operating"], env["extreme"]
    op_wind = _v(op["wind_speed"])
    cases: dict[str, dict] = {}
    cases["LC0_statics"] = build_spec(basis, data, name="LC0_statics", stages=[10, 100])
    decays = {
        "LC1_surge_decay": ([10.0, 0.0, 0.0], [0.0, 0.0, 0.0], 1200),
        "LC2_heave_decay": ([0.0, 0.0, -2.0], [0.0, 0.0, 0.0], 300),
        "LC3_pitch_decay": ([0.0, 0.0, 0.0], [0.0, 5.0, 0.0], 400),
    }
    for name, (offset, rotation, duration) in decays.items():
        spec = build_spec(basis, data, name=name, stages=[1, duration])
        hull = spec["fowt"]["hull"]
        hull["initial_position"] = [equilibrium["surge"] + offset[0], 0.0,
                                    equilibrium["heave"] + offset[2]]
        hull["initial_orientation"] = [0.0, equilibrium["pitch"] + rotation[1], 0.0]
        hull["included_in_statics"] = "None"
        cases[name] = spec
    cases["LC4a_rated_thrust_statics"] = build_spec(
        basis, data, name="LC4a_rated_thrust_statics", stages=[10, 100],
        thrust_kN=rated, wind_speed=_v(basis["turbine"]["rated_wind_speed"]))
    operating = build_spec(basis, data, name="LC4_operating", stages=[100, 3600],
                           thrust_kN=thrust_at(data, op_wind) / 1000.0, wind_speed=op_wind)
    operating["environment"].update(_sea_state(
        _v(op["significant_wave_height"]), _v(op["peak_period"]), _v(op["jonswap_gamma"])))
    operating["environment"]["wind"] = {"speed": op_wind, "direction": 0.0}
    cases["LC4_operating"] = operating
    parked = build_spec(basis, data, name="LC5_parked_extreme", stages=[100, 3600])
    parked["environment"].update(_sea_state(
        _v(ext["significant_wave_height"]), _v(ext["peak_period"]), _v(ext["jonswap_gamma"])))
    parked["environment"]["wind"] = {"speed": _v(ext["wind_speed"]), "direction": 0.0}
    cases["LC5_parked_extreme"] = parked
    return cases


# The flexible representation lives in iea15_flexible_spec, which imports this
# module; its public names stay importable from here without an import cycle.
_FLEXIBLE_NAMES = ("STEP_SPAN", "build_flexible_spec", "rna_about_own_centre",
                   "tower_moduli", "tower_sections")


def __getattr__(name: str) -> Any:
    if name in _FLEXIBLE_NAMES:
        from digitalmodel.floating_wind import iea15_flexible_spec

        return getattr(iea15_flexible_spec, name)
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
