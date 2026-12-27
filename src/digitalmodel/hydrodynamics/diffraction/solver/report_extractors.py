#!/usr/bin/env python3
"""
Diffraction Report Data Extractors

ABOUTME: Functions to extract report data from OrcFxAPI Diffraction objects
(.owr files) and from multi-solver benchmark results.
Extracted from report_generator.py as part of WRK-591 God Object split.

Imports from report_data_models and report_computations.

Units contract (#1550)
----------------------
The coefficient and hydrostatic matrices stay together in model units.
In the OrcaWave SI system these use tonnes, metres and kN. The report
converts load amplitudes to N/m and N m/m, and rotations to deg/m.

That differs deliberately from ``orcawave_runner._build_results_from_object``,
which converts te -> kg because ``DiffractionResults`` is a shared SI type
(``aqwa_converter``, ``solver.orcawave_converter`` and
``wamit_reference_loader`` all populate it in kg). This module never
constructs ``DiffractionResults``; it feeds the report dataclasses directly.

Native is safe here ONLY while it stays internally consistent.
``compute_natural_periods`` evaluates ``T_n = 2*pi*sqrt((M_ii + A_ii) / C_ii)``,
summing hydrostatic inertia with added mass, so the two must share a basis; the
ratio against C_ii then survives because te/kN carries the same factor as kg/N.

If you introduce a mass conversion here you MUST convert the hydrostatic
inertia and restoring matrices with it. A half-conversion is not a mislabel -
it is a numerically wrong natural period with no other symptom. Enforced by
``tests/hydrodynamics/diffraction/test_native_units_invariant.py``.

For GM (#2550), convert the effective stiffness to N m/rad before
dividing by the displaced weight in N. GM is reported only
when the caller passes the input water density and gravity.
"""

from __future__ import annotations

import math
from datetime import datetime
from pathlib import Path
from typing import Any, Dict, List, Optional

import numpy as np

from digitalmodel.common.validate import non_negative, positive

# OrcFxAPI is only needed by ``extract_report_data_from_owr`` (which calls
# ``OrcFxAPI.Diffraction()``). The module's other public function,
# ``build_report_data_from_solver_results``, has a minimal path that does
# not touch OrcFxAPI at all (used by BenchmarkRunner on Linux CI).
# Make the import lazy so the module is importable without the DLL; we
# raise a clear error at call time below if extract_report_data_from_owr
# is invoked without OrcFxAPI. See workspace-hub #2614 (Cat A).
# The import is attempted on the first call, not at module import
# (issue #2526). Tests may bind ``OrcFxAPI`` to a fake or to ``None``.
_UNRESOLVED = object()
OrcFxAPI: Any = _UNRESOLVED


def _orcfxapi() -> Any:
    """Return the OrcFxAPI module, ``None`` when absent; import on first use."""
    global OrcFxAPI
    if OrcFxAPI is _UNRESOLVED:
        try:  # pragma: no cover - exercised only when OrcFxAPI is installed
            import OrcFxAPI as _api  # type: ignore[import-not-found]
        except ImportError:
            _api = None
        OrcFxAPI = _api
    return OrcFxAPI

from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    complex_phase_degrees,
    hz_to_rad_per_s,
    rad_per_s_to_period_s,
    radians_to_degrees,
)
from digitalmodel.hydrodynamics.diffraction.report_data_models import (
    DOF_NAMES,
    DiffractionReportData,
    HydrostaticData,
    LoadRAOData,
    MeshQualityData,
    RollDampingData,
)
from digitalmodel.hydrodynamics.diffraction.report_computations import (
    compute_coupling_significance,
    compute_natural_periods,
    compute_peak_responses,
    compute_radii_of_gyration,
    compute_stability,
    generate_executive_warnings,
)


def _round_2d(arr: np.ndarray, decimals: int = 6) -> List[List[float]]:
    """Round 2D array to nested list."""
    return [[round(float(v), decimals) for v in row] for row in arr]


_N_PER_KN = 1000.0
GM_NOT_EVALUATED_WARNING = (
    "GM NOT_EVALUATED: the input water density (kg/m3) and gravity (m/s2) "
    "are required, finite and positive, and the displaced volume must be "
    "positive."
)


def _is_finite_positive(value: Optional[float]) -> bool:
    """True for a finite real scalar > 0 (``validate.positive``), else False."""
    try:
        positive("value", value)
    except (TypeError, ValueError):
        return False
    return True


def _owr_stability(
    hydrostatics: HydrostaticData,
    water_density: Optional[float],
    gravity: Optional[float],
    force_to_newtons: float,
) -> Dict[str, Optional[float]]:
    """OrcaWave WebHelp, Hydrostatics. Refer moments to the flotation centre.

    Orcina labels coordinate moments by the squared coordinate. Roll uses
    the integral of y², pitch that of x². Eliminate heave at constant
    displacement before dividing the restoring moments by weight.
    """
    x, y = hydrostatics.centre_of_floatation
    area = hydrostatics.waterplane_area
    centred = hydrostatics.model_copy(update={
        "Lxx": hydrostatics.Lyy - area * y**2,
        "Lyy": hydrostatics.Lxx - area * x**2,
    })
    stability = compute_stability(centred)
    stability["gm_transverse"] = None
    stability["gm_longitudinal"] = None
    if not (
        _is_finite_positive(water_density)
        and _is_finite_positive(gravity)
        and _is_finite_positive(hydrostatics.volume)
    ):
        return stability
    c = np.asarray(hydrostatics.restoring_matrix, dtype=float)
    if not _is_finite_positive(c[2, 2]):
        return stability
    weight = water_density * gravity * hydrostatics.volume
    for i, key in ((3, "gm_transverse"), (4, "gm_longitudinal")):
        effective = c[i, i] - c[i, 2] * c[2, i] / c[2, 2]
        if math.isfinite(effective):
            stability[key] = effective * force_to_newtons / weight
    return stability


def extract_report_data_from_owr(
    owr_path: Path,
    *,
    water_density: Optional[float] = None,
    gravity: Optional[float] = None,
    forward_speed: Optional[float] = None,
) -> DiffractionReportData:
    """Extract all report data from an OrcaWave results file (.owr).

    Args:
        owr_path: Path to .owr file.
        water_density: Water density of the diffraction input (kg/m3).
        gravity: Gravitational acceleration of the diffraction input (m/s2).
            GM is reported only when both are given (finite, positive);
            otherwise GM is ``None`` and an executive warning says it was
            not evaluated. No default environment is assumed (#2550).
            Any value ``validate.positive`` refuses (None, NaN, booleans,
            text, complex, timedelta64) leaves GM NOT_EVALUATED.
        forward_speed: Forward speed of the diffraction run (m/s), as stated
            by the caller. ``None`` (not stated) or a finite real scalar
            >= 0 (``validate.non_negative``); anything else raises. The
            radiation roll damping at the roll RAO peak is read only when
            this is 0 and every encounter frequency equals the intrinsic
            frequency of its row. Otherwise ``zeta_at_peak`` is NaN and the
            report says NOT_EVALUATED.

    Returns:
        DiffractionReportData populated from the results.

    Raises:
        ModuleNotFoundError: If OrcFxAPI is not installed on the host.
            This function genuinely requires OrcFxAPI (it instantiates
            ``OrcFxAPI.Diffraction()``); see workspace-hub #2614 for why
            we defer the failure to call time instead of import time.
    """
    if forward_speed is not None:
        forward_speed = non_negative("forward speed (m/s)", forward_speed)
    api = _orcfxapi()
    if api is None:
        raise ModuleNotFoundError(
            "extract_report_data_from_owr requires OrcFxAPI, but it is not "
            "installed on this host. Install OrcaFlex/OrcaWave and the "
            "OrcFxAPI Python bindings, or call the OrcFxAPI-free helpers "
            "in this module instead (e.g. build_report_data_from_solver_results "
            "without an owr_path argument)."
        )
    d = api.Diffraction()
    d.LoadResults(str(Path(owr_path).resolve()))

    # Orcina K01 and K02 controllers use model force units per kN for FF.
    force_to_newtons = _N_PER_KN / d.UnitsConversionFactor("FF")
    if d.UnitsConversionFactor("LL") != 1.0:
        raise ValueError("The OrcaWave report requires metre length units")

    # --- Frequency/heading grids ---
    # CRITICAL: frequencies from OrcFxAPI are in Hz descending
    freq_hz = np.array(d.frequencies)
    freq_rad_s = hz_to_rad_per_s(freq_hz)
    sort_idx = np.argsort(freq_rad_s)
    freq_rad_s = freq_rad_s[sort_idx]
    periods_s = rad_per_s_to_period_s(freq_rad_s)
    headings = np.array(d.headings)

    # --- Hydrostatics ---
    hs = d.hydrostaticResults[0]
    restoring = hs["restoringMatrix"]
    inertia = hs["inertiaMatrix"]

    hydrostatics = HydrostaticData(
        volume=float(hs["volume"]),
        mass=float(hs["mass"]),
        centre_of_buoyancy=hs["centreOfBuoyancy"].tolist(),
        centre_of_mass=hs["centreOfMass"].tolist(),
        waterplane_area=float(hs["Awp"]),
        Lxx=float(hs["Lxx"]),
        Lyy=float(hs["Lyy"]),
        Lxy=float(hs["Lxy"]),
        centre_of_floatation=hs["centreOfFloatation"].tolist(),
        restoring_matrix=restoring.tolist(),
        inertia_matrix=inertia.tolist(),
    )

    # --- Roll damping ---
    # Radiation coefficients are tabulated at encounter frequencies.
    encounter = getattr(d, "angularEncounterFrequencies", None)
    if encounter is None:
        encounter = hz_to_rad_per_s(freq_hz)
    encounter = np.asarray(encounter, dtype=float)
    if len(encounter) != len(d.rollDampingPercentCritical):
        raise ValueError("Roll damping and encounter frequency grids differ in length")
    order = np.argsort(encounter)
    radiation_freq = np.asarray(encounter)[order]
    radiation_period = rad_per_s_to_period_s(radiation_freq)
    rdpc = np.asarray(d.rollDampingPercentCritical)[order, 0]
    added_mass = np.asarray(d.addedMass)[order]
    damping = np.asarray(d.damping)[order]

    A_44 = added_mass[:, 3, 3]
    B_44 = damping[:, 3, 3]
    C_44 = float(restoring[3, 3])
    I_44 = float(inertia[3, 3])

    # Find peak roll RAO period
    raw_raos = np.array(d.displacementRAOs)  # (nheading, nfreq, 6)
    raw_raos = np.transpose(raw_raos, (1, 0, 2))  # (nfreq, nheading, 6)
    raw_raos = raw_raos[sort_idx, :, :]
    roll_amp = np.abs(raw_raos[:, :, 3])  # roll DOF
    # Convert rotational RAOs from rad/m to deg/m
    roll_amp_deg = radians_to_degrees(roll_amp)

    peak_idx = np.unravel_index(np.argmax(roll_amp_deg), roll_amp_deg.shape)
    peak_period = float(periods_s[peak_idx[0]]) if np.max(roll_amp_deg) > 1e-10 else None
    # Forward speed makes the encounter frequency of the peak depend on the
    # heading relative to the velocity vector (OrcaWave theory, forward
    # speed: omega_e = omega - k_h . U). Neither is read from the file, so
    # the damping row of the peak is used only for a caller-stated zero
    # speed whose encounter frequencies equal the intrinsic ones row by row.
    # Equal sorted grids alone are not zero speed. Otherwise NaN, which the
    # report shows as NOT_EVALUATED.
    zeta_at_peak = None
    if peak_period:
        zeta_at_peak = float("nan")
        intrinsic = hz_to_rad_per_s(freq_hz)
        if (forward_speed == 0.0 and encounter.shape == intrinsic.shape
                and np.allclose(encounter, intrinsic, rtol=1e-9, atol=0)):
            by_intrinsic = np.asarray(d.rollDampingPercentCritical)[sort_idx, 0]
            zeta_at_peak = float(by_intrinsic[peak_idx[0]])

    roll_damping = RollDampingData(
        frequencies_rad_s=radiation_freq.tolist(),
        periods_s=radiation_period.tolist(),
        roll_damping_percent_critical=rdpc.tolist(),
        B_44=B_44.tolist(),
        A_44=A_44.tolist(),
        C_44=C_44,
        I_44=I_44,
        peak_roll_rao_period=peak_period,
        zeta_at_peak=zeta_at_peak,
    )

    # --- Load RAOs (diffraction method) ---
    raw_load = np.array(d.loadRAOsDiffraction)  # (nheading, nfreq, 6)
    raw_load = np.transpose(raw_load, (1, 0, 2))  # (nfreq, nheading, 6)
    raw_load = raw_load[sort_idx, :, :]

    load_amp: Dict[str, List[List[float]]] = {}
    load_phase: Dict[str, List[List[float]]] = {}
    for i, dof in enumerate(DOF_NAMES):
        amp = np.abs(raw_load[:, :, i]) * force_to_newtons
        phase = complex_phase_degrees(raw_load[:, :, i])
        load_amp[dof] = _round_2d(amp)
        load_phase[dof] = _round_2d(phase)

    load_raos = LoadRAOData(
        method="diffraction",
        frequencies_rad_s=freq_rad_s.tolist(),
        periods_s=periods_s.tolist(),
        headings_deg=headings.tolist(),
        amplitude=load_amp,
        phase_deg=load_phase,
    )

    # --- Mesh quality ---
    panels = d.panelGeometry
    areas = np.array([p["area"] for p in panels])
    mesh_quality = MeshQualityData(
        panel_count=len(panels),
        mean_area=float(np.mean(areas)),
        min_area=float(np.min(areas)),
        max_area=float(np.max(areas)),
        area_ratio=float(np.max(areas) / np.min(areas)) if np.min(areas) > 0 else float("inf"),
    )

    # --- Infinite frequency added mass ---
    inf_am = np.array(d.infiniteFrequencyAddedMass)

    # --- Full coefficient arrays for diagonal plots and coupling ---
    added_mass_diag: Dict[str, List[float]] = {}
    damping_diag: Dict[str, List[float]] = {}
    for i, dof in enumerate(DOF_NAMES):
        added_mass_diag[dof] = added_mass[:, i, i].tolist()
        damping_diag[dof] = damping[:, i, i].tolist()

    # --- Stability ---
    stability = _owr_stability(hydrostatics, water_density, gravity, force_to_newtons)
    rog = compute_radii_of_gyration(hydrostatics)

    # --- Natural periods ---
    nat_periods = compute_natural_periods(
        hydrostatics, added_mass_diag, radiation_freq.tolist(),
    )

    # --- Coupling significance ---
    coupling = compute_coupling_significance(
        added_mass_diag, damping_diag,
        added_mass_full=added_mass,
        damping_full=damping,
    )

    # --- Peak displacement responses ---
    peak_resp = compute_peak_responses(raw_raos, periods_s.tolist(), headings.tolist())

    # Use filename stem, cleaned up (remove _ground_truth suffix)
    vessel_name = owr_path.stem.replace("_ground_truth", "").replace("_", " ")

    data = DiffractionReportData(
        vessel_name=vessel_name,
        report_date=datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
        hydrostatics=hydrostatics,
        roll_damping=roll_damping,
        load_raos=load_raos,
        mesh_quality=mesh_quality,
        solver_names=["OrcaWave"],
        source_file=str(owr_path),
        frequencies_rad_s=radiation_freq.tolist(),
        periods_s=radiation_period.tolist(),
        headings_deg=headings.tolist(),
        infinite_freq_added_mass=inf_am.tolist(),
        added_mass_diagonal=added_mass_diag,
        damping_diagonal=damping_diag,
        gm_transverse=stability["gm_transverse"],
        gm_longitudinal=stability["gm_longitudinal"],
        bm_transverse=stability["bm_transverse"],
        bm_longitudinal=stability["bm_longitudinal"],
        kb=stability["kb"],
        radii_of_gyration=rog,
        natural_periods=nat_periods,
        peak_responses=peak_resp,
        coupling_significance=coupling,
    )
    data.executive_warnings = generate_executive_warnings(data)
    if stability["gm_transverse"] is None:
        data.executive_warnings.append(GM_NOT_EVALUATED_WARNING)
    return data


def build_report_data_from_solver_results(
    solver_results: Dict[str, Any],
    owr_path: Optional[Path] = None,
    vessel_name: Optional[str] = None,
    *,
    water_density: Optional[float] = None,
    gravity: Optional[float] = None,
    forward_speed: Optional[float] = None,
) -> DiffractionReportData:
    """Build a DiffractionReportData from multi-solver results.

    If *owr_path* is provided, delegates to ``extract_report_data_from_owr``
    for full physics data (hydrostatics, load RAOs, roll damping, etc.).
    Otherwise builds a minimal data model from the first solver's
    ``DiffractionResults`` (frequencies, added-mass/damping diagonals only).

    Args:
        solver_results: Mapping of solver name to DiffractionResults.
        owr_path: Optional path to OrcaWave .owr file for full extraction.
        vessel_name: Override vessel name (falls back to first solver's).
        water_density: Input water density (kg/m3), passed to the .owr path.
        gravity: Input gravity (m/s2), passed to the .owr path.
        forward_speed: Stated forward speed (m/s), passed to the .owr path.

    Returns:
        Populated DiffractionReportData.
    """
    if forward_speed is not None:
        forward_speed = non_negative("forward speed (m/s)", forward_speed)
    if owr_path is not None:
        data = extract_report_data_from_owr(
            Path(owr_path), water_density=water_density, gravity=gravity,
            forward_speed=forward_speed,
        )
        data.solver_names = list(solver_results.keys())
        if vessel_name:
            data.vessel_name = vessel_name
        return data

    # Minimal path: extract from first solver's DiffractionResults
    first_name = next(iter(solver_results))
    dr = solver_results[first_name]

    freq_rad_s = dr.added_mass.frequencies.values.tolist()
    periods_s = rad_per_s_to_period_s(np.array(freq_rad_s)).tolist()
    # Extract headings from first solver (available in RAO structure)
    headings_list = dr.raos.surge.headings.values.tolist()

    added_mass_diag: Dict[str, List[float]] = {}
    damping_diag: Dict[str, List[float]] = {}
    for i, dof in enumerate(DOF_NAMES):
        added_mass_diag[dof] = [
            float(hm.matrix[i, i]) for hm in dr.added_mass.matrices
        ]
        damping_diag[dof] = [
            float(hm.matrix[i, i]) for hm in dr.damping.matrices
        ]

    return DiffractionReportData(
        vessel_name=vessel_name or dr.vessel_name,
        solver_names=list(solver_results.keys()),
        frequencies_rad_s=freq_rad_s,
        periods_s=periods_s,
        headings_deg=headings_list,
        added_mass_diagonal=added_mass_diag,
        damping_diagonal=damping_diag,
    )
