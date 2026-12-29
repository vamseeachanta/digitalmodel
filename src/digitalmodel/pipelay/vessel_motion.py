"""Pipelay vessel motion at the CoG and at the lay tower or stern roller, over headings (#3829).

For each wave heading in the vessel RAO set, the check gives at the CoG and at
one named point (lay tower top, stern roller, ...):

* pitch [deg] (rigid body: the same at every point),
* heave displacement [m], heave velocity [m/s] and heave acceleration [m/s^2],

each as the significant single amplitude and the Rayleigh most probable maximum
(MPM) over the exposure, and the governing (largest) heading for each.

The point RAO is the rigid-body transfer in
:func:`digitalmodel.marine_ops.installation.crane_tip_motion.crane_tip_raos`
(heave_pt = heave + y*roll - x*pitch; x forward, y port, z up from the CoG,
rotations in radians), with velocity i w X and acceleration -w^2 X. Statistics
come from :func:`~digitalmodel.marine_ops.installation.crane_tip_motion.point_motion_statistics`
(JONSWAP on the RAO frequency grid; MPM = sigma sqrt(2 ln N), N = duration / Tz).

This is a screening step: no motion limits are applied, so no pass or fail is
given. Limits for the lay equipment and pipe are not established here.
"""

from __future__ import annotations

from typing import Any, Dict, Mapping, Optional

import numpy as np

from digitalmodel.common import validate
from digitalmodel.marine_ops.installation.crane_tip_motion import (
    crane_tip_raos,
    point_motion_statistics,
)
from digitalmodel.marine_ops.installation.models import CraneTipConfig, Vessel

DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
QUANTITIES = {
    "pitch_deg": "pitch [deg]",
    "heave_m": "heave displacement [m]",
    "heave_velocity_m_s": "heave velocity [m/s]",
    "heave_acceleration_m_s2": "heave acceleration [m/s^2]",
}


def _oscillator(omega, wn, zeta):
    r = omega / wn
    h = 1.0 / ((1.0 - r**2) + 2j * zeta * r)
    return h


def synthetic_vessel(name: str = "SYNTHETIC pipelay vessel (not a real vessel)") -> Vessel:
    """A SYNTHETIC 6-DOF RAO set for tests and examples. It describes no real vessel.

    Headings 0-180 deg in 15 deg steps (0 following, 90 beam, 180 head seas);
    frequencies 0.20-2.00 rad/s in 0.01 rad/s steps. Shapes (complex, deg/m for
    rotations):

    * heave  = (0.7 + 0.3 sin b) * H(w; 0.60 rad/s, 0.20)
    * pitch  = cos b * (w^2/g) * (180/pi) * H(w; 0.60 rad/s, 0.25) * (-i)
    * roll   = sin b * (w^2/g) * (180/pi) * H(w; 0.45 rad/s, 0.10) * (-i)
    * surge = 0.5 cos b, sway = 0.5 sin b, yaw = 0.2 sin(2b) * (w^2/g)(180/pi)

    with H(w; wn, zeta) = 1 / (1 - r^2 + 2 i zeta r), r = w / wn, and b the heading.
    """
    g = 9.80665
    omega = np.round(np.arange(0.20, 2.0001, 0.01), 2)
    headings = np.arange(0.0, 180.1, 15.0)
    w = omega[:, None]
    b = np.deg2rad(headings)[None, :]
    slope = w**2 / g * 180.0 / np.pi
    c = {
        "surge": 0.5 * np.cos(b) * np.ones_like(w) * (1 + 0j),
        "sway": 0.5 * np.sin(b) * np.ones_like(w) * (1 + 0j),
        "heave": (0.7 + 0.3 * np.sin(b)) * _oscillator(w, 0.60, 0.20),
        "roll": np.sin(b) * slope * _oscillator(w, 0.45, 0.10) * -1j,
        "pitch": np.cos(b) * slope * _oscillator(w, 0.60, 0.25) * -1j,
        "yaw": 0.2 * np.sin(2 * b) * slope * (1 + 0j),
    }
    data = {k: {"amplitude": np.abs(v), "phase": np.rad2deg(np.angle(v))} for k, v in c.items()}
    return Vessel(name=name, rao_frequencies=omega, rao_headings=headings, rao_data=data,
                  crane_tip=CraneTipConfig(0.0, 0.0, 0.0))


def vessel_from_mapping(raos: Mapping[str, Any], name: str = "vessel") -> Vessel:
    """Build a Vessel from {frequencies_rad_s, headings_deg, <dof>: {amplitude, phase}}.

    Amplitudes are (n_freq, n_hdg) in m/m and deg/m, phases in degrees.
    """
    omega = validate.finite_values("frequencies_rad_s", raos["frequencies_rad_s"])
    headings = validate.finite_values("headings_deg", raos["headings_deg"])
    if omega.ndim != 1 or headings.ndim != 1 or not headings.size:
        raise ValueError("frequencies_rad_s and headings_deg need nonempty 1D arrays")
    data = {}
    for dof in DOFS:
        if dof not in raos:
            raise ValueError(f"vessel_motion.raos is missing the {dof} RAO")
        amp = validate.finite_values(f"{dof} amplitude", raos[dof]["amplitude"])
        if "phase" not in raos[dof] and np.any(amp):
            raise ValueError(f"{dof} phase is required for nonzero amplitude")
        phase = validate.finite_values(f"{dof} phase", raos[dof].get("phase", np.zeros_like(amp)))
        if amp.shape != (omega.size, headings.size) or phase.shape != amp.shape:
            raise ValueError(f"{dof} RAO must have shape (n_freq, n_hdg) = ({omega.size}, {headings.size})")
        if not (np.all(np.isfinite(amp)) and np.all(np.isfinite(phase)) and np.all(amp >= 0)):
            raise ValueError(f"{dof} RAO must be finite with amplitudes >= 0")
        data[dof] = {"amplitude": amp, "phase": phase}
    if omega.size < 2 or np.any(np.diff(omega) <= 0) or omega[0] <= 0:
        raise ValueError("frequencies_rad_s must be positive and increasing")
    return Vessel(name=name, rao_frequencies=omega, rao_headings=headings, rao_data=data,
                  crane_tip=CraneTipConfig(0.0, 0.0, 0.0))


def _location_table(vessel: Vessel, point: CraneTipConfig, hs_m, tp_s, duration_s, gamma):
    raos = crane_tip_raos(vessel, point)
    omega = vessel.rao_frequencies
    pitch_amp = vessel.rao_data["pitch"]["amplitude"]
    rows = []
    for j, hdg in enumerate(vessel.rao_headings):
        heave = point_motion_statistics(raos["heave"]["amplitude"][:, j], hs_m, tp_s, omega,
                                        duration_s=duration_s, gamma=gamma)
        pitch = point_motion_statistics(pitch_amp[:, j], hs_m, tp_s, omega,
                                        duration_s=duration_s, gamma=gamma)["displacement"]
        row = {"heading_deg": float(hdg)}
        for key, stats in (("pitch_deg", pitch), ("heave_m", heave["displacement"]),
                           ("heave_velocity_m_s", heave["velocity"]),
                           ("heave_acceleration_m_s2", heave["acceleration"])):
            row[key] = {"significant": float(stats["significant"]), "mpm": float(stats["mpm"])}
        rows.append(row)
    governing = {}
    for key in QUANTITIES:
        top = max(rows, key=lambda r: r[key]["mpm"])
        governing[key] = {"heading_deg": top["heading_deg"], **top[key]}
    return {"offset_m": {"x": point.x_m, "y": point.y_m, "z": point.z_m},
            "by_heading": rows, "governing": governing}


def lay_point_motion_check(
    vessel: Vessel,
    point: CraneTipConfig,
    *,
    hs_m: float,
    tp_s: float,
    duration_s: float = 10800.0,
    gamma: float = 3.3,
    point_name: str = "stern_roller",
) -> Dict[str, Any]:
    """Pitch and heave displacement, velocity and acceleration over headings at CoG and point.

    Returns a JSON-ready dict: ``locations`` -> {"cog", point_name} -> by_heading
    rows and the governing heading for each quantity (largest MPM).
    """
    if point_name == "cog":
        raise ValueError("point_name 'cog' is reserved for the centre of gravity")
    hs_m = validate.positive("hs_m", hs_m)
    tp_s = validate.positive("tp_s", tp_s)
    duration_s = validate.positive("duration_s", duration_s)
    gamma = validate.positive("gamma", gamma)
    args = (hs_m, tp_s, duration_s, gamma)
    return {
        "vessel": vessel.name,
        "sea_state": {"hs_m": hs_m, "tp_s": tp_s, "gamma": gamma, "duration_s": duration_s,
                      "spectrum": "JONSWAP on the RAO frequency grid"},
        "basis": ("rigid-body transfer heave_pt = heave + y*roll - x*pitch (x fwd, y port, z up); "
                  "velocity = w*X, acceleration = w^2*X; significant = 2 sqrt(m); "
                  "Rayleigh MPM = sigma sqrt(2 ln N), N = duration / Tz"),
        "quantities": dict(QUANTITIES),
        "screening_status": "information",
        "limits": "not established (no motion limits applied)",
        "locations": {
            "cog": _location_table(vessel, CraneTipConfig(0.0, 0.0, 0.0), *args),
            point_name: _location_table(vessel, point, *args),
        },
    }


def governing_heading_summary(check: Dict[str, Any]) -> str:
    """Markdown table of the governing heading per quantity at each location."""
    names = list(check["locations"])
    lines = ["| Quantity | " + " | ".join(f"{n}: heading [deg], MPM" for n in names) + " |",
             "|---|" + "---|" * len(names)]
    for key, label in QUANTITIES.items():
        cells = []
        for n in names:
            g = check["locations"][n]["governing"][key]
            cells.append(f"{g['heading_deg']:.0f}, {g['mpm']:.3f}")
        lines.append(f"| {label} | " + " | ".join(cells) + " |")
    return "\n".join(lines) + f"\n\nGoverning heading by MPM; vessel: {check['vessel']}."


def run_vessel_motion(cfg: Mapping[str, Any]) -> Dict[str, Any]:
    """Workflow step for ``pipelay.vessel_motion`` (optional screening)."""
    allowed = {"raos", "point", "hs_m", "tp_s", "duration_s", "gamma"}
    unknown = set(cfg) - allowed
    if unknown:
        raise ValueError(f"unknown vessel_motion keys: {sorted(unknown)}")
    for key in ("raos", "point", "hs_m", "tp_s"):
        if key not in cfg:
            raise ValueError(f"vessel_motion.{key} is required")
    raos = cfg["raos"]
    vessel: Optional[Vessel]
    if raos == "synthetic":
        vessel = synthetic_vessel()
    elif isinstance(raos, Mapping):
        vessel = vessel_from_mapping(raos)
    else:
        raise ValueError("vessel_motion.raos must be 'synthetic' or a mapping of RAO arrays")
    point_cfg = dict(cfg["point"])
    name = str(point_cfg.pop("name", "lay_point"))
    unknown = set(point_cfg) - {"x_m", "y_m", "z_m"}
    if unknown or not {"x_m", "y_m", "z_m"} <= set(point_cfg):
        raise ValueError("vessel_motion.point needs x_m, y_m, z_m (and an optional name)")
    point = CraneTipConfig(*(validate.finite(k, point_cfg[k]) for k in ("x_m", "y_m", "z_m")))
    return lay_point_motion_check(
        vessel, point, hs_m=cfg["hs_m"], tp_s=cfg["tp_s"],
        duration_s=cfg.get("duration_s", 10800.0), gamma=cfg.get("gamma", 3.3),
        point_name=name)
