"""Pure, deterministic calculations for the installation-vessel pamphlet.

Every function here is a composable "workflow" step. They are deterministic:
no ``datetime.now``, no randomness, no network. The only file IO permitted is
through the explicit ``load_*`` helpers, which take an explicit path argument.

Crane suitability, motion envelopes and operability come from other
digitalmodel engines (``vessel_suitability``, ``operation_envelope``,
``weather_window``, parametric RAO database); this module shapes their outputs
into the pamphlet data structure. The one calculation made here is the
closed-form splash-zone slack-sling limit in :func:`compute_splashzone_envelope`.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any
from digitalmodel.common import validate as _v

# ----------------------------------------------------------------------------
# RAO basis vocabulary (lever upgraded as licensed runs complete)
#   barge      -> initial pessimistic 100 m tender-barge proxy
#   drillship  -> ship-shaped proxy, justified by a completed ship diffraction
#   fpso       -> alternate ship-shaped proxy
#   vessel     -> vessel-specific OrcaWave diffraction. ONLY "actual" once a real
#                 vessel RAO artifact is ingested (load_rao_set_from_artifact);
#                 with no artifact synced it honestly falls back to the
#                 ship-shaped proxy (see _effective_provenance below).
# ----------------------------------------------------------------------------
BASIS_MAP = {
    "barge": "Barge",
    "drillship": "Drillship",
    "fpso": "FPSO",
    "vessel": "Drillship",  # ship-shaped fallback proxy until a real RAO artifact is ingested
}
# Default (no-artifact) provenance per basis. "vessel" defaults to the honest
# ship_proxy fallback; it is upgraded to "actual" only when a real vessel RAO
# artifact is actually loaded (see _effective_provenance).
BASIS_PROVENANCE = {
    "barge": "proxy",
    "drillship": "ship_proxy",
    "fpso": "ship_proxy",
    "vessel": "ship_proxy",
}
BASIS_LABEL = {
    "barge": "Generic 100 m barge parametric RAO (initial proxy — pessimistic)",
    "drillship": (
        "Ship-shaped (drillship) parametric RAO — adapted basis, justified by "
        "completed FPSO diffraction run lr_client-4e09_8de9c018adbd"
    ),
    "fpso": "Ship-shaped (FPSO 250 m) parametric RAO — adapted basis",
    "vessel": "Vessel-specific HLV-A RAO (OrcaWave diffraction)",
}
BASIS_HUMAN = {
    "barge": "100 m barge proxy (pessimistic)",
    "drillship": "ship-shaped drillship proxy (justified by completed FPSO diffraction)",
    "fpso": "ship-shaped FPSO proxy",
    "vessel": "vessel-specific OrcaWave RAO",
}

# Honest fallback when basis resolves to "vessel" but NO real RAO artifact is
# available yet (vessel diffraction may be complete, but the OrcaWave RAO export
# has not been synced to this Linux box). We do NOT claim "actual" — we stay on
# the ship-shaped proxy and say so.
VESSEL_PROXY_NOTE = "vessel diffraction complete; RAO artifact not yet synced"
VESSEL_PROXY_LABEL = (
    "Ship-shaped proxy RAO — vessel diffraction complete; RAO artifact not yet "
    "synced (no vessel-specific OrcaWave RAO ingested)"
)
VESSEL_PROXY_HUMAN = "ship-shaped proxy (vessel diffraction complete; RAO artifact not yet synced)"


def _effective_provenance(rao_basis: str, rao_from_artifact: bool = False) -> str:
    """Honest provenance for a basis. "vessel" is only "actual" when a real RAO
    artifact was actually loaded; otherwise it stays on the ship-shaped proxy."""
    if rao_basis == "vessel":
        return "actual" if rao_from_artifact else "ship_proxy"
    return BASIS_PROVENANCE[rao_basis]


def _effective_label(rao_basis: str, rao_from_artifact: bool = False) -> str:
    """Envelope-basis label, honest about the vessel-without-artifact fallback."""
    if rao_basis == "vessel" and not rao_from_artifact:
        return VESSEL_PROXY_LABEL
    return BASIS_LABEL[rao_basis]


def _effective_human(rao_basis: str, rao_from_artifact: bool = False) -> str:
    """Short human basis note, honest about the vessel-without-artifact fallback."""
    if rao_basis == "vessel" and not rao_from_artifact:
        return VESSEL_PROXY_HUMAN
    return BASIS_HUMAN[rao_basis]

DEFAULT_OPERATIONS = ["transit", "dp_station_keeping", "heavy_lift"]
DEFAULT_TP_GRID_S = [6.0, 8.0, 10.0, 12.0, 14.0, 16.0]

# ----------------------------------------------------------------------------
# Roll-damping sensitivity band (#1538 follow-up). HLV-A diffraction was run
# at two external roll-damping (B44) levels: zeta = 5% critical -> roll RAO peak
# 23.5 deg/m; zeta = 10% (bilge keels / appendages) -> roll peak 19.2 deg/m,
# heave 7.17. Roll is strongly damping-controlled at resonance, so the operation
# envelopes (limiting Hs vs Tp) are honestly presented as an UNCERTAINTY BAND
# across the zeta = 5-10% range rather than a single value.
# ----------------------------------------------------------------------------
DAMPING_BAND_NOTE = (
    "Roll-damping sensitivity band: operation envelopes span the zeta = 5-10% "
    "critical roll-damping range (HLV-A external_damping B44: zeta = 5% -> "
    "roll RAO peak 23.5 deg/m; zeta = 10% -> 19.2 deg/m, heave 7.17). Roll is "
    "strongly damping-controlled at resonance, so the limiting Hs at each Tp is "
    "presented as a range rather than a single value: the lower bound uses the "
    "low-damping (zeta = 5%) RAO, the upper bound the high-damping (zeta = 10%, "
    "bilge-keel / appendage) RAO."
)

# ----------------------------------------------------------------------------
# Splash-zone (lowering through the wave zone) constants — DNV-RP-H103 (2011)
# Sec 4 "Lifting through wave zone". Seawater density and g are fixed; the
# lowering speed and snap/slack-sling margin are documented screening values.
# ----------------------------------------------------------------------------
SEAWATER_DENSITY = 1025.0  # kg/m3
GRAVITY = 9.80665  # m/s2
SPLASH_V_LOWERING_MS = 0.5  # crane lowering speed through the wave zone (m/s)
SPLASH_SNAP_DAF = 1.30  # snap / slack-sling margin (DNV-RP-H103 splash-zone DAF)


# ---------------------------------------------------------------- loaders
def load_mudmats(path: str | Path) -> dict[str, dict[str, Any]]:
    """Load the mudmat/structure catalog keyed by structure id."""
    with Path(path).open("r", encoding="utf-8") as stream:
        data = json.load(stream)
    return {m["id"]: m for m in data["structures"]}


def load_jumpers(path: str | Path) -> dict[str, dict[str, Any]]:
    """Load the rigid-jumper catalog keyed by jumper id."""
    with Path(path).open("r", encoding="utf-8") as stream:
        data = json.load(stream)
    return {j["id"]: j for j in data["jumpers"]}


def load_structures(path: str | Path) -> dict[str, dict[str, Any]]:
    """Load the subsea production structure catalog (PLET/manifold/SPS) keyed by id.

    Same schema and normalized shape as ``load_mudmats`` — each record carries
    ``mass_properties.mass_air_te`` which the lift assembly consumes.
    """
    with Path(path).open("r", encoding="utf-8") as stream:
        data = json.load(stream)
    return {s["id"]: s for s in data["structures"]}


# ---------------------------------------------------------------- real RAO artifact ingestion
_RAO_COMPONENT_KEYS = ("surge", "sway", "heave", "roll", "pitch", "yaw")


def _extract_rao_dict(data: Any, path: Path) -> dict[str, Any]:
    """Locate the ``RAOSet.to_dict()`` payload inside ``data``.

    Supports two on-disk shapes:
      * a bare ``RAOSet.to_dict()`` — top-level ``raos`` maps to the per-DOF
        component dicts (``surge``/``heave``/...);
      * a ``DiffractionResults.to_dict()`` wrapper — top-level ``raos`` is itself
        a nested ``RAOSet.to_dict()`` (so it carries ``vessel_name`` + an inner
        ``raos``). Any other top-level value that nests a RAOSet is also accepted.
    """
    if not isinstance(data, dict):
        raise ValueError(
            f"installation_pamphlet: RAO artifact {path} is not a JSON object"
        )
    raos = data.get("raos")
    if isinstance(raos, dict):
        # bare RAOSet.to_dict(): data["raos"] holds the per-DOF component dicts
        if any(k in raos for k in _RAO_COMPONENT_KEYS):
            return data
        # DiffractionResults-style wrapper: data["raos"] is itself a RAOSet.to_dict()
        if isinstance(raos.get("raos"), dict) or "vessel_name" in raos:
            return raos
    # last resort: any nested value that itself looks like a RAOSet.to_dict()
    for value in data.values():
        if (
            isinstance(value, dict)
            and isinstance(value.get("raos"), dict)
            and any(k in value["raos"] for k in _RAO_COMPONENT_KEYS)
        ):
            return value
    raise ValueError(
        f"installation_pamphlet: no RAOSet (top-level 'raos' with per-DOF "
        f"components) found in RAO artifact {path}"
    )


def load_rao_set_from_artifact(path: str | Path):
    """Ingest a real vessel RAO artifact (JSON) into an ``RAOSet``.

    This is the license-free Linux-side ingestion path for a vessel-specific
    OrcaWave diffraction result: a licensed host exports the RAOs as JSON
    (``RAOSet.to_dict()`` or a ``DiffractionResults.to_dict()`` wrapper) and this
    rebuilds the ``RAOSet`` — no OrcFxAPI, no heavy binaries. Pure given the file
    bytes (no datetime / random / network). Raises a clear error if the file is
    missing or malformed.
    """
    from digitalmodel.hydrodynamics.diffraction.output_schemas import RAOSet

    p = Path(path)
    if not p.exists():
        raise FileNotFoundError(
            f"installation_pamphlet: RAO artifact not found: {p}"
        )
    try:
        with p.open("r", encoding="utf-8") as stream:
            data = json.load(stream)
    except (json.JSONDecodeError, OSError) as exc:
        raise ValueError(
            f"installation_pamphlet: RAO artifact {p} is not valid JSON: {exc}"
        ) from exc
    rao_dict = _extract_rao_dict(data, p)
    try:
        return RAOSet.from_dict(rao_dict)
    except (KeyError, TypeError, ValueError) as exc:
        raise ValueError(
            f"installation_pamphlet: RAO artifact {p} is malformed "
            f"(could not rebuild RAOSet): {exc}"
        ) from exc


def _is_vessel_run(run: dict[str, Any], vessel_run_tokens: tuple[str, ...]) -> bool:
    """Match non-empty configured aliases case-insensitively against the input path."""
    inp = str(run.get("input") or "").lower()
    return any(token.strip().lower() in inp for token in vessel_run_tokens if token.strip())


def resolve_rao_artifact(
    rao_basis: str,
    completed_runs: list[dict[str, Any]] | None,
    rao_artifact: str | Path | None = None,
    vessel_run_tokens: tuple[str, ...] = ("hlv-a",),
) -> str | None:
    """Resolve the vessel RAO artifact path, or ``None`` if none is available.

    Only the ``"vessel"`` basis ingests a real artifact. An explicit config path
    (``rao_artifact``) wins; otherwise the path is taken from a ``completed_runs``
    entry carrying a ``rao_artifact`` field and matching the configured vessel.
    """
    if rao_basis != "vessel":
        return None
    if rao_artifact:
        return str(rao_artifact)
    runs = list(completed_runs or [])
    for r in runs:
        if _is_vessel_run(r, vessel_run_tokens) and r.get("rao_artifact"):
            return str(r["rao_artifact"])
    return None


# ---------------------------------------------------------------- lift suitability
def assess_lifts(
    vessel_info: dict[str, Any],
    items: list[dict[str, Any]],
    radius_m: float,
    daf: float | None = None,
    lift_location: str | None = None,
) -> list[dict[str, Any]]:
    """Crane lift suitability per item via the vessel_suitability engine.

    ``vessel_info`` must carry ``"name"`` (the vessel display name used by the
    engine lookup). ``items`` is a list of ``{"item","kind","mass_air_te"}``.
    Give ``daf`` for every item, or ``lift_location`` to take the factor from
    DNVGL-ST-N001 (2016) Table 16-1 at the mass of each item.
    Returns one row dict per lift item. Deterministic.
    """
    from digitalmodel.marine_ops.installation import vessel_suitability as vs

    vessel_name = vessel_info["name"]
    radius_m = _v.positive("radius_m", radius_m)
    rows: list[dict[str, Any]] = []
    for it in items:
        te = _v.positive("mass_air_te", it["mass_air_te"])
        req = vs.LiftRequirement(
            weight_te=te, radius_m=radius_m, daf=daf, lift_location=lift_location
        )
        hook_load_te = te * req.daf
        res = vs.assess_named(vessel_name, req)
        swl = getattr(res, "swl_at_radius_te", None)
        if swl is None or not math.isfinite(swl) or swl <= 0:
            swl = None
        # Both the verdict and the governing lift use this ratio before display rounding.
        utilization_pct = 100 * hook_load_te / swl if swl is not None else None
        rows.append(
            {
                "item": it["item"],
                "kind": it.get("kind"),
                "mass_air_te": te,
                "daf": round(req.daf, 3),
                "daf_basis": req.daf_basis,
                "hook_load_te": round(hook_load_te, 1),
                "swl_at_radius_te": swl,
                "utilization_pct": utilization_pct,
                "defensible": getattr(res, "defensible", None) if swl is not None else None,
                "score": getattr(res, "score", None),
                "limiting": list(getattr(res, "limiting_factors", []) or []),
            }
        )
    return rows


# ---------------------------------------------------------------- envelopes
def _build_rao_set(rao_basis: str, rao_artifact: str | Path | None = None):
    """Construct the RAOSet that drives the operation envelopes for ``rao_basis``.

    Returns ``(rao_set, from_artifact)``. When ``rao_basis == "vessel"`` AND a
    ``rao_artifact`` path is supplied, the REAL ingested vessel RAO drives the
    envelopes (``from_artifact=True``); otherwise the parametric ship/barge proxy
    is built from the validated vessel database (``from_artifact=False``).

    Parametric path ported verbatim from the validated prototype
    ``compute_pamphlet.py``.
    """
    if rao_basis == "vessel" and rao_artifact:
        return load_rao_set_from_artifact(rao_artifact), True

    import numpy as np

    from digitalmodel.orcawave.vessel_database import get_representative_raos
    from digitalmodel.hydrodynamics.diffraction.output_schemas import (
        DOF,
        FrequencyData,
        HeadingData,
        RAOComponent,
        RAOSet,
    )

    vessel_type = BASIS_MAP[rao_basis]
    rao_param = get_representative_raos(vessel_type)
    periods = np.array(rao_param.periods, dtype=float)
    freqs = 2 * math.pi / periods  # rad/s
    heads = np.array(rao_param.headings_deg, dtype=float)
    # engine wants [n_freq x n_head]; parametric stores [n_head x n_freq] -> transpose
    heave = np.array(rao_param.heave_rao).T
    roll = np.array(rao_param.roll_rao).T
    pitch = np.array(rao_param.pitch_rao).T
    zero = np.zeros_like(heave)

    def comp(dof, mag, unit):
        return RAOComponent(
            dof=dof,
            magnitude=mag,
            phase=np.zeros_like(mag),
            frequencies=FrequencyData(
                values=freqs,
                periods=periods,
                count=len(freqs),
                min_freq=float(freqs.min()),
                max_freq=float(freqs.max()),
            ),
            headings=HeadingData(
                values=heads,
                count=len(heads),
                min_heading=float(heads.min()),
                max_heading=float(heads.max()),
            ),
            unit=unit,
        )

    return (
        RAOSet(
            vessel_name=f"Installation vessel ({vessel_type} proxy RAO)",
            analysis_tool="parametric",
            water_depth=1200.0,
            surge=comp(DOF.SURGE, zero.copy(), "m/m"),
            sway=comp(DOF.SWAY, zero.copy(), "m/m"),
            heave=comp(DOF.HEAVE, heave, "m/m"),
            roll=comp(DOF.ROLL, roll, "deg/m"),
            pitch=comp(DOF.PITCH, pitch, "deg/m"),
            yaw=comp(DOF.YAW, zero.copy(), "deg/m"),
            created_date="2026-06-28",
        ),
        False,
    )


def compute_envelopes(
    rao_basis: str,
    operations: list[str],
    tp_grid_s: list[float],
    rao_artifact: str | Path | None = None,
    *,
    _unrounded: bool = False,
) -> dict[str, Any]:
    """Operation envelopes (limiting Hs vs Tp) for each operation.

    Returns an ordered dict keyed by operation name, each value being
    forecast provenance plus ``alpha``, ``hs_by_tp``, ``gov_by_tp`` and
    ``status_by_tp``. ``hs_by_tp`` / ``gov_by_tp`` keys are
    one-decimal Tp strings (e.g. ``"6.0"``) so JSON round-trips stably.
    Insufficient coverage produces a null Hs; capped Hs is a display bound.

    When ``rao_basis == "vessel"`` and ``rao_artifact`` is supplied, the envelopes
    are driven by the REAL ingested vessel RAO instead of the parametric proxy.
    """
    from digitalmodel.marine_ops.operation_envelope import operation_envelope

    rset, _from_artifact = _build_rao_set(rao_basis, rao_artifact)
    tp_grid = [_v.positive("tp_grid_s", t) for t in tp_grid_s]
    if len({f"{t:.1f}" for t in tp_grid}) != len(tp_grid):
        raise ValueError("tp_grid_s has periods sharing a one-decimal key")
    env_out: dict[str, Any] = {}
    for op in operations:
        env = operation_envelope(rset, op, tp_range_s=tp_grid)
        env.require_valid_points()
        hs_by_tp = {f"{round(p.tp_s, 1):.1f}": (p.hs_limit_m if _unrounded else round(p.hs_limit_m, 2)) if p.evaluated else None
                    for p in env.points}
        gov_by_tp = {f"{round(p.tp_s, 1):.1f}": p.governing_dof for p in env.points}
        env_out[op] = {
            "alpha": env.alpha,
            "criterion_type": env.criterion_type,
            "alpha_source": env.alpha_source,
            "citation_sidecar": env.citation_sidecar,
            "hs_by_tp": hs_by_tp,
            "gov_by_tp": gov_by_tp,
            "status_by_tp": {f"{round(p.tp_s, 1):.1f}": p.status for p in env.points},
        }
    return env_out


def compute_envelope_band(
    rao_basis: str,
    operations: list[str],
    tp_grid_s: list[float],
    rao_artifact_low: str | Path | None,
    rao_artifact_high: str | Path | None,
) -> dict[str, Any]:
    """Roll-damping sensitivity BAND of the operation envelopes (#1538).

    Given a LOW-damping (larger roll response, e.g. zeta = 5% critical) and a
    HIGH-damping (smaller roll response, e.g. zeta = 10% with bilge keels /
    appendages) vessel RAO artifact, compute the envelopes for each and zip them
    into an uncertainty band. Roll is strongly damping-controlled at resonance,
    so the limiting Hs vs Tp is honestly a range across the zeta = 5-10% bound
    rather than a single value.

    Returns an ordered dict keyed by operation, each value being::

        {"alpha", "hs_by_tp_low", "hs_by_tp_high", "gov_by_tp_low", "gov_by_tp_high"}

    ``hs_by_tp_low`` / ``hs_by_tp_high`` are the LOWER / UPPER Hs bound at each Tp
    (``min`` / ``max`` of the two damping cases), so the band is always ORDERED
    (``low <= high``) by construction. Physically the lower bound is the
    low-damping (more onerous) case and the upper bound the high-damping case.
    ``gov_by_tp_*`` carry the governing DOF of the respective bound.

    This is purely additive — it composes :func:`compute_envelopes` twice and
    leaves that function's signature and callers untouched. Deterministic.
    """
    low = compute_envelopes(rao_basis, operations, tp_grid_s, rao_artifact=rao_artifact_low)
    high = compute_envelopes(rao_basis, operations, tp_grid_s, rao_artifact=rao_artifact_high)
    band: dict[str, Any] = {}
    for op in operations:
        lo, hi = low[op], high[op]
        hs_low: dict[str, float | None] = {}
        hs_high: dict[str, float | None] = {}
        gov_low: dict[str, str] = {}
        gov_high: dict[str, str] = {}
        for key, a in lo["hs_by_tp"].items():
            b = hi["hs_by_tp"][key]
            if a is None or b is None:
                hs_low[key] = hs_high[key] = None
                gov_low[key] = gov_high[key] = 'coverage'
                continue
            # order the band by Hs so hs_by_tp_low <= hs_by_tp_high always holds;
            # track which damping case supplied each bound for the governing DOF.
            if a <= b:
                hs_low[key], hs_high[key] = a, b
                gov_low[key], gov_high[key] = lo["gov_by_tp"][key], hi["gov_by_tp"][key]
            else:
                hs_low[key], hs_high[key] = b, a
                gov_low[key], gov_high[key] = hi["gov_by_tp"][key], lo["gov_by_tp"][key]
        band[op] = {
            "alpha": lo["alpha"],
            "hs_by_tp_low": hs_low,
            "hs_by_tp_high": hs_high,
            "gov_by_tp_low": gov_low,
            "gov_by_tp_high": gov_high,
        }
    return band


# ---------------------------------------------------------------- splash-zone envelope
def compute_splashzone_envelope(
    structure: dict[str, Any],
    tp_grid_s: list[float],
    v_lowering_ms: float = SPLASH_V_LOWERING_MS,
    snap_daf: float = SPLASH_SNAP_DAF,
    *,
    _unrounded: bool = False,
) -> dict[str, Any]:
    """Closed-form per-structure splash-zone Hs limit vs Tp (DNV-RP-H103 Sec 4).

    Deterministic, pure (no datetime / random / network). For each peak period
    ``Tp`` it returns the significant wave height ``Hs`` at which the structure
    can no longer be lowered through the wave zone without risking a *snap*
    (slack-sling) load on the hoist wire.

    Wave-zone kinematics (deep-water linear wave theory, DNV-RP-C205 / RP-H103
    Sec 4.6). A characteristic surface vertical water-particle motion scales with
    Hs and Tp as

        v_w = pi * Hs / Tp          (vertical particle velocity amplitude, m/s)
        a_w = 2 * pi^2 * Hs / Tp^2  (vertical particle acceleration amplitude, m/s^2)

    (these are ``omega * zeta_a`` and ``omega^2 * zeta_a`` with omega = 2*pi/Tp and
    a wave amplitude zeta_a = Hs/2). The crane lowers the object at ``v_lowering``,
    so the slamming / drag relative velocity is ``v_rel = v_w + v_lowering``.

    Hydrodynamic forces on the object in the splash zone (DNV-RP-H103 Sec 4.6):

        F_slam   = 0.5 * rho * Cs * A_bottom * v_rel^2        (slamming impact)
        F_drag   = 0.5 * rho * Cd * A_bottom * v_rel^2        (form drag)
        F_inertia= rho * (1 + Ca) * V * a_w                   (Froude-Krylov + added mass)

    with rho = 1025 kg/m^3, ``Cs``/``Cd``/``Ca`` and ``A_bottom``/``V`` taken from the
    structure catalog (``hydrodynamic_coefficients``, ``projected_areas.bottom_m2``,
    ``mass_properties.displaced_volume_m3``).

    Governing (snap / slack-sling) criterion — DNV-RP-H103 Sec 4.6 "snap forces":
    the hoist wire must stay in tension over the whole motion cycle, i.e. the
    characteristic upward hydrodynamic force must not exceed the submerged weight
    reduced by a documented margin::

        F_slam + F_drag + F_inertia  <=  W_sub / snap_daf

    Solving that (a quadratic in Hs, since v_rel is affine in Hs and a_w is linear
    in Hs) gives the limiting ``Hs(Tp)``. The governing term is whichever of slam /
    drag / inertia is largest at that limit.

    A future OrcaFlex dynamic lowering run (licensed installation path) is the
    verification route for these closed-form limits — NOT computed here.
    """
    rho = float(SEAWATER_DENSITY)
    hc = structure["hydrodynamic_coefficients"]
    cs = _v.non_negative("slamming_coefficient_Cs", hc["slamming_coefficient_Cs"])
    cd = _v.non_negative("drag_coefficient_Cd", hc["drag_coefficient_Cd"])
    ca = _v.non_negative("added_mass_coefficient_Ca", hc["added_mass_coefficient_Ca"])
    a_bottom = _v.non_negative("bottom_m2", structure["projected_areas"]["bottom_m2"])
    mp = structure["mass_properties"]
    volume = _v.non_negative("displaced_volume_m3", mp["displaced_volume_m3"])
    # A buoyant or weightless object has no slack-sling limit to solve for.
    w_sub_n = _v.positive("submerged_weight_kn", mp["submerged_weight_kn"]) * 1000.0

    v_low = _v.non_negative("v_lowering_ms", v_lowering_ms)
    # max allowable upward hydrodynamic force (N)
    snap_daf = _v.positive("snap_daf", snap_daf)
    if snap_daf < 1:
        raise ValueError("snap_daf must be at least 1")
    target = w_sub_n / snap_daf

    k_qs = 0.5 * rho * (cs + cd) * a_bottom  # slam+drag coefficient (x v_rel^2)
    k_in = rho * (1.0 + ca) * volume  # inertia coefficient (x acceleration)
    if k_qs == 0.0 and k_in == 0.0:
        raise ValueError("structure has no slam, drag or inertia term; Hs limit undefined")

    periods = [_v.positive(f"tp_grid_s[{i}]", t) for i, t in enumerate(tp_grid_s)]
    keys = [f"{round(tp, 1):.1f}" for tp in periods]
    for key in set(keys):
        if keys.count(key) > 1:
            raise ValueError(
                f"tp_grid_s has {keys.count(key)} periods that all report as {key} s"
            )
    hs_by_tp: dict[str, float] = {}
    gov_by_tp: dict[str, str] = {}
    for tp in periods:
        c1 = math.pi / tp  # v_w = c1 * Hs
        c2 = 2.0 * math.pi**2 / tp**2  # a_w = c2 * Hs
        # k_qs*(c1*Hs + v_low)^2 + k_in*c2*Hs = target  ->  a*Hs^2 + b*Hs + c = 0
        a = k_qs * c1**2
        b = 2.0 * k_qs * c1 * v_low + k_in * c2
        c = k_qs * v_low**2 - target
        if c > 0:
            raise ValueError("Lowering exceeds the snap allowance even in still water")
        if a == 0.0:
            # No slam or drag area: the condition is linear, b*Hs + c = 0.
            hs = max(-c / b, 0.0)
        else:
            # a > 0 and c <= 0 whenever a root is >= 0, so disc >= 0 there.
            disc = b * b - 4.0 * a * c
            hs = -2 * c / (b + math.sqrt(disc)) if c else 0.0
        v_rel = c1 * hs + v_low
        a_w = c2 * hs
        f_slam = 0.5 * rho * cs * a_bottom * v_rel**2
        f_drag = 0.5 * rho * cd * a_bottom * v_rel**2
        f_iner = k_in * a_w
        gov = max(
            ((f_slam, "slam"), (f_drag, "drag"), (f_iner, "inertia")),
            key=lambda x: x[0],
        )[1]
        key = f"{round(tp, 1):.1f}"
        hs_by_tp[key] = hs if _unrounded else math.floor(hs * 100) / 100
        gov_by_tp[key] = gov

    return {
        "id": structure.get("id"),
        "name": structure.get("name"),
        "submerged_weight_kn": round(w_sub_n / 1000.0, 2),
        "bottom_area_m2": a_bottom,
        "daf": float(snap_daf),
        "v_lowering_ms": v_low,
        "hs_by_tp": hs_by_tp,
        "gov_by_tp": gov_by_tp,
    }


def compute_splashzone_set(
    lifts: list[dict[str, Any]],
    tp_grid_s: list[float],
    heavy_lift_env: dict[str, Any] | None = None,
) -> list[dict[str, Any]]:
    """Per-structure splash-zone envelopes for every lift carrying hydro data.

    Each lift item may carry a ``catalog_record`` (the full mudmat / structure
    catalog dict). Items that expose ``hydrodynamic_coefficients`` +
    ``projected_areas`` + ``mass_properties.displaced_volume_m3`` get a closed-form
    splash-zone envelope. When ``heavy_lift_env`` (the vessel-motion heavy-lift
    envelope from :func:`compute_envelopes`) is supplied, each structure also gets
    a ``combined_hs_by_tp`` = min(vessel heavy-lift limit, structure splash-zone
    limit) — the governing lowering limit. Deterministic.
    """
    out: list[dict[str, Any]] = []
    hl = None if heavy_lift_env is None else (heavy_lift_env.get("hs_by_tp") or {})
    for it in lifts:
        rec = it.get("catalog_record")
        if not isinstance(rec, dict):
            continue
        if "hydrodynamic_coefficients" not in rec or "projected_areas" not in rec:
            continue
        if "displaced_volume_m3" not in (rec.get("mass_properties") or {}):
            continue
        env = compute_splashzone_envelope(rec, tp_grid_s, _unrounded=True)
        env["item"] = it.get("item")
        env["kind"] = it.get("kind")
        if hl is not None:
            combined: dict[str, float | None] = {}
            for key, hs in env["hs_by_tp"].items():
                v = hl.get(key)
                if v is None:
                    combined[key] = None
                else:
                    limit = min(hs, _v.non_negative(f"hs_by_tp[{key}]", v))
                    combined[key] = math.floor(limit * 100) / 100
            env["combined_hs_by_tp"] = combined
        env["hs_by_tp"] = {k: math.floor(h * 100) / 100 for k, h in env["hs_by_tp"].items()}
        out.append(env)
    return out


# ---------------------------------------------------------------- operability
def compute_operability(hs_scatter_limits: list[float]) -> list[dict[str, Any]]:
    """Weather-window operability table (% time below each Hs limit)."""
    for _i, _hs in enumerate(hs_scatter_limits):
        _v.non_negative(f"hs_scatter_limits[{_i}]", _hs)
    from digitalmodel.orcaflex.weather_window import ScatterDiagram, OperabilityTable

    limits = [float(h) for h in hs_scatter_limits]
    return OperabilityTable(hs_limits=limits, scatter=ScatterDiagram()).generate_table()


# ---------------------------------------------------------------- RAO basis selection
def _is_diffraction(run: dict[str, Any]) -> bool:
    wf = (run.get("workflow") or "").lower()
    inp = (run.get("input") or "").lower()
    return (
        "diffraction" in wf
        or "diffraction" in inp
        or "orcawave" in wf
        or "orcawave" in inp
    )


def select_rao_basis(
    completed_runs: list[dict[str, Any]],
    vessel_run_tokens: tuple[str, ...] = ("hlv-a",),
) -> str:
    """Pure RAO-basis selection from a list of completed-run dicts.

    Rules (ported from the prototype adapt.py):
      * any run input matches a configured vessel token                       -> "vessel"
      * a diffraction/orcawave run input contains "fpso"/"ship" -> "drillship"
      * any diffraction/orcawave run exists                     -> "drillship"
      * otherwise                                               -> "barge"
    """
    runs = list(completed_runs or [])
    diffraction = [r for r in runs if _is_diffraction(r)]
    if any(_is_vessel_run(r, vessel_run_tokens) for r in runs):
        return "vessel"
    if any(
        ("fpso" in (r.get("input") or "").lower() or "ship" in (r.get("input") or "").lower())
        for r in diffraction
    ):
        return "drillship"
    if diffraction:
        return "drillship"
    return "barge"


def select_basis_run_id(
    completed_runs: list[dict[str, Any]],
    rao_basis: str,
    vessel_run_tokens: tuple[str, ...] = ("hlv-a",),
) -> str | None:
    """Run id that justifies the selected basis (None for the barge default)."""
    runs = list(completed_runs or [])
    diffraction = [r for r in runs if _is_diffraction(r)]
    if rao_basis == "vessel":
        matching = [r for r in runs if _is_vessel_run(r, vessel_run_tokens)]
        supplier = next((r for r in matching if r.get("rao_artifact")), None)
        return (supplier or (matching[0] if matching else {})).get("run_id")
    if rao_basis in ("drillship", "fpso"):
        for r in diffraction:
            inp = (r.get("input") or "").lower()
            if "fpso" in inp or "ship" in inp:
                return r.get("run_id")
        if diffraction:
            return diffraction[0].get("run_id")
    return None


# ---------------------------------------------------------------- provenance manifest
def build_provenance(
    completed_runs: list[dict[str, Any]],
    rao_basis: str,
    vessel_name: str = "HLV-A",
    structure_catalog_used: bool = False,
    splashzone_computed: bool = False,
    rao_from_artifact: bool = False,
    damping_band: bool = False,
    vessel_run_tokens: tuple[str, ...] = ("hlv-a",),
    artifact_path: str | None = None,
) -> dict[str, Any]:
    """Run-state provenance manifest (T1..T8). Pure.

    Returns the full run-state object (vessel, basis, provenance, basis run id,
    completed-run count, and the ordered task list) used to render the analysis
    progress panel and the per-section provenance badges.

    When ``structure_catalog_used`` is True the T8 task (manifold/PLET structure
    catalog) reflects the real ``subsea_structures.json`` catalog (status
    ``actual``) instead of the retired hardcoded proxy.

    When ``splashzone_computed`` is True the T5 task (per-structure splash-zone
    envelope) reflects the closed-form DNV-RP-H103 result (status ``actual``,
    first-principles, like T8) instead of the ``pending`` OrcaFlex placeholder.
    An OrcaFlex dynamic lowering run remains the future verification upgrade.

    ``rao_from_artifact`` governs the HONESTY of the RAO provenance (T3/T4): the
    ``"vessel"`` basis is only marked ``actual`` (OrcaWave diffraction) when a REAL
    vessel RAO artifact was actually ingested. With no artifact synced it stays on
    the ship-shaped proxy and carries the "RAO artifact not yet synced" note.

    When ``damping_band`` is True the manifest carries a ``damping_note``
    (:data:`DAMPING_BAND_NOTE`) recording that the operation envelopes are a
    zeta = 5-10% roll-damping sensitivity band (roll is damping-controlled at
    resonance). The T-task list is unchanged (the note is additive).
    """
    runs = list(completed_runs or [])
    prov = _effective_provenance(rao_basis, rao_from_artifact)
    basis_run_id = select_basis_run_id(runs, rao_basis, vessel_run_tokens)
    if rao_from_artifact and artifact_path:
        basis_run_id = next((run.get("run_id") for run in runs
                             if _is_vessel_run(run, vessel_run_tokens)
                             and str(run.get("rao_artifact")) == artifact_path), None)
    basis_note = _effective_human(rao_basis, rao_from_artifact)
    rao_source = "OrcaWave diffraction" if prov == "actual" else "parametric ship RAO"

    def task(tid, section, title, status, basis, source, run_id=None):
        return {
            "id": tid,
            "section": section,
            "title": title,
            "status": status,
            "basis": basis,
            "source": source,
            "run_id": run_id,
        }

    tasks = [
        task(
            "T1", 1, "Vessel particulars & crane curve", "actual",
            "Cited vessel database", "vessel_db.loader (curated + worldenergydata)",
        ),
        task(
            "T2", 2, "Crane lift suitability (6 items)", "actual",
            "Interpolated crane curve + DNV DAF", "vessel_suitability.assess_named",
        ),
        task(
            "T3", 3, "Vessel motion RAO", prov,
            basis_note, rao_source, basis_run_id,
        ),
        task(
            "T4", 3, "Operation envelopes (Hs/Tp)", prov,
            "operation_envelope on T3 RAO", "operation_envelope", basis_run_id,
        ),
        (
            task(
                "T5", 3, "Per-structure splash-zone envelope", "actual",
                "Closed-form DNV-RP-H103 splash-zone (slamming + drag + added-mass "
                "inertia, snap / slack-sling criterion) from catalog hydro coefficients",
                "calculations.compute_splashzone_envelope (closed-form; OrcaFlex "
                "dynamic run is the future verification path)",
            )
            if splashzone_computed
            else task(
                "T5", 3, "Per-structure splash-zone envelope", "pending",
                "Needs OrcaFlex installation run per structure",
                "OrcaFlex (licensed) — not yet queued",
            )
        ),
        task(
            "T6", 5, "Weather-window operability", "generic",
            "Independent hs_scatter_limits on generic scatter", "weather_window.OperabilityTable",
        ),
        task(
            "T7", 7, "DP / mooring statistical risk", "actual",
            "IMCA + HSE RR444 + DNV statistics", "industry datasets",
        ),
        (
            task(
                "T8", 4, "Manifold / PLET structure catalog", "actual",
                "Catalog entries (PLET/manifold/SPS) computed from first principles "
                "(DNV-RP-H103)",
                "examples/demos/gtm/data/subsea_structures.json catalog",
            )
            if structure_catalog_used
            else task(
                "T8", 4, "Manifold / PLET structure catalog", "proxy",
                "Proxy entry — real catalog pending",
                "examples/demos/gtm (mudmat only)",
            )
        ),
    ]
    manifest: dict[str, Any] = {
        "vessel": vessel_name,
        "rao_basis": rao_basis,
        "rao_provenance": prov,
        "basis_run_id": basis_run_id,
        "n_completed_runs": len(runs),
        "tasks": tasks,
    }
    if damping_band:
        manifest["damping_note"] = DAMPING_BAND_NOTE
    return manifest


# ---------------------------------------------------------------- assembly
def assemble_result(
    vessel_info: dict[str, Any],
    lifts: list[dict[str, Any]],
    radius_m: float,
    daf: float | None,
    rao_basis: str,
    operations: list[str],
    tp_grid_s: list[float],
    hs_scatter_limits: list[float],
    completed_runs: list[dict[str, Any]],
    rao_artifact: str | Path | None = None,
    rao_artifact_low: str | Path | None = None,
    rao_artifact_high: str | Path | None = None,
    vessel_run_tokens: tuple[str, ...] = ("hlv-a",),
    lift_location: str | None = None,
) -> dict[str, Any]:
    """Compose the full deterministic pamphlet ``result`` payload (pure).

    When ``rao_basis == "vessel"`` and a real vessel RAO artifact is resolvable
    (explicit ``rao_artifact`` path, or a ``completed_runs`` entry carrying a
    ``rao_artifact`` field), the operation envelopes are driven by the REAL
    ingested RAO and provenance is honestly marked ``actual``. Otherwise the
    vessel basis honestly falls back to the ship-shaped proxy.

    Roll-damping sensitivity BAND (#1538). When ``rao_basis == "vessel"`` AND BOTH
    ``rao_artifact_low`` (low-damping / larger roll / more onerous) and
    ``rao_artifact_high`` (high-damping / smaller roll) are supplied, the result
    additionally carries an ``envelope_band`` (from :func:`compute_envelope_band`)
    plus a ``damping_note``, and the provenance manifest is built with
    ``damping_band=True`` (so it too carries a ``damping_note``). This drives the
    §3 roll-damping band section in the rendered pamphlet.

    Single-vs-band behavior (least-surprising, documented): the single-case §3
    envelopes / table always render. An explicit or completed-run-resolved single
    ``rao_artifact`` wins as their driver (behavior unchanged from before the
    band). Otherwise, when a band is active, the single case is driven by the
    LOW-damping (``rao_artifact_low``, zeta = 5%, more onerous) bound so the
    single-case table stays conservative and coincides with the band's lower edge;
    provenance is then honestly ``actual`` (a real vessel RAO drove it). When
    neither ``rao_artifact_low``/``rao_artifact_high`` is supplied, behavior is
    EXACTLY as before: no ``envelope_band``/``damping_note`` keys, ``damping_band``
    defaults false, and the single ``rao_artifact`` path is fully intact.
    """
    artifact_path = resolve_rao_artifact(rao_basis, completed_runs, rao_artifact, vessel_run_tokens)
    band_active = bool(
        rao_basis == "vessel" and rao_artifact_low and rao_artifact_high
    )
    # Single-case §3 driver: an explicit/resolved single artifact wins; else, when a
    # band is configured, drive the single case from the LOW (more-onerous) bound so
    # the single-case table is conservative and matches the band's lower edge.
    single_artifact = artifact_path
    if single_artifact is None and band_active:
        single_artifact = str(rao_artifact_low)
    rao_from_artifact = single_artifact is not None
    lift_rows = assess_lifts(vessel_info, lifts, radius_m, daf, lift_location)
    envelopes = compute_envelopes(
        rao_basis, operations, tp_grid_s, rao_artifact=single_artifact, _unrounded=True
    )
    envelope_band = (
        compute_envelope_band(
            rao_basis, operations, tp_grid_s, rao_artifact_low, rao_artifact_high
        )
        if band_active
        else None
    )
    splashzone = compute_splashzone_set(
        lifts, tp_grid_s, heavy_lift_env=envelopes.get("heavy_lift")
    )
    for envelope in envelopes.values():
        envelope["hs_by_tp"] = {
            key: None if height is None else round(height, 2)
            for key, height in envelope["hs_by_tp"].items()
        }
    op_table = compute_operability(hs_scatter_limits)
    structure_catalog_used = any(
        str(it.get("source")) == "structure" for it in lifts
    )
    provenance = build_provenance(
        completed_runs,
        rao_basis,
        vessel_name=vessel_info.get("name", "Installation vessel"),
        structure_catalog_used=structure_catalog_used,
        splashzone_computed=bool(splashzone),
        rao_from_artifact=rao_from_artifact,
        damping_band=band_active,
        vessel_run_tokens=vessel_run_tokens,
        artifact_path=single_artifact,
    )
    result: dict[str, Any] = {
        "vessel": vessel_info,
        "lift_radius_m": float(radius_m),
        "daf": None if daf is None else float(daf),
        "lift_location": lift_location,
        "lifts": lift_rows,
        "envelopes": envelopes,
        "splashzone": splashzone,
        "tp_grid_s": [float(t) for t in tp_grid_s],
        "rao_basis": rao_basis,
        "rao_provenance": _effective_provenance(rao_basis, rao_from_artifact),
        "rao_from_artifact": rao_from_artifact,
        "rao_artifact": str(single_artifact) if single_artifact else None,
        "envelope_proxy": _effective_label(rao_basis, rao_from_artifact),
        "op_table": op_table,
        "provenance": provenance,
    }
    if band_active:
        result["envelope_band"] = envelope_band
        result["damping_note"] = DAMPING_BAND_NOTE
    return result
