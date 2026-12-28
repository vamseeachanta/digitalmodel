"""Droop control simulator — governor/AVR droop, parallel load sharing.

Models frequency-power and voltage-reactive-power droop characteristics
for synchronous generators operating in parallel on an islanded microgrid.

References
----------
PowerSimulationsDynamics.jl, outer control equations (2f, 2g), steady state
with zero power references. See the power module report for the source link.
Applicability of IEEE 1547.4-2011 §5 is not established.

No-load speed (#7106 finding F7): a governor's optional ``no_load_freq_hz``
shifts its droop line, P = rated * (f_nl - f) / (f_nom * droop/100), clamped
to [0, rated]. The droop slope stays referred to the nominal frequency. Left
unset, f_nl is the nominal frequency and every result is as before. The shift
is algebraically the same as a non-zero power reference
P_ref = rated * (f_nl - f_nom) / (f_nom * droop/100) in the droop equation.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from fractions import Fraction

from digitalmodel.common.validate import in_range, non_negative, positive


def _check_governor(governor: "GovernorDroop") -> None:
    """Require positive finite ratings and speeds, and finite droop in [0, 10] %."""
    if not isinstance(governor, GovernorDroop):
        raise ValueError("governor must be a GovernorDroop record")
    try:
        positive("governor.rated_power_kw", governor.rated_power_kw)
        in_range("governor.droop_percent", governor.droop_percent, 0, 10)
        positive("governor.nominal_freq_hz", governor.nominal_freq_hz)
        if governor.no_load_freq_hz is not None:
            positive("governor.no_load_freq_hz", governor.no_load_freq_hz)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _no_load_freq(governor: "GovernorDroop") -> float:
    """Return the validated governor's positive no-load or nominal speed in Hz."""
    if governor.no_load_freq_hz is None:
        return float(governor.nominal_freq_hz)
    return float(governor.no_load_freq_hz)


def _check_avr(avr: "AVRDroop") -> None:
    """Require a positive finite rating and voltage, and finite droop in [0, 10] %."""
    if not isinstance(avr, AVRDroop):
        raise ValueError("avr must be an AVRDroop record")
    try:
        positive("avr.rated_reactive_kvar", avr.rated_reactive_kvar)
        in_range("avr.droop_percent", avr.droop_percent, 0, 10)
        positive("avr.nominal_voltage_v", avr.nominal_voltage_v)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


@dataclass
class GovernorDroop:
    """Governor droop characteristic for active power control.

    Parameters
    ----------
    rated_power_kw : float
        Generator rated active power [kW].
    droop_percent : float
        Speed droop setting [%]. Must be in [0, 10]. Typical: 4-5%.
    nominal_freq_hz : float
        Nominal system frequency [Hz]. Default 60.0.
    no_load_freq_hz : float or None
        No-load speed setting as a frequency [Hz], finite and > 0. Default None
        (the nominal frequency, so the unit carries 0 kW at nominal frequency).
    """

    rated_power_kw: float
    droop_percent: float
    nominal_freq_hz: float = 60.0
    no_load_freq_hz: float | None = None

    def __post_init__(self) -> None:
        _check_governor(self)


@dataclass
class AVRDroop:
    """AVR droop characteristic for reactive power control.

    Parameters
    ----------
    rated_reactive_kvar : float
        Generator rated reactive power [kVAR].
    droop_percent : float
        Voltage droop setting [%]. Must be in [0, 10].
    nominal_voltage_v : float
        Nominal system voltage [V]. Default 480.0.
    """

    rated_reactive_kvar: float
    droop_percent: float
    nominal_voltage_v: float = 480.0

    def __post_init__(self) -> None:
        _check_avr(self)


@dataclass
class Generator:
    """Generator with governor and AVR droop settings.

    Parameters
    ----------
    gen_id : str
        Unique identifier.
    governor : GovernorDroop
        Governor droop characteristic.
    avr : AVRDroop
        AVR droop characteristic.
    is_isochronous : bool
        If True, generator holds nominal frequency. Default False.
    """

    gen_id: str
    governor: GovernorDroop
    avr: AVRDroop
    is_isochronous: bool = False


def power_at_frequency(governor: GovernorDroop, frequency_hz: float) -> float:
    """Compute active power output at a given frequency.

    Uses the linear droop equation:
        P = rated_power * (f_nl - f) / (f_nom * droop/100)

    with f_nl the no-load frequency (default f_nom). Clamped to [0, rated_power].

    Parameters
    ----------
    governor : GovernorDroop
        Positive finite rating and speeds, finite droop in [0, 10] %.
    frequency_hz : float
        Finite non-negative real system frequency [Hz].

    Returns
    -------
    float
        Active power output [kW].
    """
    _check_governor(governor)
    try:
        frequency_hz = non_negative("frequency_hz", frequency_hz)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if governor.droop_percent == 0:
        return 0.0
    f_nom = float(governor.nominal_freq_hz)
    drop_pct = max(0.0, _no_load_freq(governor) - frequency_hz) / f_nom * 100.0
    return float(governor.rated_power_kw) * min(1.0, drop_pct / float(governor.droop_percent))


def reactive_at_voltage(avr: AVRDroop, voltage_v: float) -> float:
    """Compute reactive power output at a given voltage.

    Uses the linear droop equation:
        Q = rated_reactive * (v_nom - v) / (v_nom * droop/100)

    Clamped to [0, rated_reactive].

    Parameters
    ----------
    avr : AVRDroop
        Positive finite rating and voltage, finite droop in [0, 10] %.
    voltage_v : float
        Finite non-negative real system voltage [V].

    Returns
    -------
    float
        Reactive power output [kVAR].
    """
    _check_avr(avr)
    try:
        voltage_v = non_negative("voltage_v", voltage_v)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if avr.droop_percent == 0:
        return 0.0
    v_nom = float(avr.nominal_voltage_v)
    drop_pct = max(0.0, v_nom - voltage_v) / v_nom * 100.0
    return float(avr.rated_reactive_kvar) * min(1.0, drop_pct / float(avr.droop_percent))


def _total_power_at_freq(
    generators: list[Generator],
    frequency_hz: float,
    iso_load_kw: float,
) -> float:
    """Sum of all generator outputs at a given frequency.

    Isochronous generators contribute ``iso_load_kw`` (the remainder).
    Droop generators contribute per their droop curve.
    """
    total = 0.0
    for gen in generators:
        if gen.is_isochronous:
            continue
        total += power_at_frequency(gen.governor, frequency_hz)
    return total


def parallel_load_sharing(
    generators: list[Generator],
    total_load_kw: float,
    nominal_freq_hz: float = 60.0,
) -> dict:
    """Find equilibrium frequency and generator power outputs.

    For droop-only systems, finds the frequency where sum of generator
    outputs equals total load via bisection. For mixed isochronous/droop
    systems, isochronous generators hold nominal frequency and absorb
    the remaining load after droop generators contribute.

    Parameters
    ----------
    generators : list[Generator]
        Nonempty list or tuple of uniquely named generators with valid governors
        and AVRs. Droop units require positive droop. Only droop units may set
        a no-load speed. The isochronous flag is a Python bool.
    total_load_kw : float
        Finite non-negative real active load to serve [kW].
    nominal_freq_hz : float
        Positive finite real frequency [Hz], shared by all governors. Default 60.0.

    Returns
    -------
    dict
        frequency_hz : float
        gen_outputs : list[dict] with gen_id, power_kw, pct_rated
        unserved_kw : float
    """
    if not isinstance(generators, (list, tuple)) or not all(
        isinstance(g, Generator) for g in generators
    ):
        raise ValueError("generators must be a sequence of Generator records")
    if any(g.is_isochronous is True for g in generators):
        return _solve_with_isochronous(generators, total_load_kw, nominal_freq_hz)
    return _solve_droop_only(generators, total_load_kw, nominal_freq_hz)


def _check_generators(generators: list[Generator]) -> None:
    if not isinstance(generators, (list, tuple)) or not generators:
        raise ValueError("generators must be a non-empty sequence")
    ids = set()
    for g in generators:
        if not isinstance(g, Generator) or not isinstance(g.governor, GovernorDroop):
            raise ValueError("generators must contain Generator records with governors")
        if not isinstance(g.gen_id, str) or not g.gen_id.strip() or g.gen_id in ids:
            raise ValueError("gen_id must be a unique non-empty string")
        ids.add(g.gen_id)
        if not isinstance(g.is_isochronous, bool):
            raise ValueError("is_isochronous must be a boolean")
        _check_governor(g.governor)
        _check_avr(g.avr)
        if g.governor.nominal_freq_hz != generators[0].governor.nominal_freq_hz:
            raise ValueError("generators must share nominal_freq_hz")
        if g.is_isochronous and g.governor.no_load_freq_hz is not None:
            raise ValueError(
                f"generator {g.gen_id!r} is isochronous; no_load_freq_hz applies to droop units only"
            )


def _check_load_case(
    generators: list[Generator], total_load_kw: float, nominal_freq_hz: float
) -> tuple[float, float]:
    """Check the generator group, non-negative load and positive shared frequency."""
    _check_generators(generators)
    try:
        total_load_kw = non_negative("total_load_kw", total_load_kw)
        nominal_freq_hz = positive("nominal_freq_hz", nominal_freq_hz)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if generators[0].governor.nominal_freq_hz != nominal_freq_hz:
        raise ValueError("nominal_freq_hz must match the generator settings")
    for g in generators:
        if not g.is_isochronous and g.governor.droop_percent == 0:
            raise ValueError(
                f"generator {g.gen_id!r} has 0 % droop but is_isochronous=False; "
                "a 0 % droop machine is isochronous"
            )
    return total_load_kw, nominal_freq_hz


def _solve_with_isochronous(
    generators: list[Generator],
    total_load_kw: float,
    nominal_freq_hz: float,
) -> dict:
    """Solve a valid parallel load case with at least one isochronous generator.

    Isochronous generators hold nominal frequency. Droop generators
    output their droop-line power at nominal frequency (zero unless a
    no-load setting is above nominal). Isochronous generators absorb
    the remaining load. If the droop units alone carry more than the load
    at nominal frequency, the isochronous units unload to 0 kW and the droop
    units set a frequency above nominal; reverse power is not modelled.
    If the load is above the droop output at nominal plus the isochronous
    rating, the isochronous units run at their ratings and the droop units
    carry the rest at a frequency below nominal (isochronous saturation).
    """
    total_load_kw, nominal_freq_hz = _check_load_case(generators, total_load_kw, nominal_freq_hz)
    if not any(g.is_isochronous for g in generators):
        raise ValueError("generators must include an isochronous unit")
    freq = nominal_freq_hz
    iso_capacity = sum(
        float(g.governor.rated_power_kw) for g in generators if g.is_isochronous
    )
    if not math.isfinite(iso_capacity):
        raise ValueError("isochronous capacity exceeds the finite range")
    droop_units = [g for g in generators if not g.is_isochronous]
    droop_at_nominal = sum(power_at_frequency(g.governor, freq) for g in droop_units)
    if droop_units and droop_at_nominal > total_load_kw:
        result = _solve_droop_only(droop_units, total_load_kw, nominal_freq_hz)
        by_id = {o["gen_id"]: o for o in result["gen_outputs"]}
        outputs = [by_id.get(g.gen_id, {"gen_id": g.gen_id, "power_kw": 0.0, "pct_rated": 0.0})
                   for g in generators]
        return {"frequency_hz": result["frequency_hz"], "gen_outputs": outputs,
                "unserved_kw": result["unserved_kw"]}
    if droop_units and total_load_kw - droop_at_nominal > iso_capacity:
        # Isochronous saturation (#7106, F7): at their ratings the isochronous
        # units cannot hold nominal frequency, so it falls and the droop units
        # carry the excess on their droop lines.
        residual = total_load_kw - iso_capacity
        droop_capacity = sum(float(g.governor.rated_power_kw) for g in droop_units)
        if not math.isfinite(droop_capacity):
            raise ValueError("generator capacity exceeds the finite range")
        if residual >= droop_capacity:
            # Every unit at rating: report the highest frequency at which every
            # droop unit is at rating, never above nominal (an isochronous unit
            # above nominal would unload, not stay saturated).
            full = min(_no_load_freq(g.governor) - nominal_freq_hz * float(g.governor.droop_percent) / 100.0
                       for g in droop_units)
            freq = max(0.0, min(nominal_freq_hz, full))
            outputs = [{"gen_id": g.gen_id, "power_kw": float(g.governor.rated_power_kw),
                        "pct_rated": 100.0} for g in generators]
            return {"frequency_hz": freq, "gen_outputs": outputs,
                    "unserved_kw": residual - droop_capacity}
        result = _solve_droop_only(droop_units, residual, nominal_freq_hz)
        by_id = {o["gen_id"]: o for o in result["gen_outputs"]}
        outputs = [by_id[g.gen_id] if not g.is_isochronous else
                   {"gen_id": g.gen_id, "power_kw": float(g.governor.rated_power_kw),
                    "pct_rated": 100.0} for g in generators]
        return {"frequency_hz": result["frequency_hz"], "gen_outputs": outputs,
                "unserved_kw": result["unserved_kw"]}
    remaining = min(total_load_kw - droop_at_nominal, iso_capacity)
    unserved = total_load_kw - droop_at_nominal - remaining

    outputs = []
    for gen in generators:
        if gen.is_isochronous:
            rating = float(gen.governor.rated_power_kw)
            share = remaining * (rating / iso_capacity)
            pct = share / rating * 100.0
            outputs.append(
                {"gen_id": gen.gen_id, "power_kw": share, "pct_rated": pct}
            )
        else:
            p = power_at_frequency(gen.governor, freq)
            pct = p / float(gen.governor.rated_power_kw) * 100.0
            outputs.append(
                {"gen_id": gen.gen_id, "power_kw": p, "pct_rated": pct}
            )

    return {
        "frequency_hz": freq,
        "gen_outputs": outputs,
        "unserved_kw": unserved,
    }


def _solve_droop_only(
    generators: list[Generator],
    total_load_kw: float,
    nominal_freq_hz: float,
) -> dict:
    """Bisect a valid parallel load case with only positive-droop generators.

    The finite load must be non-negative and the positive finite nominal
    frequency common to all units. The imbalance limit is the smaller of
    0.01 kW and 0.1 % of the demand left after units at rating.
    """
    total_load_kw, nominal_freq_hz = _check_load_case(generators, total_load_kw, nominal_freq_hz)
    if any(g.is_isochronous for g in generators):
        raise ValueError("droop-only generators cannot be isochronous")
    ratings = [float(g.governor.rated_power_kw) for g in generators]
    total_capacity = sum(ratings)
    if not math.isfinite(total_capacity):
        raise ValueError("generator capacity exceeds the finite range")
    effective_load = min(total_load_kw, total_capacity)
    unserved = total_load_kw - effective_load

    max_droop_pct = max(float(g.governor.droop_percent) for g in generators)
    f_nl_low = min(_no_load_freq(g.governor) for g in generators)
    f_low = max(0.0, f_nl_low - nominal_freq_hz * max_droop_pct / 100.0 - 0.1)
    f_high = max(_no_load_freq(g.governor) for g in generators)
    # As frequency falls, units can only enter saturation. Equal counts
    # at both bounds therefore identify the same set of units at rating.
    count_low, count_high = len(generators), 0
    for _ in range(200):
        freq = f_high if effective_load == 0 else f_low + (f_high - f_low) / 2.0
        # At a knee between adjacent floats, use the saturated side and
        # its stricter tolerance. An unresolvable imbalance still fails.
        adjacent = math.nextafter(f_low, f_high) == f_high
        if adjacent and effective_load:
            freq = f_low
        powers = [power_at_frequency(g.governor, freq) for g in generators]
        # Compare the adjustable output directly with the residual. Adding a
        # small output to a large rating can round away the entire mismatch.
        saturated = [p for p, rating in zip(powers, ratings) if p == rating]
        residual = effective_load - sum(saturated)
        adjustable = sum(p for p, rating in zip(powers, ratings) if p < rating)
        mismatch = adjustable - residual
        if mismatch == 0:
            break
        if mismatch < 0:
            f_high, count_high = freq, len(saturated)
        else:
            f_low, count_low = freq, len(saturated)
        if count_low == count_high or adjacent:
            tolerance = min(0.01, max(0.0, residual) * 0.001)
            if abs(mismatch) <= tolerance:
                break
        if adjacent:
            raise ValueError("load sharing did not converge within the power tolerance")
    else:
        raise ValueError("load sharing did not converge within the power tolerance")

    outputs = []
    for gen, p in zip(generators, powers):
        pct = p / float(gen.governor.rated_power_kw) * 100.0
        outputs.append(
            {"gen_id": gen.gen_id, "power_kw": p, "pct_rated": pct}
        )

    return {
        "frequency_hz": freq,
        "gen_outputs": outputs,
        "unserved_kw": unserved,
    }


def recommend_droop_settings(
    generators: list[Generator],
    target_splits: list[float],
) -> list[float]:
    """Recommend droop percentages for target load split ratios.

    For generators with equal rated power, droop is inversely
    proportional to the desired load share. The function normalizes
    so that the average droop equals 5%. This assumes a common nominal
    frequency, a common no-load setting and operation below saturation. Settings outside [0.01, 10]%
    cannot preserve both the split and the mean and raise ValueError.

    Parameters
    ----------
    generators : list[Generator]
        Valid, uniquely named droop generators with a common no-load speed.
    target_splits : list[float]
        List or tuple of finite real fractions in (0, 1], one per generator.
        The sum must be within 1e-9 of 1.0.

    Returns
    -------
    list[float]
        Recommended droop_percent for each generator.
    """
    _check_generators(generators)
    if any(g.is_isochronous for g in generators):
        raise ValueError("target_splits require non-isochronous generators")
    if len({_no_load_freq(g.governor) for g in generators}) > 1:
        raise ValueError("target_splits require a common no_load_freq_hz")
    n = len(generators)
    if not isinstance(target_splits, (list, tuple)) or n != len(target_splits):
        raise ValueError("generators and target_splits must be same length")

    # For each gen: P_i = rated_i * delta_f / (f_nom * droop_i/100)
    # At equilibrium all share same delta_f, so:
    # P_i / P_j = (rated_i / droop_i) / (rated_j / droop_j)
    # Target: P_i / P_total = split_i
    # So: rated_i / droop_i = k * split_i  =>  droop_i = rated_i / (k * split_i)
    # We choose k so average droop = 5%.

    try:
        target_splits = [
            in_range("target_splits", split, 0, 1, low_inclusive=False) for split in target_splits
        ]
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if not math.isclose(sum(target_splits), 1.0, rel_tol=0.0, abs_tol=1e-9):
        raise ValueError("target_splits must sum to 1.0")

    # Keep exact ratios through normalization to avoid overflow and rounding
    # a valid endpoint out of range (e.g. equal shares on 1 and 999 kW).
    raw = [
        Fraction(float(g.governor.rated_power_kw)) / Fraction(float(split))
        for g, split in zip(generators, target_splits)
    ]
    k = sum(raw) / (n * 5)
    droops = [float(r / k) for r in raw]
    if any(not 0.01 <= d <= 10.0 for d in droops):
        raise ValueError("target_splits require droop outside [0.01, 10] percent")
    return droops
