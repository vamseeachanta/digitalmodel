"""Fatigue margin screen and rainflow Palmgren-Miner damage (issue #8062).

Two read-only screening functions shaped for a Deckhand MCP tool. Inputs and
results are plain JSON values; units are in the names.

* :func:`fatigue_margin_screen` gives the Goodman, Gerber and Soderberg factors
  of safety for one alternating plus mean stress, the Basquin life and the
  margin of safety at a stated number of cycles. Method: Budynas and Nisbett,
  Shigley's Mechanical Engineering Design, 10th ed., Ch. 6 (stress-life
  method): Marin endurance-limit modifying factors, the idealised S-N line
  from f Sut at 1e3 cycles to Se at 1e6 cycles, the fluctuating-stress
  criteria (Soderberg, modified Goodman, Gerber) and the Goodman equivalent
  fully reversed stress. Equation numbers are not cited: they were not
  checked against the text.
* :func:`rainflow_miner_damage` counts a stress history by the rainflow method
  of ASTM E1049-85 (R2017) Sec. 5.4.4, with the shared kernel
  :mod:`digitalmodel.structural.rainflow_cycles`, then sums Palmgren-Miner
  damage on a single-slope S-N line N = (S / a)^(-m).

Relation to the Deckhand ``sn_fatigue_life`` tool
(:func:`digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck`):
that tool takes a stress-range histogram and a DNV-RP-C203 weld class. This
module adds the step before it (counting a time history) and the unwelded,
mean-stress-sensitive case (parent material with Sut and Se). It does not
replace it: for welded joints use the class curve of ``sn_fatigue_life``,
because the mean-stress criteria here do not apply to as-welded details.

Screening results only: they are not a design verification and carry an empty
review block for the checking engineer.
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Iterator, Mapping

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.rainflow_cycles import count_cycles

SCREENING_NOTICE = (
    "Screening result from public textbook methods; not a design verification. "
    "A qualified engineer shall check the inputs and the result before use."
)

METHOD_REFERENCES_MARGIN = (
    "Shigley's Mechanical Engineering Design, 10th ed., Ch. 6: Marin endurance-limit modifying factors",
    "Shigley's Mechanical Engineering Design, 10th ed., Ch. 6: idealised S-N line, f Sut at 1e3 to Se at 1e6 cycles (Basquin form)",
    "Shigley's Mechanical Engineering Design, 10th ed., Ch. 6: fluctuating-stress criteria (Soderberg, modified Goodman, Gerber)",
    "Shigley's Mechanical Engineering Design, 10th ed., Ch. 6: Goodman equivalent fully reversed stress",
)

METHOD_REFERENCES_RAINFLOW = (
    "ASTM E1049-85 (Reapproved 2017), Sec. 5.4.4 rainflow counting",
    "Palmgren-Miner linear damage sum, D = sum(n_i / N_i)",
)

_MARIN_KEYS = ("ka", "kb", "kc", "kd", "ke", "kf")
_CORRECTIONS = ("goodman", "gerber", "none")


_REPEAT_SAMPLE_LIMIT = 3_000_000


def _corrected_range(s: float, sm: float, correction: str, sut: float | None) -> float:
    """Mean-stress corrected stress range. No benefit for a compressive mean."""
    if sut is None or sm <= 0.0:
        return s
    ratio = sm / sut
    denom = 1.0 - ratio if correction == "goodman" else 1.0 - ratio * ratio
    if denom <= 0.0:
        raise ValueError("cycle mean stress reaches Sut: static failure")
    return s / denom


def _damage_of(history: list[float], m: float, a: float, correction: str,
               sut: float | None) -> float:
    """Palmgren-Miner damage of one counting of ``history``."""
    return math.fsum(
        c.count * (_corrected_range(float(c.range_value), float(c.mean_value),
                                    correction, sut) / a) ** m
        for c in count_cycles(history)
    )


def _history_values(stress_history) -> list[float]:
    """Stress samples as a list of floats, checked by validate.finite_values.

    A one-shot iterator (a generator) is read into a list first; a sequence,
    array or Series is passed as it is, so the checks see its dtype and mask.
    """
    values = stress_history
    if isinstance(values, Iterator):
        values = list(values)
    history = validate.finite_values("stress_history", values)
    if history.ndim != 1:
        raise ValueError("stress_history must be a one-dimensional sequence of samples")
    if history.size == 0:
        raise ValueError("stress_history must not be empty")
    return history.tolist()


def _marin_product(factors: Mapping[str, float] | None) -> tuple[float, dict]:
    if factors is None:
        return 1.0, {}
    if not isinstance(factors, Mapping):
        raise ValueError("surface_and_size_factors must be a mapping of Marin factors")
    used = {}
    product = 1.0
    for key, raw in factors.items():
        if key not in _MARIN_KEYS:
            raise ValueError(
                f"surface_and_size_factors: unknown factor {key!r}; use {', '.join(_MARIN_KEYS)}"
            )
        v = validate.in_range(
            f"surface_and_size_factors[{key!r}]", raw, 0.0, 1.0, low_inclusive=False
        )
        used[key] = v
        product *= v
    return product, used


def fatigue_margin_screen(
    stress_amplitude_mpa: float,
    mean_stress_mpa: float,
    ultimate_strength_mpa: float,
    endurance_limit_mpa: float,
    kt: float = 1.0,
    surface_and_size_factors: Mapping[str, float] | None = None,
    cycles: float = 1e6,
    yield_strength_mpa: float | None = None,
    notch_sensitivity: float = 1.0,
    fatigue_strength_fraction: float = 0.9,
) -> dict:
    """Factors of safety, Basquin life and margin for one stress state.

    Parameters
    ----------
    stress_amplitude_mpa, mean_stress_mpa:
        Nominal alternating and mean stress [MPa]. Both are multiplied by
        Kf = 1 + q (Kt - 1).
    ultimate_strength_mpa:
        Ultimate tensile strength Sut [MPa]. The nominal tensile peak
        (mean + amplitude) and the Kf-amplified mean must be below Sut, or the
        screen is refused. The Kt elastic peak is not compared with Sut; it is
        compared with Sy and only warns of local yielding.
    endurance_limit_mpa:
        Uncorrected rotating-beam endurance limit Se' [MPa]. The corrected
        limit is Se = (product of Marin factors) x Se'.
    kt:
        Theoretical stress concentration factor (>= 1).
    surface_and_size_factors:
        Marin factors by name: ka (surface), kb (size), kc (load), kd
        (temperature), ke (reliability), kf (miscellaneous); each in (0, 1].
        Missing factors are taken as 1.
    cycles:
        Required number of cycles for the margin of safety.
    yield_strength_mpa:
        Yield strength Sy [MPa]. Needed for Soderberg and first-cycle yield;
        without it those results are ``None`` and listed as not established.
    notch_sensitivity:
        q in [0, 1]; 1 (the default) takes Kf = Kt.
    fatigue_strength_fraction:
        f, the fraction of Sut reached at 1e3 cycles. Shigley states 0.9 for
        Sut below 70 kpsi (483 MPa); above that, f is read from Shigley's
        f-versus-Sut figure, Ch. 6 (figure number not cited: it depends on the
        edition and was not checked against the 10th ed. text). The caller
        should set f from that figure for stronger steels.

    Accepted input domain (checked with :mod:`digitalmodel.common.validate`):
    each numeric input is a Python or NumPy real scalar (NumPy integers
    included). Booleans, NumPy booleans, masked values, None (except for
    ``yield_strength_mpa``), timedelta, datetime, complex values and text are
    refused with TypeError; NaN and infinities with ValueError.
    stress_amplitude_mpa, ultimate_strength_mpa, endurance_limit_mpa, cycles
    and yield_strength_mpa (or None) are positive; mean_stress_mpa is finite;
    kt is finite and >= 1; notch_sensitivity is in [0, 1];
    fatigue_strength_fraction and each Marin factor are in (0, 1].
    surface_and_size_factors is None or a mapping with keys from ka, kb, kc,
    kd, ke and kf; an absent key is taken as 1.
    """
    sa_nom = validate.positive("stress_amplitude_mpa", stress_amplitude_mpa)
    sm_nom = validate.finite("mean_stress_mpa", mean_stress_mpa)
    sut = validate.positive("ultimate_strength_mpa", ultimate_strength_mpa)
    se_prime = validate.positive("endurance_limit_mpa", endurance_limit_mpa)
    kt_v = validate.finite("kt", kt)
    if kt_v < 1.0:
        raise ValueError("kt must be >= 1")
    q = validate.in_range("notch_sensitivity", notch_sensitivity, 0.0, 1.0)
    n_req = validate.positive("cycles", cycles)
    f = validate.in_range(
        "fatigue_strength_fraction", fatigue_strength_fraction, 0.0, 1.0,
        low_inclusive=False,
    )
    sy = None
    if yield_strength_mpa is not None:
        sy = validate.positive("yield_strength_mpa", yield_strength_mpa)
        if sy > sut:
            raise ValueError("yield_strength_mpa must not exceed ultimate_strength_mpa")
    marin, marin_used = _marin_product(surface_and_size_factors)
    se = marin * se_prime
    if se >= f * sut:
        raise ValueError(
            "corrected endurance limit must be below f x Sut; check endurance_limit_mpa"
        )

    kf = 1.0 + q * (kt_v - 1.0)
    sa = kf * sa_nom
    sm = kf * sm_nom

    warnings: list[str] = []
    not_established: list[str] = []

    if sa == 0.0:
        raise ValueError("stress_amplitude_mpa must be > 0 for a fatigue screen")

    # Ultimate-strength checks use nominal or Kf stresses, never the Kt elastic
    # peak: the nominal tensile peak sigma_m,nom + sigma_a,nom and the
    # Kf-amplified mean Kf sigma_m,nom must each stay below Sut. The elastic
    # peak Kt (sigma_a,nom + |sigma_m,nom|) is compared only with Sy, below, and
    # gives a local-yield warning; it may exceed Sut without refusing the case
    # (25 MPa, 120 MPa, Kt 3: 435 MPa against Sut 430 MPa).
    if sm_nom + sa_nom >= sut:
        raise ValueError("nominal tensile peak reaches Sut: fatigue life is not established")
    if sm >= sut:
        raise ValueError("mean stress (with Kf) reaches Sut: fatigue life is not established")

    if sm <= 0.0:
        # Shigley Ch. 6: for a compressive mean the fatigue factor is Se/sigma_a.
        n_good = n_gerb = se / sa
        n_sod = se / sa if sy is not None else None
        if sm < 0.0:
            warnings.append(
                "compressive mean stress: no mean-stress benefit taken (n = Se / sigma_a)"
            )
    else:
        n_good = 1.0 / (sa / se + sm / sut)
        r = 2.0 * sm * se / (sut * sa)
        # Rationalised positive root of n Sa / Se + (n Sm / Sut)^2 = 1. The algebraically
        # equal form 0.5 (Sut/Sm)^2 (Sa/Se) (-1 + sqrt(1 + r^2)) cancels for a small mean
        # stress: at Sa = 70 MPa and Sm = 1e-6 MPa, 1 + r^2 rounds to 1.0 and the factor
        # came out 0.0 against the correct Se / Sa (#8062). This form approaches the
        # zero-mean value continuously.
        n_gerb = 2.0 * (se / sa) / (1.0 + math.sqrt(1.0 + r * r))
        n_sod = 1.0 / (sa / se + sm / sy) if sy is not None else None

    # The elastic peak carries Kt, not Kf: with q < 1 the fatigue stresses are
    # reduced and a yield check on them understates the peak.
    peak_elastic = kt_v * (sa_nom + abs(sm_nom))
    if sy is None:
        not_established.append(
            "Soderberg factor and first-cycle yield: yield_strength_mpa not given"
        )
        n_yield = None
        n_peak = None
    else:
        sigma_max = sa + abs(sm)
        n_yield = sy / sigma_max
        n_peak = sy / peak_elastic
        # Yield is reached at equality (sigma = Sy, n = 1). The stresses are compared
        # directly: a quotient that rounds to 1.0 would hide a peak just above Sy.
        if sigma_max >= sy:
            verb = "reaches" if sigma_max == sy else "exceeds"
            warnings.append(
                f"first-cycle yield (Langer, on the Kf fatigue stresses): sigma_max {verb} Sy"
            )
        if peak_elastic >= sy:
            verb = "reaches" if peak_elastic == sy else "exceeds"
            warnings.append(
                f"elastic peak stress {peak_elastic:g} MPa (Kt x nominal) {verb} Sy "
                f"{sy:g} MPa: local yielding, so the elastic stress concentration "
                "no longer describes the notch"
            )

    fos = {"goodman": n_good, "gerber": n_gerb, "soderberg": n_sod}
    governing = min((k for k in fos if fos[k] is not None), key=lambda k: fos[k])

    # Basquin line through (1e3, f Sut) and (1e6, Se)
    a = (f * sut) ** 2 / se
    b = -math.log10(f * sut / se) / 3.0
    s_rev = sa / (1.0 - sm / sut) if sm > 0.0 else sa
    infinite = within_limit(s_rev, se)
    if infinite:
        life = None
    else:
        life = (s_rev / a) ** (1.0 / b)
        if life < 1e3:
            warnings.append(
                "Basquin life below 1e3 cycles: low-cycle regime, outside the high-cycle line"
            )

    if n_req <= 1e6:
        if n_req < 1e3:
            warnings.append("cycles below 1e3: S-N line not valid; strength capped at f x Sut")
        sf = a * max(n_req, 1e3) ** b
    else:
        sf = se
        warnings.append(
            "cycles above 1e6: Se taken as the fatigue strength (steels with a knee); "
            "materials without an endurance limit need a test-based S-N curve"
        )
    margin = sf / s_rev - 1.0

    return {
        "inputs": {
            "stress_amplitude_mpa": sa_nom,
            "mean_stress_mpa": sm_nom,
            "ultimate_strength_mpa": sut,
            "yield_strength_mpa": sy,
            "endurance_limit_mpa": se_prime,
            "kt": kt_v,
            "notch_sensitivity": q,
            "surface_and_size_factors": marin_used,
            "cycles": n_req,
            "fatigue_strength_fraction": f,
        },
        "fatigue_stress_concentration_kf": kf,
        "marin_product": marin,
        "corrected_endurance_limit_mpa": se,
        "local_stress_amplitude_mpa": sa,
        "local_mean_stress_mpa": sm,
        "factor_of_safety": fos,
        "governing_criterion": governing,
        "governing_factor_of_safety": fos[governing],
        "first_cycle_yield_factor_of_safety": n_yield,
        "first_cycle_yield_criterion": (
            "Langer line on the Kf-amplified stresses: n = Sy / (sigma_a + |sigma_m|)"
        ),
        "elastic_peak_stress_mpa": peak_elastic,
        "elastic_peak_yield_factor_of_safety": n_peak,
        "elastic_peak_yield_criterion": (
            "n = Sy / (Kt (sigma_a,nom + |sigma_m,nom|)), the elastic peak, "
            "independent of the notch sensitivity"
        ),
        "basquin": {"a_mpa": a, "b": b, "relation": "Sf = a N^b, 1e3 <= N <= 1e6"},
        "equivalent_reversed_stress_mpa": s_rev,
        "infinite_life": infinite,
        "life_cycles": life,
        "fatigue_strength_at_cycles_mpa": sf,
        "margin_of_safety": margin,
        "margin_criterion": "MS = Sf(N) / sigma_rev - 1 (Goodman equivalent reversed stress)",
        "warnings": warnings,
        "not_established": not_established,
        "method_references": list(METHOD_REFERENCES_MARGIN),
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }


def rainflow_miner_damage(
    stress_history: Iterable[float],
    sn_slope_m: float,
    sn_intercept: float,
    mean_stress_correction: str = "goodman",
    ultimate_strength_mpa: float | None = None,
) -> dict:
    """Rainflow-count a stress history and sum Palmgren-Miner damage.

    Parameters
    ----------
    stress_history:
        Stress samples [MPa], in time order. Turning points are extracted
        first; both ends are kept.
    sn_slope_m:
        Inverse slope m of the S-N line (> 0).
    sn_intercept:
        a [MPa]: the stress range at which N = 1 on the line N = (S / a)^(-m).
    mean_stress_correction:
        ``"goodman"`` (default): S_eq = S / (1 - Sm / Sut); ``"gerber"``:
        S_eq = S / (1 - (Sm / Sut)^2); ``"none"``. No benefit is taken for a
        compressive mean. Both corrections need ``ultimate_strength_mpa``.
    ultimate_strength_mpa:
        Sut [MPa]. When supplied, the tensile peak must be below Sut even
        without a mean-stress correction.

    Accepted input domain (checked with :mod:`digitalmodel.common.validate`):
    sn_slope_m, sn_intercept and ultimate_strength_mpa (or None) are positive
    finite Python or NumPy real scalars (``validate.positive``);
    stress_history is a non-empty one-dimensional sequence, array, Series or
    iterator of finite real samples (``validate.finite_values``); negative
    samples are allowed. Booleans, NumPy booleans, masked entries, NaN,
    infinities, None, timedelta, datetime and complex values and text are
    refused for every input (TypeError for a wrongly typed scalar, ValueError
    otherwise). mean_stress_correction is the text "goodman", "gerber" or
    "none".

    Returns the cycles (range, mean, count 0.5 or 1.0), the cycle matrix
    (counts aggregated by range and mean), the damage of one pass of the
    history and equivalent blocks to unit damage (D = 1). ``block_closed`` is
    True or False only when the repeated passes were counted (at most
    1,000,000 samples) and the damage per pass became constant; otherwise it is
    None and block closure is listed as not established. Only whole-pass
    endpoints are evaluated. Fractional equivalent blocks do not locate
    failure within the last pass, so repeats_to_failure is then None.
    """
    m = validate.positive("sn_slope_m", sn_slope_m)
    a = validate.positive("sn_intercept", sn_intercept)
    if not isinstance(mean_stress_correction, str) or mean_stress_correction not in _CORRECTIONS:
        raise ValueError(f"mean_stress_correction must be one of {', '.join(_CORRECTIONS)}")
    sut = None
    if mean_stress_correction != "none" and ultimate_strength_mpa is None:
        raise ValueError(
            f"mean_stress_correction={mean_stress_correction!r} needs ultimate_strength_mpa"
        )
    history = _history_values(stress_history)
    if ultimate_strength_mpa is not None:
        strength = validate.positive("ultimate_strength_mpa", ultimate_strength_mpa)
        if max(history) >= strength:
            raise ValueError("tensile peak reaches Sut: fatigue damage is not established")
        if mean_stress_correction != "none":
            sut = strength
    raw = count_cycles(history)

    warnings: list[str] = []
    cycles = []
    matrix: dict[tuple[float, float], float] = {}
    compressive = False
    for c in raw:
        s, sm = float(c.range_value), float(c.mean_value)
        s_eq = _corrected_range(s, sm, mean_stress_correction, sut)
        if sut is not None and sm < 0.0:
            compressive = True
        d = c.count * (s_eq / a) ** m
        cycles.append({
            "range": s,
            "mean": sm,
            "count": float(c.count),
            "corrected_range": s_eq,
            "damage": d,
        })
        key = (s, sm)
        matrix[key] = matrix.get(key, 0.0) + float(c.count)

    damage = math.fsum(c["damage"] for c in cycles)
    if compressive:
        warnings.append("compressive-mean cycles: no mean-stress benefit taken")
    if not cycles:
        warnings.append("no stress cycles in the history")

    # Whether the block closes is decided by the damage of a repeated pass, not by
    # the presence of a residual half cycle: the kernel leaves residues even for a
    # history that repeats linearly. The steady-state damage of a repeated block is
    # the marginal damage of one more pass, D(n+1) - D(n), constant once the residue
    # pattern repeats; counting three passes establishes it.
    # block_closed is True or False only when the repeated passes were counted and
    # the damage per pass was measured; it is None when closure was not tested
    # (no cycles, the sample cap, or a marginal damage that is not yet constant).
    residual_half_cycles = sum(1 for c in cycles if c["count"] == 0.5)
    per_block = None
    block_closed = None
    if cycles:
        if len(history) * 3 <= _REPEAT_SAMPLE_LIMIT:
            d2 = _damage_of(history * 2, m, a, mean_stress_correction, sut)
            d3 = _damage_of(history * 3, m, a, mean_stress_correction, sut)
            marginal = d3 - d2
            if marginal > 0.0 and math.isclose(marginal, d2 - damage, rel_tol=1e-9):
                per_block = marginal
                block_closed = math.isclose(per_block, damage, rel_tol=1e-9)
                if not block_closed:
                    # Only the one-pass residue and the damage change are measured;
                    # which half cycles pair across the join is not, so it is not stated.
                    warnings.append(
                        "the block does not close on itself: one pass leaves "
                        f"{residual_half_cycles} residual half cycle(s), and the "
                        f"damage of one pass, {damage:g}, differs from the observed "
                        f"damage added by each further pass, {per_block:g}"
                    )
            else:
                warnings.append(
                    "steady-state damage per repeated block not established: the "
                    "marginal damage of a further pass is not yet constant over "
                    "three passes"
                )
        else:
            warnings.append(
                f"history longer than {_REPEAT_SAMPLE_LIMIT // 3} samples: the repeated "
                "block is not counted, so block closure is not tested and no repeat "
                "count is reported"
            )

    not_established: list[str] = []
    if cycles and block_closed is None:
        not_established.append(
            "block closure: the repeated block was not counted to a constant "
            "damage per pass"
        )
    repeats = equivalent = None
    if damage >= 1.0 or math.isclose(damage, 1.0, rel_tol=1e-15):
        warnings.append(
            f"unit damage is reached within the first pass (D = {damage:g}): the "
            "repeated-block relation holds at whole passes only, so no repeat "
            "count is reported"
        )
        not_established.append(
            "repeats to failure: failure falls inside the first pass; count the "
            "history itself to place it"
        )
    elif per_block is not None:
        # D(n) = D(1) + (n - 1) per_block at whole-pass endpoints.
        equivalent = 1.0 + (1.0 - damage) / per_block
        whole = round(equivalent, 0)
        if math.isclose(equivalent, whole, rel_tol=1e-15):
            repeats = whole
        else:
            not_established.append(
                "repeats to failure: the failure point within the final pass "
                "requires counting partial histories"
            )
    elif cycles:
        not_established.append(
            "repeats to failure: the steady-state damage per repeated block is "
            "not established"
        )

    return {
        "inputs": {
            "samples": len(history),
            "sn_slope_m": m,
            "sn_intercept_mpa": a,
            "mean_stress_correction": mean_stress_correction,
            "ultimate_strength_mpa": sut,
        },
        "sn_relation": "N = (S / a)^(-m), S = stress range",
        "cycles": cycles,
        "cycle_matrix": [
            {"range": r, "mean": mn, "count": n} for (r, mn), n in sorted(matrix.items())
        ],
        "total_cycles": sum(c["count"] for c in cycles),
        "damage": damage,
        "block_closed": block_closed,
        "residual_half_cycles": residual_half_cycles,
        "steady_state_damage_per_block": per_block,
        "equivalent_blocks_to_failure": equivalent,
        "repeats_to_failure": repeats,
        "repeats_to_failure_basis": (
            "Whole-pass endpoints only. Equivalent blocks interpolate between "
            "endpoints without locating failure within a pass. "
            "D(n) = (damage per repeated block) n + c, with c set by the first pass; "
            "failure at D = 1. For a block that closes on itself the damage per block "
            "is the one-pass damage; otherwise it is the marginal damage of a further "
            "pass, D(3) - D(2), checked against D(2) - D(1)"
        ),
        "warnings": warnings,
        "not_established": not_established,
        "method_references": list(METHOD_REFERENCES_RAINFLOW),
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }
