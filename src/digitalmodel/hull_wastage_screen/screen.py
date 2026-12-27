"""Hull wastage screen with source-tagged limits and opt-in public defaults.

Method: IACS CSR BC&OT, 01 July 2025, Pt 1 Ch 13 Sec 2, renewal criteria.
Percentage alternative: IACS UR Z7 Rev.21 (2014), 1.2.8.
Survey applicability, uncertainty and plan additions are never inferred.
"""
from __future__ import annotations

import math
from decimal import Decimal

from digitalmodel.asset_integrity.assessment.ffs_decision import Verdict, action_for
from digitalmodel.naval_architecture.hull_girder_screening import (
    SectionElement,
    section_properties,
)
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

CSR_SOURCE = (
    "IACS CSR BC&OT, 01 July 2025, Pt 1 Ch 13 Sec 2 [2.1, 2.2]; "
    "https://rulesexplorer-docs.bureauveritas.com/documents/nr606/jan2025/606-NR_2025-01.pdf"
)
Z7_SOURCE = (
    "IACS UR Z7 Rev.21 (2014), 1.2.8; "
    "https://iacs.org.uk/resolutions/unified-requirements/ur-z"
)


def number(data, key, *, positive=False):
    """Return ``data[key]`` as a finite float, >= 0 (or > 0 when ``positive``).

    Accepted domain: a Python or NumPy real scalar (int, float, Decimal,
    Fraction, NumPy integer or float, or a 0-d numeric array), checked with
    digitalmodel.common.validate. Refused with ValueError: a missing key, None,
    booleans and NumPy booleans, text, complex, NaN and infinities, masked
    entries, datetime, timedelta, np.datetime64 and np.timedelta64 (a NumPy
    signed integer that passes numbers.Real).
    """
    value = data.get(key)
    try:
        validate.real(key, value)
    except (TypeError, ValueError) as error:
        raise ValueError(f"{key} must be a finite number") from error
    try:
        return (validate.positive if positive else validate.non_negative)(key, value)
    except ValueError as error:
        raise ValueError(f"{key} must be {'positive' if positive else 'nonnegative'} and finite") from error


def source(data):
    value = data.get("source")
    if not isinstance(value, str) or not value.strip():
        raise ValueError("source must identify the selected limits and edition")
    return value


def fraction(data, key):
    value = number(data, key, positive=True)
    if value > 1:
        raise ValueError(f"{key} must be <= 1")
    return value


def not_evaluated(reason):
    return {"status": "NOT_EVALUATED", "reason": reason}


def csr_deviations(limits, block):
    """Record departures from CSR constants without relabelling selected limits."""
    deviations = []
    selections = [(limits, "reserve_mm", .5, "Ch13 Sec2 Symbols")]
    if block is not None:
        selections += [(block, "modulus_fraction", .9, "Ch13 Sec2 [2.2.2 a]"),
                       (block, "na_corrosion_fraction", .5, "Ch13 Sec2 [2.2.2 b]")]
    for values, key, required, clause in selections:
        if key in values and number(values, key, positive=True) != required:
            deviations.append(f"{key} differs from CSR {clause}; selected-input screen only")
    return deviations


def age_applicability(block):
    """Record the exclusive age threshold; survey applicability needs confirmation."""
    age = number(block, "age_years") if "age_years" in block else None
    status = ("NOT_ESTABLISHED" if age is None else
              "AGE_THRESHOLD_MET" if age > 10 else "NOT_APPLICABLE")
    special = block.get("special_survey")
    if special is not None and type(special) is not bool:
        raise ValueError("special_survey must be boolean")
    return {"status": status, "age_years": age, "special_survey": special,
            "applicable": status == "AGE_THRESHOLD_MET" and special is True,
            "basis": "CSR Ch13 Sec2 [2.2.1] covers special surveys over 10 years of age."}


def thickness_status(lower, renewal, boundary):
    if not within_limit(renewal, lower):
        return "RENEW"
    return "MONITOR" if not within_limit(boundary, lower) else "ACCEPT"


def governing_status(statuses):
    """A known failure survives incomplete coverage. Missing checks block a pass."""
    return next(s for s in ("RENEW", "NOT_EVALUATED", "MONITOR", "ACCEPT") if s in statuses)


def decimal(value):
    """Preserve decimal TM boundaries through additions and deductions."""
    return Decimal(str(value))


def lower_bound_mm(measured, uncertainty):
    for name, value in (("measured", measured), ("uncertainty", uncertainty)):
        if not (math.isfinite(value) and value >= 0):
            raise ValueError(f"{name} must be finite and >= 0 mm, got {value}")
    return max(0., float(decimal(measured) - decimal(uncertainty)))


def local_screen(item, family, limits):
    if family not in ("csr", "percentage"):
        raise ValueError("rule_family must be csr or percentage")
    built = decimal(number(item, "as_built_mm", positive=True))
    measured = number(item, "measured_mm")
    uncertainty = number(item, "uncertainty_mm")
    lower = lower_bound_mm(measured, uncertainty)
    if family == "csr":
        # CSR BC&OT 2025 Pt1 Ch13 Sec2 [2.1.1, 2.1.3].
        renewal = built - decimal(number(item, "corrosion_mm")) - decimal(number(item, "voluntary_mm"))
        boundary = renewal + decimal(number(limits, "reserve_mm", positive=True))
    else:
        renewal = decimal(number(item, "renewal_mm", positive=True))
        # UR Z7 Rev.21 (2014) [1.2.8]: strict excess of selected allowable margin.
        boundary = built - decimal(fraction(limits, "substantial_fraction")) * (built - renewal)
    if renewal <= 0 or renewal > built:
        raise ValueError("renewal thickness must lie in (0, as_built_mm]")
    status = thickness_status(lower, float(renewal), float(boundary))
    return {"id": item["id"], "as_built_mm": float(built), "measured_mm": measured,
            "uncertainty_mm": uncertainty, "lower_bound_mm": lower,
            "allowable_margin_mm": float(built - renewal),
            "renewal_margin_mm": float(decimal(lower) - renewal),
            "renewal_mm": float(renewal), "monitor_boundary_mm": float(boundary),
            "diminution_mm": float(built - decimal(measured)), "status": status}


def _member(element_id, orientation, span, z, thickness):
    """One section member; span and centroid z in m, thickness in mm (> 0)."""
    # SI prefix definition: 1000 mm = 1 m (exact unit conversion).
    t = thickness / 1000.
    if orientation == "horizontal":
        return SectionElement.horizontal(element_id, span, t, z)
    if orientation == "vertical":
        return SectionElement.vertical(element_id, span, t, z)
    raise ValueError("orientation must be horizontal or vertical")


def global_screen(block, items, local, family):
    """CSR Ch13 Sec2 [2.2] hull-girder check of the supplied section.

    Accepted domain: depth_m > 0; modulus_fraction and na_corrosion_fraction
    in (0, 1]; each member's span_m > 0, z_m >= 0 and gross_offered_mm > 0;
    age_years >= 0 when given. Every number goes through ``number``, so
    booleans, NaN, None, masked, time and complex values and text are refused
    (common.validate). Flags (complete_section, special_survey) must be the
    Python booleans; zone, orientation and element_id must be the listed text.
    A member whose lower bound is 0 mm makes the section RENEW: it is
    reported before any section property, because a zero-thickness strake
    has none.
    """
    if block is None:
        return not_evaluated("Complete section geometry and gross offered basis required")
    if family != "csr":
        return not_evaluated("Percentage-family global criteria are not established")
    if block.get("complete_section") is not True:
        return not_evaluated("Contributing section completeness must be confirmed")
    source(block)
    depth = number(block, "depth_m", positive=True)
    modulus_fraction = fraction(block, "modulus_fraction")
    corrosion_fraction = fraction(block, "na_corrosion_fraction")
    age = age_applicability(block)
    gross, measured, consumed, na_current, na_required = [], [], [], 0., 0.
    as_read = []
    zones, seen = set(), set()
    members = block.get("members", [])
    if not isinstance(members, list) or any(not isinstance(m, dict) for m in members):
        raise ValueError("section members must be a list of mappings")
    for member in members:
        key = member.get("element_id")
        if not isinstance(key, str) or key not in items or key in seen:
            raise ValueError("section members require unique known element_id values")
        seen.add(key)
        zone = member.get("zone")
        if not isinstance(zone, str) or zone not in {"deck", "bottom", "neutral_axis", "other"}:
            raise ValueError("unknown section zone")
        zones.add(zone)
        item = items[key]
        span = number(member, "span_m", positive=True)
        z = number(member, "z_m")
        orientation = member.get("orientation")
        supplied_offered = number(member, "gross_offered_mm", positive=True)
        # CSR Pt1 Ch3 Sec2 [1.2.2]; absolute input tolerance is 0.000001 mm.
        offered = float(decimal(number(item, "as_built_mm", positive=True))
                        - decimal(number(item, "voluntary_mm")))
        if offered <= 0 or not math.isclose(supplied_offered, offered, rel_tol=0., abs_tol=1e-6):
            raise ValueError("gross offered thickness must equal as-built minus voluntary addition")
        current = local[key]["lower_bound_mm"]
        g = _member(key, orientation, span, z, offered)
        if z > depth:
            raise ValueError("member centroid exceeds section depth")
        if orientation == "vertical" and (z - span / 2 < 0 or z + span / 2 > depth):
            raise ValueError("vertical member extends beyond section depth")
        # CSR Ch13 Sec2 [1.2.1]: above OR crossed by the 0.9D line.
        top = z + (span / 2 if orientation == "vertical" else offered / 2000.)  # t/2 in m.
        if (zone == "deck") != (top >= .9 * depth):
            raise ValueError("deck zone must match geometry above or crossing the 0.9D line")
        gross.append(g)
        # A lower bound of 0 mm has no section; the section is RENEW below.
        m = _member(key, orientation, span, z, current) if current > 0 else None
        if m is None:
            consumed.append(key)
        else:
            measured.append(m)
            as_read.append(_member(key, orientation, span, z, local[key]["measured_mm"]))
        if zone == "neutral_axis":
            # The zone area resists vertical shear. No projection factor is
            # inferred, so a horizontal plate cannot earn area credit.
            if orientation != "vertical":
                raise ValueError("neutral_axis zone members must be vertical")
            # CSR 2025 Ch13 Sec2 [2.2.2 b]: area at gross - selected fraction * tc.
            reference = float(decimal(offered) - decimal(corrosion_fraction)
                              * decimal(number(item, "corrosion_mm")))
            if reference <= 0:
                raise ValueError("neutral-axis reference thickness must be positive")
            na_current += m.area_m2 if m is not None else 0.
            na_required += _member(key, orientation, span, z, reference).area_m2
    if not {"deck", "bottom", "neutral_axis"} <= zones:
        return not_evaluated("Deck, bottom and neutral-axis zones must all be represented")
    if consumed:
        return {"status": "RENEW", "reason": "Section contains a fully consumed member",
                "consumed_members": consumed, "source": block["source"],
                "age_applicability": age}
    g = section_properties(gross, depth_m=depth)
    m = section_properties(measured, depth_m=depth)
    # CSR 2025 Ch13 Sec2 [2.2.2 a]: the measured-section moduli at both
    # extreme fibres must reach the fraction of gross. ASSUMED screening
    # convention, not established from the cited CSR text: the section at the
    # lower bounds (measured less uncertainty) is also compared and the smaller
    # ratio governs, because thinning can move the neutral axis favourably at
    # either fibre.
    observed = section_properties(as_read, depth_m=depth)
    ratios = {key: min(m[key], observed[key]) / g[key] for key in ("sm_deck_m3", "sm_keel_m3")}
    failed = [name for name, key in (("deck_modulus", "sm_deck_m3"),
                                     ("bottom_modulus", "sm_keel_m3"))
              if not within_limit(modulus_fraction, ratios[key])]
    if not within_limit(na_required, na_current):
        failed.append("neutral_axis_area")
    return {"status": "RENEW" if failed else "ACCEPT", "gross": g,
            "failed_checks": failed, "na_corrosion_fraction": corrosion_fraction,
            "measured": m, "modulus_ratios": ratios,
            **({"as_read": observed} if observed != m else {}),
            "modulus_fraction": modulus_fraction, "na_area_m2": na_current,
            "na_required_m2": na_required, "source": block["source"],
            "age_applicability": age}


def _selected_inputs(data, family):
    """Only an explicit opt-in may complete missing rule inputs."""
    limits = data.get("limits")
    if not isinstance(limits, dict):
        raise ValueError("limits must be a mapping")
    source(limits)
    defaults = limits.get("use_defaults", False)
    if type(defaults) is not bool:
        raise ValueError("use_defaults must be boolean")
    section, pits = data.get("global"), data.get("pitting")
    for name, block in (("global", section), ("pitting", pits)):
        if block is not None and not isinstance(block, dict):
            raise ValueError(f"{name} must be a mapping")
    if defaults:
        if family == "csr":
            limits = {"reserve_mm": .5, **limits}
            if section is not None:
                section = {"modulus_fraction": .9, "na_corrosion_fraction": .5, **section}
        else:
            limits = {"substantial_fraction": .75, **limits}
        if pits is not None:
            from digitalmodel.asset_integrity.assessment.pitting import DEFAULT_PIT_THRESHOLD_FRACTION

            pits = {"pit_threshold_fraction": DEFAULT_PIT_THRESHOLD_FRACTION,
                    "scattered_limit_fraction": .2, **pits}
    limits = dict(limits)
    if family == "csr":
        limits["reserve_mm"] = number(limits, "reserve_mm", positive=True)
    else:
        limits["substantial_fraction"] = fraction(limits, "substantial_fraction")
    return limits, section, pits


def _decision(local, checks):
    """Preserve the shared vocabulary and identify each governing observation."""
    statuses = {f"element:{key}": row["status"] for key, row in local.items()}
    section = checks["global"]
    statuses["global"] = section["status"]
    if "age_applicability" in section and not section["age_applicability"]["applicable"]:
        statuses["survey"] = "NOT_EVALUATED"
    statuses["buckling"] = checks["buckling"]["status"]
    pits = checks["pitting"]
    statuses["pitting"] = pits["status"]
    status = governing_status(statuses.values())
    governing = [key for key, value in statuses.items() if value == status and status != "ACCEPT"]
    if "pitting" in governing and "fields" in pits:
        governing.remove("pitting")
        governing.extend(f"grid:{key}" for key, field in pits["fields"].items()
                          if field["status"] == status)
        if status == "NOT_EVALUATED":
            governing.extend(f"missing grid:{key}" for key in pits["missing_grids"])
    verdict = {"RENEW": Verdict.REPAIR, "NOT_EVALUATED": Verdict.ESCALATE,
               "MONITOR": Verdict.MONITOR, "ACCEPT": Verdict.ACCEPT}[status]
    action = action_for(verdict, "hull_plating")
    return {"status": status, "governing": governing,
            "verdict": f"{action} MONITOR" if status == "MONITOR" else status,
            "decision": {"verdict": verdict.value, "action": action}}


def assess(data):
    """Assess representative measurements with explicit missing-check dispositions.

    Elements must be representative item readings selected by the survey basis;
    this function does not infer representative averages from raw TM reports.
    """
    family = data.get("rule_family")
    if family not in {"csr", "percentage"}:
        raise ValueError("rule_family must be csr or percentage")
    limits, section, pits = _selected_inputs(data, family)
    elements = data.get("elements")
    if not isinstance(elements, list) or not elements:
        raise ValueError("elements must be a nonempty list")
    items, rows = {}, []
    for item in elements:
        if not isinstance(item, dict):
            raise ValueError("each element must be a mapping")
        key = item.get("id")
        if not isinstance(key, str) or not key.strip() or key != key.strip() or key in items:
            raise ValueError("element id values must be nonempty, unique and without "
                             "surrounding whitespace")
        items[key] = item
        rows.append(local_screen(item, family, limits))
    from .buckling import buckling_screen
    from .pitting import pitting_screen

    local = {r["id"]: r for r in rows}
    checks = {
        "global": global_screen(section, items, local, family),
        "buckling": buckling_screen(data.get("buckling"), local),
        "pitting": pitting_screen(pits, local),
    }
    return {**_decision(local, checks), "rule_family": family, "elements": rows, "checks": checks,
            "limits": limits,
            "csr_deviations": csr_deviations(limits, section) if family == "csr" else [],
            "sources": [CSR_SOURCE if family == "csr" else Z7_SOURCE, limits["source"]],
            "limitations": ["Screening only. Class survey acceptance is not established.",
                            "Confirm survey applicability, zone membership and representative readings.",
                            "Strength results cover only the supplied section and load cases."]}
