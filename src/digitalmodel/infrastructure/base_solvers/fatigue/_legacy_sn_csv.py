"""Read the archive S-N CSV schema into calculation-facing curve records."""

import logging
import math

import pandas as pd


# DNV-RP-C203 October 2011, section 2.4, Tables 2-1 to 2-3 report log
# intercepts to three decimals (see fatigue/c203_sn_tables.py). The knee
# agreement tolerance is one unit in that final decimal, in log10 cycles.
_LOG_TOLERANCE = 0.001
_BRANCH_FIELDS = {
    "Log a2~", "m2", "Transfer Cycles 1", "Transfer Stress 1 (Mpa)",
    "Log a3~", "m3", "Transfer Cycles 2", "Transfer Stress 2 (Mpa)",
    "Log a4~", "m4", "Transfer Cycles 3",
}


def _has_branch_values(row):
    """Distinguish branch values from archive blank, zero and '-' placeholders."""
    for field in _BRANCH_FIELDS.intersection(row):
        value = row[field]
        if pd.isna(value) or value == "-":
            continue
        try:
            if float(value) == 0:
                continue
        except (ValueError, TypeError):
            pass  # Non-numeric content is populated, so it cannot be ignored.
        return True
    return False


def _positive(row, field):
    try:
        value = float(row.get(field))
    except (ValueError, TypeError):
        value = math.nan
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{field} must be positive and finite")
    return value


def _use_verified_class_c(row):
    from digitalmodel.fatigue import c203_sn_tables as c203

    record = c203.BILINEAR["C"]
    air = row["Environment"] == "In Air"
    log_a1 = record.log_a1_air if air else record.log_a1_cp
    knee = c203.N_KNEE_AIR if air else c203.N_KNEE_SEAWATER_CP
    row.update(
        {
            "# of Slopes": 2,
            "a1": 10**log_a1,
            "Log a1~": log_a1,
            "m1": record.m1,
            "Transfer Cycles 1": knee,
            "Transfer Stress 1 (Mpa)": 10 ** ((log_a1 - math.log10(knee)) / record.m1),
            "Log a2~": 10**record.log_a2,
            "m2": record.m2,
        }
    )


def _cite_verified_2011_curve(row):
    from digitalmodel.fatigue import c203_sn_tables as c203
    from digitalmodel.fatigue.c203_editions import c203_sn_table

    curve = row.get("Curve")
    environment = row.get("Environment")
    if curve not in c203.BILINEAR:
        raise ValueError(f"no verified 2011 C203 basis for class {curve!r}")
    if environment == "Free Corrosion":
        table_key = "free_corrosion"
        log_a1 = c203.FREE_CORROSION[curve].log_a
        matches = row["# of Slopes"] == 1 and row["m1"] == c203.M_FREE_CORROSION
    elif environment in ("In Air", "Seawater CP"):
        record = c203.BILINEAR[curve]
        air = environment == "In Air"
        table_key = "air" if air else "seawater_cp"
        log_a1 = record.log_a1_air if air else record.log_a1_cp
        knee = c203.N_KNEE_AIR if air else c203.N_KNEE_SEAWATER_CP
        matches = (
            row["# of Slopes"] == 2
            and row["m1"] == record.m1
            and row["m2"] == record.m2
            and row["Transfer Cycles 1"] == knee
            and abs(row["Log a2~"] - record.log_a2) <= _LOG_TOLERANCE
        )
    else:
        raise ValueError(f"no verified 2011 C203 basis for environment {environment!r}")
    if not matches or abs(math.log10(row["a1"]) - log_a1) > _LOG_TOLERANCE:
        raise ValueError("S-N coefficients disagree with the 2011 C203 basis")
    row["Reference"] = f"DNV-RP-C203 October 2011, {c203_sn_table(table_key, '2011')}"


def _normalize(row):
    if row.get("Code") != "DnV":
        return _normalize_branches(row)
    if pd.isna(row.get("Curve")) and pd.isna(row.get("Reference")):
        raise ValueError("missing DNV curve class and reference")
    if row.get("Year") not in (2011, "2011"):
        return _normalize_branches(row)
    material = row.get("Material")
    if pd.notna(material) and str(material).strip().casefold() not in ("carbon steel", "steel"):
        raise ValueError(f"material {material!r} is incompatible with 2011 C203 steel curves")
    if row.get("Curve") == "C" and row.get("Environment") in ("In Air", "Seawater CP"):
        _use_verified_class_c(row)
    _normalize_branches(row)
    _cite_verified_2011_curve(row)
    return row


def _normalize_branches(row):
    count = _positive(row, "# of Slopes")
    if count not in (1, 2, 3, 4):
        raise ValueError("# of Slopes must be an integer from 1 to 4")
    count = int(count)
    if count >= 2 and _positive(row, "m2") == 100000:
        if count > 2:
            raise ValueError("encoded m2 is unverified before a later active branch")
        # Archive evidence: docs/domains/legacy/sn_curves/Cal/fatigue_data.csv,
        # the 2011 C2 seawater CP row: m2 is 100000, while the linear second
        # intercept and knee reproduce slope 5 (2011 C203 Table 2-2).
        # Two-slope exports encode this exponent as 10**m2. Both power laws
        # must still pass their own archived knee check below.
        row["m2"] = math.log10(float(row["m2"]))
    row["# of Slopes"] = count
    row["a1"] = _positive(row, "a1")
    if count == 1:
        if _has_branch_values(row):
            raise ValueError("one-slope row contains additional branch fields")
        # A simple power-law CSV may use a signed exponent.
        slope = float(row.get("m1", math.nan))
        if not math.isfinite(slope) or slope == 0:
            raise ValueError("m1 must be finite and nonzero")
        row["m1"] = slope
        if pd.isna(row.get("Log a1~")):
            return row
    else:
        row["m1"] = _positive(row, "m1")
    previous_log_a = math.log10(row["a1"])
    try:
        row["Log a1~"] = float(row.get("Log a1~"))
    except (ValueError, TypeError):
        raise ValueError("Log a1~ must be numeric") from None
    if not math.isclose(
        row["Log a1~"], previous_log_a, rel_tol=0, abs_tol=_LOG_TOLERANCE
    ):
        raise ValueError("Log a1~ disagrees with a1")
    previous_knee = 0
    for branch in range(2, 5):
        log_field = f"Log a{branch}~"
        slope_field = f"m{branch}"
        cycles_field = f"Transfer Cycles {branch - 1}"
        stress_field = (
            "CAFL (Mpa)" if branch == 4 else f"Transfer Stress {branch - 1} (Mpa)"
        )
        if branch > count:
            for field in (log_field, slope_field, cycles_field, stress_field):
                if field in row and field != "CAFL (Mpa)":
                    row[field] = math.nan
            continue

        # Despite their headings the archive stores A2 through A4 in linear units.
        log_a = math.log10(_positive(row, log_field))
        slope = _positive(row, slope_field)
        cycles = _positive(row, cycles_field)
        stress = _positive(row, stress_field)
        if cycles <= previous_knee:
            raise ValueError(f"knee cycles must increase at branch {branch}")
        # Evaluate both power laws at the stated stress in log space.
        log_stress = math.log10(stress)
        log_lives = (
            previous_log_a - row[f"m{branch - 1}"] * log_stress,
            log_a - slope * log_stress,
            math.log10(cycles),
        )
        if max(log_lives) - min(log_lives) > _LOG_TOLERANCE:
            raise ValueError(f"branches {branch - 1} and {branch} fail the stated knee")
        row.update(
            {
                log_field: log_a,
                slope_field: slope,
                cycles_field: cycles,
                stress_field: stress,
            }
        )
        previous_log_a, previous_knee = log_a, cycles
    return row


def load_curve_data(source):
    frame = pd.read_csv(source)
    if "# of Slopes" not in frame.columns:
        if _BRANCH_FIELDS.intersection(frame.columns):
            raise ValueError("Legacy S-N CSV requires # of Slopes")
        return frame  # Other CSV schemas retain their existing representation.

    records = []
    for row in frame.to_dict("records"):
        try:
            records.append(_normalize(row))
        except ValueError as exc:
            logging.getLogger(__name__).warning(
                "Excluded S-N curve %r: %s", row.get("Curve Label"), exc
            )
    if not records:
        return frame.iloc[:0]
    return pd.DataFrame.from_records(records)
