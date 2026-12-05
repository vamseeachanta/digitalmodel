"""Read the archive S-N CSV schema into calculation-facing curve records."""

import logging
import math

import pandas as pd


# One unit in the last decimal of the tables' three-decimal log intercepts.
_LOG_TOLERANCE = 0.001
# CAFL can describe a single curve. The transfer and intercept fields identify
# the archive format even when the slope count has been lost.
_BRANCH_HEADERS = (
    "Log a2~", "Log a3~", "Log a4~",
    "Transfer Cycles 1", "Transfer Cycles 2", "Transfer Cycles 3",
    "Transfer Stress 1 (Mpa)", "Transfer Stress 2 (Mpa)",
)
_ZERO_BRANCH_FIELDS = (
    "m2", "m3", "m4",
    "Transfer Cycles 1", "Transfer Cycles 2", "Transfer Cycles 3",
)
_CSV_HEADERS = (
    *_BRANCH_HEADERS, *_ZERO_BRANCH_FIELDS,
    "# of Slopes", "a1", "m1", "Log a1~", "CAFL (Mpa)", "S0 (Mpa)",
    "Code", "Year", "Curve", "Material", "Curve Label", "Environment", "Reference",
)


def _inactive_branch_value(field, value):
    return pd.isna(value) or (field in _ZERO_BRANCH_FIELDS and value == 0)


def _positive(row, field):
    try:
        value = float(row.get(field))
    except (ValueError, TypeError):
        value = math.nan
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{field} must be positive and finite")
    return value


def _check_table_stresses(row, record, log_a1, knee, allow_absent=False):
    """Check tabulated fatigue limit and the table-derived knee in MPa."""
    # In a mixed CSV an absent value is a blank cell, not a missing column.
    if not allow_absent or pd.notna(row.get("S0 (Mpa)")):
        if _positive(row, "S0 (Mpa)") != record.fatigue_limit_mpa:
            raise ValueError("fatigue limit disagrees with the cited DNV edition")
    if not allow_absent or pd.notna(row.get("Transfer Stress 1 (Mpa)")):
        stress = _positive(row, "Transfer Stress 1 (Mpa)")
        predicted = log_a1 - record.m1 * math.log10(stress)
        if abs(predicted - math.log10(knee)) > _LOG_TOLERANCE:
            raise ValueError("transfer stress disagrees with the cited DNV edition")


def _use_verified_class_c(row):
    from digitalmodel.fatigue import c203_sn_tables as c203

    record = c203.BILINEAR["C"]
    air = row["Environment"] == "In Air"
    log_a1 = record.log_a1_air if air else record.log_a1_cp
    knee = c203.N_KNEE_AIR if air else c203.N_KNEE_SEAWATER_CP
    _check_table_stresses(row, record, log_a1, knee, allow_absent=True)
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
            "Reference": f"DNV-RP-C203 October 2011, Table {'2-1' if air else '2-2'}",
        }
    )


def _repair_dnv_reference(row):
    """Resolve a conflicting API citation only for a matching 2011 steel curve."""
    from digitalmodel.fatigue import c203_sn_tables as c203
    from digitalmodel.fatigue.c203_editions import c203_sn_table

    curve = row.get("Curve")
    env = row.get("Environment")
    if row.get("Material") != "Carbon Steel" or curve not in c203.CLASSES:
        raise ValueError("no verified DNV steel curve for conflicting API reference")
    if env == "Free Corrosion":
        table_env = "free_corrosion"
        log_a1 = c203.FREE_CORROSION[curve].log_a
        matches = row["# of Slopes"] == 1 and row["m1"] == c203.M_FREE_CORROSION
    elif env in ("In Air", "Seawater CP"):
        record = c203.BILINEAR[curve]
        air = env == "In Air"
        table_env = "air" if air else "seawater_cp"
        log_a1 = record.log_a1_air if air else record.log_a1_cp
        knee = c203.N_KNEE_AIR if air else c203.N_KNEE_SEAWATER_CP
        matches = (
            row["# of Slopes"] == 2
            and row["m1"] == record.m1 and row["m2"] == record.m2
            and row["Transfer Cycles 1"] == knee
            and abs(row["Log a2~"] - record.log_a2) <= _LOG_TOLERANCE
        )
        _check_table_stresses(row, record, log_a1, knee)
    else:
        raise ValueError("unknown environment for conflicting API reference")
    if not matches or abs(math.log10(row["a1"]) - log_a1) > _LOG_TOLERANCE:
        raise ValueError("curve disagrees with the cited DNV edition")
    row["Reference"] = f"DNV-RP-C203 October 2011, {c203_sn_table(table_env, '2011')}"


def _normalize(row):
    dnv_2011 = row.get("Code") == "DnV" and row.get("Year") in (2011, "2011")
    # Only a schema carrying both citation fields can show that both are absent.
    if (
        "Curve" in row and "Reference" in row
        and pd.notna(row.get("Code"))
        and pd.notna(row.get("Log a1~"))
        and pd.isna(row.get("Curve"))
        and pd.isna(row.get("Reference"))
    ):
        raise ValueError("archive record has neither a curve class nor a reference")
    if (
        dnv_2011
        and (pd.isna(row.get("Material")) or row["Material"] == "Carbon Steel")
        and row.get("Curve") == "C"
        and row.get("Environment") in ("In Air", "Seawater CP")
    ):
        _use_verified_class_c(row)

    _normalize_coefficients(row)
    if dnv_2011 and "API-RP-2A-LRFD" in str(row.get("Reference")):
        _repair_dnv_reference(row)
    return row


def _normalize_coefficients(row):
    count = _positive(row, "# of Slopes")
    if count not in (1, 2, 3, 4):
        raise ValueError("# of Slopes must be an integer from 1 to 4")
    count = int(count)
    if count >= 2 and _positive(row, "m2") == 100000:
        if count > 2:
            raise ValueError("encoded m2 is unverified before a later active branch")
        # Two-slope exports encode this exponent as 10**m2. Both power
        # laws must still pass the archived knee check below.
        row["m2"] = math.log10(float(row["m2"]))
    row["# of Slopes"] = count
    row["a1"] = _positive(row, "a1")
    if count == 1 and all(
        _inactive_branch_value(field, row.get(field))
        for field in ("Log a1~", "m2", "m3", "m4", *_BRANCH_HEADERS)
    ):
        # A simple power-law CSV may use a signed exponent.
        slope = float(row.get("m1", math.nan))
        if not math.isfinite(slope) or slope == 0:
            raise ValueError("m1 must be finite and nonzero")
        row["m1"] = slope
        return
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
        knee_predictions = (
            math.log10(cycles),
            previous_log_a - row[f"m{branch - 1}"] * log_stress,
            log_a - slope * log_stress,
        )
        if max(knee_predictions) - min(knee_predictions) > _LOG_TOLERANCE:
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


def _read_frame(source):
    """Validate raw headers before pandas can rename duplicate columns."""
    position = source.tell() if hasattr(source, "read") else None
    try:
        headers = pd.read_csv(
            source, header=None, nrows=1, dtype=str, keep_default_na=False
        ).iloc[0].str.strip().tolist()
    finally:
        if position is not None:
            source.seek(position)
    folded = [field.casefold() for field in headers]
    legacy = {field.casefold() for field in ("# of Slopes", *_BRANCH_HEADERS)}
    if legacy.isdisjoint(folded):
        return pd.read_csv(source)  # Other schemas keep their existing headers.
    if len(folded) != len(set(folded)):
        raise ValueError("Duplicate S-N CSV header after trimming and case folding")
    expected = {field.casefold(): field for field in _CSV_HEADERS}
    for field in headers:
        canonical = expected.get(field.casefold())
        if canonical is not None and field != canonical:
            raise ValueError(f"S-N CSV header must use {canonical!r}")
    frame = pd.read_csv(source)
    frame.columns = frame.columns.str.strip()
    return frame


def load_curve_data(source):
    frame = _read_frame(source)
    if "# of Slopes" not in frame.columns:
        if "Log a2~" in frame.columns or any(
            any(not _inactive_branch_value(field, value) for value in frame[field])
            for field in _BRANCH_HEADERS if field in frame
        ):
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
