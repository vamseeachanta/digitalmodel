"""Read the archive S-N CSV schema into calculation-facing curve records."""

import logging
import math

import pandas as pd


# One unit in the last decimal of the tables' three-decimal log intercepts.
_LOG_TOLERANCE = 0.001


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
            "Reference": f"DNV-RP-C203 October 2011, Table {'2-1' if air else '2-2'}",
        }
    )


def _normalize(row):
    if (
        row.get("Code") == "DnV"
        and row.get("Year") in (2011, "2011")
        and row.get("Curve") == "C"
        and row.get("Environment") in ("In Air", "Seawater CP")
    ):
        _use_verified_class_c(row)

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
    if count == 1 and pd.isna(row.get("Log a1~")) and pd.isna(row.get("Log a2~")):
        # A simple power-law CSV may use a signed exponent.
        slope = float(row.get("m1", math.nan))
        if not math.isfinite(slope) or slope == 0:
            raise ValueError("m1 must be finite and nonzero")
        row["m1"] = slope
        return row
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
        for intercept, m in ((previous_log_a, row[f"m{branch - 1}"]), (log_a, slope)):
            if (
                abs(intercept - m * math.log10(stress) - math.log10(cycles))
                > _LOG_TOLERANCE
            ):
                raise ValueError(
                    f"branches {branch - 1} and {branch} fail the stated knee"
                )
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
        if "Log a2~" in frame.columns:
            raise ValueError("Legacy S-N CSV requires # of Slopes")
        return frame  # Other CSV schemas retain their existing representation.

    records = []
    for row in frame.to_dict("records"):
        try:
            records.append(_normalize(row))
        except ValueError as exc:
            logging.getLogger(__name__).warning(
                "Excluded S-N curve %r: %s", row["Curve Label"], exc
            )
    if not records:
        return frame.iloc[:0]
    return pd.DataFrame.from_records(records)
