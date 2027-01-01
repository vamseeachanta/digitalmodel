"""
OCIMF Database Extraction from Excel File.

Return all workbook observations and export complete wind and current rows.

Excel Structure (ACTUAL):
- Wind CXw: Rows 5-17 (13 angles)
- Wind CYw: Rows 23-35 (13 angles)
- Wind CMw: Rows 42-54 (13 angles, labeled "Cxyw")
- Current CXc: Rows 60-108
- Current CYc: Rows 110-145 (36 angles)
- Current CMc: Rows 149-184 (36 angles, labeled "CxYw")
"""

from io import StringIO
from pathlib import Path

import openpyxl
import pandas as pd

from digitalmodel.common import validate

# Excel file path
# The repository root: these defaults were absolute paths into a
# developer checkout; they resolve the same place from any checkout.
_REPO_ROOT = Path(__file__).resolve().parents[5]
EXCEL_FILE = str(_REPO_ROOT.parent / "_temp" / "marine_analysis_data.xlsm")
OUTPUT_CSV = str(_REPO_ROOT / "data" / "ocimf_database.csv")


def extract_wind_coefficients(ws) -> pd.DataFrame:
    """Read finite headings and wind coefficients at positive displacement ratios."""
    keys = ["vessel_type", "displacement_ratio", "heading"]
    sections = []
    for field, start in (("CXw", 5), ("CYw", 23), ("CMw", 42)):
        observations = []
        # CYw has an extra unidentified column before the ballast columns.
        vessels = ["Loaded Tanker"] * 4
        if field == "CYw":
            vessels.append("Unknown")
        vessels.extend(["Ballasted Tanker"] * 3 + ["LNGC Carrier"] * 3)
        for col in range(2, 12):
            ratio = ws.cell(start - 1, col).value
            if ratio is None:
                continue
            for row in range(start, start + 13):
                heading = ws.cell(row, 1).value
                value = ws.cell(row, col).value
                if heading is None or value is None:
                    continue
                observations.append((vessels[col - 2], validate.positive("displacement ratio", ratio),
                                     validate.finite("heading", heading), validate.finite(field, value)))
        sections.append(pd.DataFrame(observations, columns=[*keys, field]))
    cx, cy, cm = sections
    return cx.merge(cy, on=keys, how="outer").merge(cm, on=keys, how="outer")


def extract_current_coefficients(ws) -> pd.DataFrame:
    """Read finite real headings and coefficients under nonblank vessel names.

    Blank headings and empty coefficient cells supply no observation.
    """
    keys = ["vessel_type", "heading"]
    sections = []
    for field, start, end in (("CXc", 60, 108), ("CYc", 110, 145), ("CMc", 149, 184)):
        observations = []
        for col in range(2, 7):
            vessel = ws.cell(start - 1, col).value
            for row in range(start, end + 1):
                heading = ws.cell(row, 1).value
                value = ws.cell(row, col).value
                if heading is None or value is None:
                    continue
                if not isinstance(vessel, str) or not vessel.strip():
                    raise ValueError(f"Expected a vessel name in {field} column {col}")
                observations.append((vessel.strip(), validate.finite("heading", heading),
                                     validate.finite(field, value)))
        sections.append(pd.DataFrame(observations, columns=[*keys, field]))
    cx, cy, cm = sections
    return cx.merge(cy, on=keys, how="outer").merge(cm, on=keys, how="outer")


def extract_ocimf_database(excel_path: str | Path, output_csv: str | Path) -> pd.DataFrame:
    """Read a local workbook and write complete observations to a local CSV.

    Require finite headings and coefficients and positive displacement ratios.
    Assume a reference displacement of 300,000 tonnes at a ratio of one.
    Join on trimmed vessel name and heading. Return unmatched observations
    alongside the exported rows so callers can inspect gaps in the workbook.
    """
    from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
        OCIMFDatabase,
    )

    destination = Path(output_csv)
    wb = openpyxl.load_workbook(Path(excel_path), data_only=True)
    ws = wb["OCIMF (raw)"]
    wind = extract_wind_coefficients(ws)
    current = extract_current_coefficients(ws)
    observations = wind.merge(current, on=["vessel_type", "heading"], how="outer")
    # Current-only rows have no displacement ratio. Keep them for inspection.
    observations["displacement"] = observations["displacement_ratio"].map(
        lambda ratio: validate.positive("displacement", ratio * 300000), na_action="ignore"
    )
    observations = observations.sort_values(["vessel_type", "displacement", "heading"])

    fields = ["CXw", "CYw", "CMw", "CXc", "CYc", "CMc"]
    complete = observations.dropna(subset=["displacement", *fields])
    if complete.empty:
        missing = [field for field in fields if observations[field].isna().all()]
        if missing:
            raise ValueError(f"No OCIMF observations for {', '.join(missing)}")
        raise ValueError("No OCIMF observations with displacement and all six coefficients")

    # Validate the serialized table with the consumer before touching the destination.
    csv = complete.to_csv(index=False)
    OCIMFDatabase(StringIO(csv))
    destination.parent.mkdir(parents=True, exist_ok=True)
    destination.write_text(csv, encoding="utf-8", newline="")
    print(f"Exported {len(complete)} of {len(observations)} OCIMF rows to {destination}")
    return observations


if __name__ == "__main__":
    # Extract database
    df = extract_ocimf_database(EXCEL_FILE, OUTPUT_CSV)

    print("\n[SUCCESS] Extraction complete!")
    print(f"\nFirst 5 entries:\n{df.head()}")
    print(f"\nLast 5 entries:\n{df.tail()}")
