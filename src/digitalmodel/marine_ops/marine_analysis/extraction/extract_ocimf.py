"""
OCIMF Database Extraction from Excel File.

This script extracts the complete OCIMF coefficient database from the Excel file
and creates a structured CSV database with all wind and current coefficients.

Excel Structure (ACTUAL):
- Wind CXw: Rows 5-17 (13 angles)
- Wind CYw: Rows 23-35 (13 angles)
- Wind CMw: Rows 42-54 (13 angles, labeled "Cxyw")
- Current CXc: Rows 60-108
- Current CYc: Rows 110-145 (36 angles)
- Current CMc: Rows 149-184 (36 angles, labeled "CxYw")
"""

import openpyxl
import pandas as pd
from pathlib import Path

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
    """Read finite headings and current coefficients for each named vessel."""
    keys = ["vessel_type", "heading"]
    sections = []
    for field, start, end in (("CXc", 60, 108), ("CYc", 110, 145), ("CMc", 149, 184)):
        observations = []
        for col in range(2, 7):
            vessel = ws.cell(start - 1, col).value
            if vessel is None:
                continue
            for row in range(start, end + 1):
                heading = ws.cell(row, 1).value
                value = ws.cell(row, col).value
                if heading is None or value is None:
                    continue
                observations.append((str(vessel), validate.finite("heading", heading),
                                     validate.finite(field, value)))
        sections.append(pd.DataFrame(observations, columns=[*keys, field]))
    cx, cy, cm = sections
    return cx.merge(cy, on=keys, how="outer").merge(cm, on=keys, how="outer")


def extract_ocimf_database(excel_path: str, output_csv: str) -> pd.DataFrame:
    """Export a workbook to CSV only when every wind and current section has data."""
    print(f"Loading Excel file: {excel_path}")
    wb = openpyxl.load_workbook(excel_path, data_only=True)
    ws = wb['OCIMF (raw)']

    print(f"Sheet dimensions: {ws.max_row} rows × {ws.max_column} columns")

    # Extract wind coefficients
    print("\nExtracting wind coefficients...")
    df_wind = extract_wind_coefficients(ws)
    print(f"  Wind coefficients: {len(df_wind)} entries")
    print(f"  Unique vessels: {df_wind['vessel_type'].nunique()}")
    print(f"  Displacement ratios: {sorted(df_wind['displacement_ratio'].unique())}")

    # Extract current coefficients
    print("\nExtracting current coefficients...")
    df_current = extract_current_coefficients(ws)
    print(f"  Current coefficients: {len(df_current)} entries")
    print(f"  Unique vessels: {df_current['vessel_type'].nunique()}")

    # Combine wind and current data
    df_merged = df_wind.merge(df_current, on=['vessel_type', 'heading'], how='outer')

    if df_merged.empty:
        raise ValueError("No OCIMF observations in workbook")

    fields = ["CXw", "CYw", "CMw", "CXc", "CYc", "CMc"]
    missing = [field for field in fields if df_merged[field].isna().all()]
    if missing:
        raise ValueError(f"No OCIMF observations for {', '.join(missing)}")

    # Add displacement column (estimate based on displacement ratio)
    # Assume typical VLCC displacement of ~300,000 tonnes for ratio = 1.0
    df_merged['displacement'] = df_merged['displacement_ratio'] * 300000

    # Sort by vessel type, displacement, and heading
    df_merged = df_merged.sort_values(['vessel_type', 'displacement', 'heading'])

    # Save to CSV
    Path(output_csv).parent.mkdir(parents=True, exist_ok=True)
    df_merged.to_csv(output_csv, index=False)

    print(f"\n[SUCCESS] Database saved to: {output_csv}")
    print(f"  Total entries: {len(df_merged)}")
    print(f"  Columns: {list(df_merged.columns)}")

    # Data quality check
    print("\nData Quality Check:")
    for col in fields:
        count, total = df_merged[col].count(), len(df_merged)
        print(f"  {col}: {count}/{total} values ({100 * count / total:.1f}% complete)")

    print("\nCoefficient Statistics:")
    for col in fields:
        values = df_merged[col].dropna()
        print(f"  {col}: min={values.min():.3f}, max={values.max():.3f}, "
              f"mean={values.mean():.3f}, std={values.std():.3f}")

    return df_merged


if __name__ == "__main__":
    # Extract database
    df = extract_ocimf_database(EXCEL_FILE, OUTPUT_CSV)

    print("\n[SUCCESS] Extraction complete!")
    print(f"\nFirst 5 entries:\n{df.head()}")
    print(f"\nLast 5 entries:\n{df.tail()}")
