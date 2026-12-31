"""
Extract mooring component databases from Excel to CSV format.

This script extracts component property data from the marine analysis Excel workbook:
- Mooring Chain Data sheet → chain_properties.csv
- Mooring Wire Data (2) sheet → wire_properties.csv
- Mooring Line Data sheet → line_properties.csv

Uses pandas with openpyxl to extract calculated formula values.

Usage:
    python scripts/extract_mooring_components.py

Output:
    data/marine_engineering/mooring_components/*.csv
"""

import numbers
from pathlib import Path

import numpy as np
import pandas as pd


def _holds_number(value) -> bool:
    """A real number or numeric text; a boolean, date or time is not a number."""
    if isinstance(value, (bool, np.bool_, np.timedelta64)):
        return False
    if isinstance(value, numbers.Real):
        return not pd.isna(value)
    if isinstance(value, str):
        return pd.notna(pd.to_numeric(value.strip() or None, errors='coerce'))
    return False


def _component_cell(value):
    """Keep Excel flags distinct from 0 and 1 before pandas infers column types."""
    return str(value) if isinstance(value, bool) else value


def _component_rows(df: pd.DataFrame) -> pd.DataFrame:
    """Rows with a number in one of their first 3 cells."""
    keep = df.iloc[:, 0:3].astype(object).apply(lambda col: col.map(_holds_number))
    return df[keep.any(axis=1)].reset_index(drop=True)


def extract_chain_database(excel_path: str, output_csv: str) -> int:
    """
    Extract chain database from Excel "Mooring Chain Data" sheet.

    Data starts at row 24 (header at row 22, units at row 23).

    Parameters
    ----------
    excel_path : str
        Path to Excel workbook
    output_csv : str
        Output CSV file path

    Returns
    -------
    count : int
        Number of components extracted
    """
    print(f"\n[*] Extracting Chain Database...")

    # Read from row 22 (0-indexed = 21) which is the header
    # Skip row 23 which has units
    df = pd.read_excel(
        excel_path,
        sheet_name='Mooring Chain Data',
        header=21,  # Row 22 in Excel (0-indexed)
        engine='openpyxl'
    )

    # Drop the units row (first row after header)
    df = df.iloc[1:].reset_index(drop=True)

    # Remove completely empty rows
    df = df.dropna(how='all')

    # Rename columns to standardized names
    column_mapping = {
        'Chain Brand': 'manufacturer',
        'Chain Type': 'link_type',
        'Diameter': 'diameter_mm',
        'Weight per Unit Length': 'weight_air_kg_m',
        'Minimum Breaking Strength': 'mbl_n',
        'Equivalent Cross-Sectional Area': 'area_m2',
        "Young's Modulus": 'youngs_modulus_pa',
        'E*A Value': 'ea_n'
    }

    df = df.rename(columns=column_mapping)

    # Select only the columns we need
    columns_to_keep = [col for col in column_mapping.values() if col in df.columns]
    df = df[columns_to_keep]

    # Remove rows where key fields are missing
    df = df.dropna(subset=['diameter_mm', 'mbl_n'])

    # Convert MBL from N to kN
    df['mbl_kn'] = df['mbl_n'] / 1000

    # Convert EA from N to kN
    df['ea_kn'] = df['ea_n'] / 1000

    # Save to CSV
    df.to_csv(output_csv, index=False)

    print(f"[OK] Exported {len(df)} chain components to {output_csv}")
    if len(df) > 0:
        print(f"   Manufacturers: {df['manufacturer'].unique() if 'manufacturer' in df.columns else 'N/A'}")
        print(f"   Diameter range: {df['diameter_mm'].min():.0f}-{df['diameter_mm'].max():.0f} mm")
        print(f"   MBL range: {df['mbl_kn'].min():.1f}-{df['mbl_kn'].max():.1f} kN")

    return len(df)


def extract_wire_database(excel_path: str, output_csv: str,
                          strict: bool = False) -> int:
    """
    Extract wire rope database from Excel "Mooring Wire Data (2)" sheet.

    Parameters
    ----------
    excel_path : str
        Path to Excel workbook
    output_csv : str
        Output CSV file path
    strict : bool
        Raise instead of printing [ERROR]/[WARN] and returning 0.

    Returns
    -------
    count : int
        Number of components extracted
    """
    print(f"\n[*] Extracting Wire Rope Database...")

    try:
        # Try to read the sheet - need to find the header row
        df = pd.read_excel(
            excel_path,
            sheet_name='Mooring Wire Data (2)',
            header=None,  # Read without header first
            engine='openpyxl'
        )

        # Find header row by looking for common column names
        header_row = None
        for idx in range(min(30, len(df))):
            row = df.iloc[idx]
            row_str = ' '.join([str(x).lower() for x in row if pd.notna(x)])
            if 'diameter' in row_str or 'breaking' in row_str or 'weight' in row_str:
                header_row = idx
                break

        if header_row is None:
            if strict:
                raise ValueError("could not find header row in wire data sheet")
            print(f"[WARN] Could not find header row in wire data sheet")
            return 0

        # Re-read with correct header
        df = pd.read_excel(
            excel_path,
            sheet_name='Mooring Wire Data (2)',
            header=header_row,
            converters={i: _component_cell for i in range(min(3, len(df.columns)))},
            engine='openpyxl'
        )

        # A component row holds a number in one of its first 3 columns; a
        # units row (in any units), a footnote, a date stamp, a TRUE/FALSE
        # flag or a blank row does not.
        # Unit text elsewhere in a data row ("76 mm") does not drop the row.
        df = _component_rows(df)

        # Save to CSV with all columns
        df.to_csv(output_csv, index=False)

        print(f"[OK] Exported {len(df)} wire rope components to {output_csv}")
        if len(df) > 0:
            print(f"   Columns: {len(df.columns)}")

        return len(df)

    except Exception as e:
        if strict:
            raise
        print(f"[ERROR] Failed to extract wire data: {e}")
        return 0


def extract_line_database(excel_path: str, output_csv: str,
                          strict: bool = False) -> int:
    """
    Extract synthetic line database from Excel "Mooring Line Data" sheet.

    Parameters
    ----------
    excel_path : str
        Path to Excel workbook
    output_csv : str
        Output CSV file path
    strict : bool
        Raise instead of printing [ERROR]/[WARN] and returning 0.

    Returns
    -------
    count : int
        Number of components extracted
    """
    print(f"\n[*] Extracting Synthetic Line Database...")

    try:
        # Try to read the sheet - need to find the header row
        df = pd.read_excel(
            excel_path,
            sheet_name='Mooring Line Data',
            header=None,
            engine='openpyxl'
        )

        # Find header row
        header_row = None
        for idx in range(min(30, len(df))):
            row = df.iloc[idx]
            row_str = ' '.join([str(x).lower() for x in row if pd.notna(x)])
            if 'diameter' in row_str or 'material' in row_str or 'breaking' in row_str:
                header_row = idx
                break

        if header_row is None:
            if strict:
                raise ValueError("could not find header row in line data sheet")
            print(f"[WARN] Could not find header row in line data sheet")
            return 0

        # Re-read with correct header
        df = pd.read_excel(
            excel_path,
            sheet_name='Mooring Line Data',
            header=header_row,
            converters={i: _component_cell for i in range(min(3, len(df.columns)))},
            engine='openpyxl'
        )

        # A component row holds a number in one of its first 3 columns; a
        # units row (in any units), a footnote, a date stamp, a TRUE/FALSE
        # flag or a blank row does not.
        # Unit text elsewhere in a data row ("76 mm") does not drop the row.
        df = _component_rows(df)

        # Save to CSV
        df.to_csv(output_csv, index=False)

        print(f"[OK] Exported {len(df)} synthetic line components to {output_csv}")
        if len(df) > 0:
            print(f"   Columns: {len(df.columns)}")

        return len(df)

    except Exception as e:
        if strict:
            raise
        print(f"[ERROR] Failed to extract line data: {e}")
        return 0


def main(excel_path="_temp/marine_analysis_data.xlsm",
         output_dir="data/marine_engineering/mooring_components"):
    """Extract all mooring component databases from Excel.

    Returns 0 only when every sheet (chain, wire, line) was read and gave at
    least one component; otherwise 1. A failing sheet does not stop the others.
    """

    print("=" * 70)
    print("Mooring Component Database Extraction")
    print("=" * 70)

    # Check Excel file exists
    if excel_path is None or not Path(excel_path).is_file():
        print(f"[ERROR] Excel file not found at {excel_path}")
        return 1

    output_dir = Path(output_dir)

    # Ensure output directory exists
    output_dir.mkdir(parents=True, exist_ok=True)

    print(f"\nSource: {excel_path}")
    print(f"Output: {output_dir}")

    # Extract databases; each sheet must give at least one component.
    extractors = [
        ("Chain components", "chain_properties.csv",
         lambda x, c: extract_chain_database(x, c)),
        ("Wire rope components", "wire_properties.csv",
         lambda x, c: extract_wire_database(x, c, strict=True)),
        ("Synthetic lines", "line_properties.csv",
         lambda x, c: extract_line_database(x, c, strict=True)),
    ]
    counts = {}
    failures = []
    for label, csv_name, extract in extractors:
        try:
            count = extract(excel_path, output_dir / csv_name)
            if (not isinstance(count, numbers.Integral)
                    or isinstance(count, (bool, np.timedelta64))):
                raise ValueError("expected an integer component count")
            count = int(count)
        except Exception as e:
            print(f"[ERROR] {label}: {e}")
            failures.append(f"{label}: {e}")
            count = 0
        else:
            if count < 1:
                failures.append(f"{label}: no rows extracted")
        counts[label] = count
    total_components = sum(counts.values())

    # Summary
    print("\n" + "=" * 70)
    print("Extraction Summary")
    print("=" * 70)
    for label, count in counts.items():
        print(f"{label + ':':<22}{count:>4}")
    print(f"{'-' * 30}")
    print(f"{'Total components:':<22}{total_components:>4}")
    print("=" * 70)

    # Verify files created
    print("\nCreated files:")
    for csv_file in output_dir.glob("*.csv"):
        size_kb = csv_file.stat().st_size / 1024
        print(f"   {csv_file.name:30s} ({size_kb:>6.1f} KB)")

    if failures:
        print("\n[FAILED] Extraction incomplete:")
        for failure in failures:
            print(f"   {failure}")
        return 1
    print("\n[OK] Extraction complete!")
    return 0


if __name__ == "__main__":
    import sys
    sys.exit(main())
