"""
Wrapper script to run hydrodynamic coefficient extraction with proper encoding.
"""

import sys

from .extract_hydro import HydrodynamicCoefficientExtractor

if __name__ == '__main__':
    # Only when run as a script: reconfigure (never replace) the streams, so an
    # import of this module cannot close the interpreter's stdout (#5680).
    for _stream in (sys.stdout, sys.stderr):
        if hasattr(_stream, "reconfigure"):
            _stream.reconfigure(encoding="utf-8", errors="replace")

    print("=" * 80)
    print("HYDRODYNAMIC COEFFICIENT EXTRACTION & VISUALIZATION")
    print("=" * 80)

    # Create extractor with sample data
    extractor = HydrodynamicCoefficientExtractor(
        excel_path='sample_data.xlsx',
        output_dir='data/marine_engineering/hydrodynamic'
    )

    # Run complete extraction
    extractor.run_complete_extraction()
