"""Convert OrcaFlex .sim and .dat files to .yml (ASCII) format."""

import sys
from pathlib import Path

# Import guard: never terminate the host process at import time (matches
# the convention of sibling orcaflex modules, e.g. orcaflex_utilities.py).
# Availability is checked in convert_to_yml()/main() instead.
# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

OrcFxAPI = _orcfxapi_lazy_api() if _orcfxapi_available() else None


def convert_to_yml(input_path: str, *, overwrite: bool = False) -> bool:
    """Convert OrcaFlex file to .yml format.
    
    Args:
        input_path: Path to .sim or .dat file
        overwrite: Explicitly replace an existing export
        
    Returns:
        True if successful, False otherwise
    """
    if OrcFxAPI is None:
        print("ERROR: OrcFxAPI not available. Please install OrcaFlex Python API.")
        return False

    input_file = Path(input_path)

    if not input_file.exists():
        print(f"ERROR: File not found: {input_path}")
        return False
    
    output_file = input_file.with_suffix('.yml')
    if output_file.resolve() == input_file.resolve() or (output_file.exists() and overwrite is not True):
        print(f"Refusing to overwrite {output_file}")
        return False
    
    try:
        print(f"Loading: {input_file.name}")
        model = OrcFxAPI.Model(str(input_file))
        
        print(f"Saving to: {output_file.name}")
        model.SaveData(str(output_file))
        
        print(f"[SUCCESS] Converted: {input_file.name} -> {output_file.name}")
        return True
        
    except Exception as e:
        print(f"[FAILED] Could not convert {input_file.name}: {e}")
        return False


def main():
    """Convert multiple OrcaFlex files to .yml format."""
    if OrcFxAPI is None:
        print("ERROR: OrcFxAPI not available. Please install OrcaFlex Python API.")
        return 1

    if len(sys.argv) < 2:
        print("Usage: python orcaflex_yml_converter.py <file1> [file2] ...")
        sys.exit(1)
    
    files = sys.argv[1:]
    success_count = 0
    fail_count = 0
    
    print(f"Converting {len(files)} file(s) to .yml format...\n")
    
    for file_path in files:
        if convert_to_yml(file_path):
            success_count += 1
        else:
            fail_count += 1
        print()
    
    print(f"Conversion complete: {success_count} succeeded, {fail_count} failed")
    
    return 0 if fail_count == 0 else 1


if __name__ == "__main__":
    sys.exit(main())
