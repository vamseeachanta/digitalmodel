"""
Batch Converter for OrcaFlex Examples

Converts downloaded .dat and .sim files to YAML.  This used to be an older,
separate copy of the converter that opened ``.sim`` files with ``LoadData``
and wrote mock files when OrcFxAPI was missing (#4962).  It now delegates to
:class:`~digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced.OrcaFlexConverterEnhanced`
so there is one conversion route: ``.sim`` files are loaded as simulations,
inputs that collide on one output are reported as not converted, and a real
conversion without OrcFxAPI raises ``OrcFxAPIUnavailableError``.
"""

import logging
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import (
    OrcaFlexConverterEnhanced,
    OrcFxAPIUnavailableError,
)

logger = logging.getLogger(__name__)

__all__ = ["OrcaFlexBatchConverter", "OrcFxAPIUnavailableError"]


class OrcaFlexBatchConverter:
    """Convert the .dat and .sim files under ``input_dir`` to .yml."""

    def __init__(self,
                 input_dir: Path,
                 output_dir: Path,
                 use_mock: bool = False,
                 validate: bool = True,
                 max_retries: int = 2):
        """
        Args:
            input_dir: Directory containing .dat/.sim files
            output_dir: Directory for converted .yml files
            use_mock: Write labelled mock files instead of converting (tests
                only).  With ``use_mock=False`` a missing OrcFxAPI raises
                ``OrcFxAPIUnavailableError``.
            validate: Validate converted YAML files
            max_retries: Retries after the first attempt (0 = one attempt)
        """
        self.input_dir = Path(input_dir)
        self.output_dir = Path(output_dir)
        self.use_mock = use_mock
        self._converter = OrcaFlexConverterEnhanced(
            input_dir=self.input_dir,
            output_dir=self.output_dir,
            output_format='yml',
            use_mock=use_mock,
            validate=validate,
            max_retries=max_retries,
        )

    @property
    def api_available(self) -> bool:
        """True when OrcFxAPI was imported (read by run_full_conversion.py)."""
        return self._converter.api_available

    @property
    def conversion_stats(self) -> Dict[str, Any]:
        return self._converter.stats

    def find_orcaflex_files(self) -> List[Path]:
        """Find all .dat and .sim files in the input directory."""
        files: List[Path] = []
        for pattern in ('**/*.dat', '**/*.sim'):
            files.extend(self.input_dir.glob(pattern))
        files.sort(key=lambda f: f.stat().st_size)
        self._converter.stats['total_files'] = len(files)
        logger.info(f"Found {len(files)} files to convert")
        return files

    def convert_file(self, input_file: Path) -> Tuple[bool, Optional[Path], Optional[str]]:
        """Convert a single file; returns (success, output_path, error)."""
        return self._converter.convert_file(Path(input_file))

    def convert_batch(self, file_list: Optional[List[Path]] = None) -> Dict[str, Any]:
        """Convert a batch; every input is converted or listed as not converted.

        ``statistics['status']`` is ``'success'`` only when every input was
        converted; ``statistics['not_converted']`` lists the others.
        """
        files = self.find_orcaflex_files() if file_list is None else [Path(f) for f in file_list]
        result = self._converter.convert_batch(file_list=files)
        # Key kept for existing callers (run_full_conversion.py).
        result['statistics']['files_by_type'] = {
            'dat': sum(1 for f in files if f.suffix.lower() == '.dat'),
            'sim': sum(1 for f in files if f.suffix.lower() == '.sim'),
        }
        return result


def main():
    """Run batch conversion of OrcaFlex examples."""
    input_dir = Path("docs/domains/orcaflex/examples/raw")
    output_dir = Path("docs/domains/orcaflex/examples/yaml")

    if not input_dir.exists():
        logger.error(f"Input directory not found: {input_dir}")
        return 1

    converter = OrcaFlexBatchConverter(
        input_dir=input_dir,
        output_dir=output_dir,
        use_mock=False,
        validate=True,
        max_retries=2,
    )

    logger.info("Starting batch conversion...")
    stats = converter.convert_batch()['statistics']

    print("\n" + "=" * 60)
    print("CONVERSION COMPLETE")
    print("=" * 60)
    print(f"Total files: {stats['total_files']}")
    print(f"Successful: {stats['successful']}")
    print(f"Failed: {stats['failed']}")
    print(f"Skipped: {stats['skipped']}")
    print(f"Status: {stats['status']}")
    for name in stats['not_converted']:
        print(f"  not converted: {name}")
    print("=" * 60)
    return 0 if stats['status'] == 'success' else 1


if __name__ == "__main__":
    import sys

    logging.basicConfig(
        level=logging.INFO,
        format='%(asctime)s - %(name)s - %(levelname)s - %(message)s'
    )
    sys.exit(main())
