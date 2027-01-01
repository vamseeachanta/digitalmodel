#!/usr/bin/env python3
"""
ABOUTME: Enhanced bidirectional OrcaFlex file converter supporting .dat ⟷ .yml and .sim → .dat/.yml
         with batch processing, comprehensive reporting, and CLI integration.

Enhanced OrcaFlex File Converter
=================================

Bidirectional converter supporting all OrcaFlex file format conversions:
- .dat → .yml (binary to YAML)
- .yml → .dat (YAML to binary)
- .sim → .yml (simulation to YAML)
- .sim → .dat (simulation to binary)

Features:
- Batch processing with parallel execution support
- Comprehensive error handling and retry logic
- Validation and round-trip testing
- Progress tracking with tqdm
- Detailed reporting (Markdown + JSON)
- Mock mode for testing without OrcaFlex license (explicit ``use_mock=True``
  only; a real conversion without OrcFxAPI raises OrcFxAPIUnavailableError)
"""

import argparse
import hashlib
import json
import logging
import math
import os
import sys
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
from datetime import datetime
from pathlib import Path
from typing import Dict, List, Optional, Tuple, Any

import yaml
from tqdm import tqdm

from digitalmodel.common import fast_yaml, validate as _validate

# Configure logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)

# Concrete file formats written for each ``output_format`` value.
_FORMATS_FOR = {'yml': ('yml',), 'dat': ('dat',), 'both': ('yml', 'dat')}


def _digest(path: Path) -> bytes:
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").digest()


# Orcina webhelp, "Text data files" and "What's new in this version"
# (text data files) list the include and parent directives. Names ignore case.
_DEPENDENCY_KEYS = {"includefile", "basefile", "basefilenotracking", "restartingfrom"}


def _model_digest(path: Path) -> Optional[bytes]:
    """Digest of a model and every file it includes, or None if not established.

    Accept a Path to a model. Assume binary .dat and .sim inputs are
    self-contained. Read every referenced file as UTF-8 YAML regardless
    of extension. Require nonblank, single-line string references. Resolve
    paths from the referring file, as Orcina documents for main-file
    includes and as assumed here for nested includes and parent files.
    Unreadable or unparseable dependencies disable reuse.
    """
    if not isinstance(path, Path):
        raise TypeError("path must be a Path")
    if path.suffix.lower() in {".dat", ".sim"}:
        return _digest(path) if path.is_file() else None

    digests = hashlib.sha256()
    pending, seen = [path], set()
    while pending:
        try:
            current = pending.pop().resolve(strict=True)
            if current in seen:
                continue
            if not current.is_file():
                return None
            seen.add(current)
            data = current.read_bytes()
            digests.update(os.fsencode(current) + b"\0" + hashlib.sha256(data).digest())
            # Orcina's "Examples of setting data" allows repeated and nested
            # IncludeFile entries. Constructing a dict loses earlier entries.
            nodes = fast_yaml.compose_all(data.decode("utf-8-sig"))
        except (OSError, ValueError, RuntimeError, yaml.YAMLError):
            return None
        visited = set()
        while nodes:
            node = nodes.pop()
            if not isinstance(node, yaml.CollectionNode) or node in visited:
                continue
            visited.add(node)  # YAML aliases can refer back to a parent.
            if isinstance(node, yaml.SequenceNode):
                nodes.extend(node.value)
                continue
            for key, value in node.value:
                if not isinstance(key, yaml.ScalarNode):
                    return None
                if key.value.casefold() not in _DEPENDENCY_KEYS:
                    nodes.append(value)
                    continue
                if not isinstance(value, yaml.ScalarNode) or value.tag != "tag:yaml.org,2002:str":
                    return None
                name = value.value
                if not name.strip() or any(c in name for c in "\0\r\n"):
                    return None
                pending.append(current.parent / name)
    return digests.digest()


class OrcFxAPIUnavailableError(RuntimeError):
    """A real conversion was requested but OrcFxAPI cannot be imported."""


class OrcaFlexConverterEnhanced:
    """
    Enhanced bidirectional converter for OrcaFlex files.

    Supports all conversion paths:
    - .dat ⟷ .yml (bidirectional)
    - .sim → .dat
    - .sim → .yml
    """

    def __init__(self,
                 input_dir: Optional[Path] = None,
                 output_dir: Optional[Path] = None,
                 output_format: str = 'yml',
                 use_mock: bool = False,
                 validate: bool = True,
                 max_retries: int = 2,
                 parallel: bool = False,
                 max_workers: int = 4,
                 solver_threads: Optional[int] = None):
        """
        Initialize the enhanced converter.

        Args:
            input_dir: Source directory (None for single file mode)
            output_dir: Destination directory (None for same as input)
            output_format: Target format ('yml', 'dat' or 'both')
            use_mock: Write labelled mock output instead of converting. Only
                for tests; with ``use_mock=False`` a missing OrcFxAPI raises
                OrcFxAPIUnavailableError instead of falling back to mock.
            validate: Validate converted files
            max_retries: Retries after the first attempt (0 = one attempt)
            parallel: Enable parallel processing
            max_workers: Maximum parallel workers
            solver_threads: Native threads per model, passed to
                ``Model(threadCount=...)`` and checked against the readback
                before the file is loaded (#2130). A whole positive real
                scalar; booleans, NaN, infinities, masked values, text,
                complex values, datetimes and timedeltas are refused. None
                keeps the OrcFxAPI default, which Orcina documents as the
                number of processing cores; ``max_workers`` does not bound it.
        """
        if solver_threads is not None:
            number = _validate.positive("solver_threads", solver_threads)
            whole = round(number)
            # 0.1 * 3 * 10 counts as 3: a whole value within rel_tol=1e-9.
            if whole < 1 or not math.isclose(number, whole, rel_tol=1e-9,
                                             abs_tol=0.0):
                raise ValueError(
                    f"solver_threads must be a whole number, got {solver_threads!r}"
                )
            solver_threads = int(whole)
        self.solver_threads = solver_threads
        self.input_dir = Path(input_dir) if input_dir else None
        self.output_dir = Path(output_dir) if output_dir else self.input_dir
        self.output_format = output_format.lower()
        self.use_mock = use_mock
        self.validate = validate
        self.max_retries = max_retries
        self.parallel = parallel
        self.max_workers = max_workers

        # Validate output format
        if self.output_format not in ['yml', 'dat', 'both']:
            raise ValueError(f"Invalid output format: {self.output_format}. Must be 'yml', 'dat', or 'both'")
        if not isinstance(max_retries, int) or max_retries < 0:
            raise ValueError(f"max_retries must be an integer >= 0, got {max_retries!r}")

        # Initialize OrcFxAPI
        self.api_available = False

        if not use_mock:
            self._initialize_api()

        # Conversion tracking
        self.stats = self._zero_stats()
        self._verified = {}

        # Create output directory if specified
        if self.output_dir:
            self.output_dir.mkdir(parents=True, exist_ok=True)

    def _zero_stats(self) -> Dict[str, Any]:
        return {
            'total_files': 0,
            'successful': 0,
            'failed': 0,
            'skipped': 0,
            'validation_failed': 0,
            'processing_time': 0,
            'files_by_input_type': {'dat': 0, 'yml': 0, 'sim': 0},
            'files_by_output_type': {'dat': 0, 'yml': 0},
            'errors': [],
            'not_converted': [],
            'status': 'not_run',
            'output_format': self.output_format,
            'parallel': self.parallel
        }

    def _initialize_api(self) -> bool:
        """Initialize and test OrcFxAPI connection."""
        try:
            import OrcFxAPI
            self.api_available = True

            # Test API
            model = OrcFxAPI.Model()
            try:
                version = OrcFxAPI.Version()
                logger.info(f"✓ OrcFxAPI connected (version: {version})")
            except:
                logger.info("✓ OrcFxAPI connected")

            del model
            return True

        except ImportError as e:
            self.api_available = False
            raise OrcFxAPIUnavailableError(
                "OrcFxAPI is not available, so a real OrcaFlex conversion "
                "cannot run. Install a licensed OrcaFlex with its Python API, "
                "or pass use_mock=True (tests only: writes labelled mock "
                f"files, not converted models). Import error: {e}"
            ) from e

    def convert_file(self,
                     input_file: Path,
                     output_file: Optional[Path] = None,
                     output_format: Optional[str] = None) -> Tuple[bool, Optional[Path], Optional[str]]:
        """
        Convert a single OrcaFlex file.

        Args:
            input_file: Nonblank text path or PathLike to a source file.
            output_file: Same path domain for the destination, or None to
                generate the path. A single path cannot be used for both formats.
            output_format: 'yml', 'dat', 'both' or None for the configured format.

        Returns:
            Tuple of (success, output_path, error_message)
        """
        paths = (input_file,) if output_file is None else (input_file, output_file)
        for path in paths:
            name = os.fspath(path)
            if not isinstance(name, str) or not name.strip() or "\0" in name:
                raise ValueError(f"Invalid file path: {path!r}")
        input_path = Path(input_file)

        if not input_path.is_file():
            return False, None, f"File not found: {input_file}"

        # Determine output format
        fmt = self.output_format if output_format is None else output_format
        if not isinstance(fmt, str) or fmt not in _FORMATS_FOR:
            raise ValueError(f"Invalid output format: {fmt}")

        if output_file is not None:
            if len(_FORMATS_FOR[fmt]) > 1:
                raise ValueError(
                    "output_format='both' writes a .yml and a .dat file; "
                    "pass output_file=None (or use output_dir) instead of a "
                    "single explicit output path"
                )
            outputs = [Path(output_file)]
        else:
            outputs = self.planned_outputs(input_path, fmt)

        # Never overwrite the input with its own conversion (e.g. .yml -> .yml
        # in place): that used to be counted as an existing output and
        # reported as converted.
        for out in outputs:
            if out.resolve() == input_path.resolve():
                return self._record_failure(
                    input_path,
                    f"Output {out} would overwrite the input file; "
                    "choose another output_dir or output_format",
                    attempts=0,
                )

        for out in outputs:
            out.parent.mkdir(parents=True, exist_ok=True)

        # A pre-existing file alone cannot establish which input produced it.
        key = (input_path.resolve(), *(out.resolve() for out in outputs))
        try:
            source = _model_digest(input_path)
            existing = any(out.exists() for out in outputs)
            if existing:
                # Diagnose invalid models even when this converter has no record of them.
                if self.validate and not all(self._validate_file(out) for out in outputs):
                    self.stats['validation_failed'] += 1
                    return self._record_failure(input_path, "Invalid cached conversion", attempts=0)
                verified = (source is not None and key in self._verified
                            and all(out.is_file() for out in outputs)
                            and self._verified[key] == (source, *map(_digest, outputs)))
                if not verified:
                    return self._record_failure(
                        input_path, "Cannot verify existing conversion. Choose a new destination.", attempts=0,
                    )
                logger.debug(f"Skipping {input_path.name} - already exists")
                self.stats['skipped'] += 1
                return True, outputs[0], None
        except OSError as error:
            return self._record_failure(input_path, str(error), attempts=0)

        # Track input type
        input_ext = input_path.suffix[1:].lower()
        if input_ext in self.stats['files_by_input_type']:
            self.stats['files_by_input_type'][input_ext] += 1

        # One attempt plus max_retries retries (max_retries=0 is one attempt).
        attempts = self.max_retries + 1
        error_msg = "Conversion failed"
        for attempt in range(attempts):
            try:
                for out in outputs:
                    out_fmt = out.suffix[1:].lower()
                    if self.use_mock:
                        success, path, error = self._mock_convert(input_path, out, out_fmt)
                    else:
                        success, path, error = self._real_convert(input_path, out, out_fmt)
                    if not success:
                        raise Exception(error or "Conversion failed")

                for out in outputs:
                    output_ext = out.suffix[1:].lower()
                    if output_ext in self.stats['files_by_output_type']:
                        self.stats['files_by_output_type'][output_ext] += 1

                    # Validate if requested
                    if self.validate and not self._validate_file(out):
                        self.stats['validation_failed'] += 1
                        return self._record_failure(
                            input_path, f"Validation failed for {out.name}", attempts=attempt + 1,
                        )

                if source is not None:
                    self._verified[key] = (source, *map(_digest, outputs))
                self.stats['successful'] += 1
                return True, outputs[0], None

            except Exception as e:
                error_msg = str(e)
                logger.debug(f"Attempt {attempt + 1} failed for {input_path.name}: {error_msg}")
                if attempt < attempts - 1:
                    time.sleep(2 ** attempt)  # Exponential backoff

        return self._record_failure(input_path, error_msg, attempts=attempts)

    def planned_outputs(self, input_path: Path, fmt: Optional[str] = None) -> List[Path]:
        """Output path(s) that ``convert_file`` writes for ``input_path``."""
        fmt = fmt or self.output_format
        input_path = Path(input_path)
        outputs = []
        for ext in _FORMATS_FOR[fmt]:
            if self.output_dir:
                # Preserve directory structure if input_dir is set
                if self.input_dir:
                    rel_path = input_path.relative_to(self.input_dir)
                    outputs.append(self.output_dir / rel_path.with_suffix(f'.{ext}'))
                else:
                    outputs.append(self.output_dir / input_path.with_suffix(f'.{ext}').name)
            else:
                outputs.append(input_path.with_suffix(f'.{ext}'))
        return outputs

    def _record_failure(self, input_path: Path, error_msg: str,
                        attempts: int) -> Tuple[bool, None, str]:
        self.stats['failed'] += 1
        self.stats['errors'].append({
            'file': str(input_path),
            'error': error_msg,
            'attempts': attempts
        })
        return False, None, error_msg

    def _real_convert(self,
                      input_file: Path,
                      output_file: Path,
                      output_format: str) -> Tuple[bool, Path, Optional[str]]:
        """Perform real conversion using OrcFxAPI."""
        if not self.api_available:
            raise OrcFxAPIUnavailableError(
                "OrcFxAPI is not available; refusing to write mock output "
                f"for a real conversion of {input_file.name}"
            )

        try:
            # Import in the worker so the converter carries no unpicklable module.
            import OrcFxAPI

            requested = self.solver_threads
            model = OrcFxAPI.Model(
                **({} if requested is None else {'threadCount': requested})
            )
            if requested is not None:
                observed = int(model.threadCount)
                if observed != requested:
                    raise RuntimeError(
                        f"OrcaFlex thread count {observed} != {requested}"
                    )

            input_ext = input_file.suffix.lower()
            if input_ext == '.sim':
                model.LoadSimulation(str(input_file))
            else:
                model.LoadData(str(input_file))

            # Save in target format
            model.SaveData(str(output_file))

            # Clean up
            del model

            logger.debug(f"✓ Converted: {input_file.name} → {output_file.name}")
            return True, output_file, None

        except Exception as e:
            logger.error(f"Conversion failed: {input_file.name} - {e}")
            return False, None, str(e)

    def _mock_convert(self,
                      input_file: Path,
                      output_file: Path,
                      output_format: str) -> Tuple[bool, Path, Optional[str]]:
        """Create mock conversion for testing without OrcFxAPI."""
        try:
            if output_format == 'yml':
                # Create mock YAML
                mock_data = {
                    'OrcaFlexModel': {
                        'SourceFile': str(input_file),
                        'ConversionDate': datetime.now().isoformat(),
                        'MockConversion': True,
                        'FileType': input_file.suffix[1:].upper(),
                        'FileSize': input_file.stat().st_size,
                        'Note': 'Mock conversion - OrcFxAPI not available'
                    }
                }

                with open(output_file, 'w') as f:
                    yaml.dump(mock_data, f, default_flow_style=False)

            else:  # dat format
                # Create mock binary (just copy input for demonstration)
                with open(input_file, 'rb') as f_in:
                    with open(output_file, 'wb') as f_out:
                        f_out.write(b'MOCK_DAT_FILE\n')
                        f_out.write(f_in.read()[:1000])  # Copy first 1KB

            logger.debug(f"✓ Mock converted: {input_file.name} → {output_file.name}")
            return True, output_file, None

        except Exception as e:
            logger.error(f"Mock conversion failed: {e}")
            return False, None, str(e)

    def _validate_file(self, file_path: Path) -> bool:
        """Validate converted file."""
        try:
            if file_path.suffix.lower() in ('.yml', '.yaml'):
                # Imported here: examples_integration imports this module.
                from digitalmodel.solvers.orcaflex.examples_integration.analyzer import (
                    validate_model,
                )
                from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load

                data, _ = orcaflex_load(file_path)
                if not isinstance(data, dict):
                    return False
                marker = data.get("OrcaFlexModel")
                if isinstance(marker, dict) and marker.get("MockConversion"):
                    # A mock output is accepted only in mock mode.
                    return self.use_mock
                # The same structural check as YamlConverter.validate_yaml.
                validate_model(data)
                return True

            else:  # .dat file
                if not self.use_mock:
                    with file_path.open("rb") as stream:
                        if stream.read(13) == b"MOCK_DAT_FILE":
                            return False
                # Basic checks for binary files
                return file_path.stat().st_size > 10

        except Exception as e:
            logger.error(f"Validation error: {file_path.name} - {e}")
            return False

    def find_files(self, pattern: str = '*') -> List[Path]:
        """
        Find files to convert in input directory.

        Args:
            pattern: Glob pattern (e.g., '*.dat', '*.yml', '*.sim')

        Returns:
            List of file paths
        """
        if not self.input_dir:
            raise ValueError("input_dir must be set for batch operations")

        files = []

        # If pattern is generic, search for all OrcaFlex files
        if pattern == '*':
            for ext_pattern in ['**/*.dat', '**/*.yml', '**/*.sim']:
                files.extend(self.input_dir.glob(ext_pattern))
        else:
            files.extend(self.input_dir.glob(pattern))

        # Sort by size (smaller first)
        files.sort(key=lambda f: f.stat().st_size)

        self.stats['total_files'] = len(files)

        logger.info(f"Found {len(files)} files to convert")

        return files

    def convert_batch(self,
                      file_list: Optional[List[Path]] = None,
                      pattern: str = '*') -> Dict[str, Any]:
        """
        Convert multiple files with progress tracking.

        Args:
            file_list: Specific files to convert (None to auto-find)
            pattern: Glob pattern if file_list is None

        Returns:
            Statistics and results dictionary
        """
        start_time = time.time()

        # Get files to convert
        if file_list is None:
            files = self.find_files(pattern)
        else:
            files = [Path(f) for f in file_list]
            self.stats['total_files'] = len(files)

        if not files:
            logger.warning("No files found to convert")
            return {'statistics': self.stats, 'results': []}

        logger.info(f"Converting {len(files)} files to .{self.output_format}")

        # Two inputs that map to the same output (Model.dat and Model.sim ->
        # Model.yml) cannot both be converted: the second used to be skipped
        # as "already exists" and reported as converted.  The first claimant
        # keeps the output; the others are reported as not converted.
        files, collided = self._split_output_collisions(files)

        # Convert files
        if self.parallel and len(files) > 1:
            results = self._convert_parallel(files)
        else:
            results = self._convert_sequential(files)
        results.extend(collided)

        # Every input is either converted or listed as not converted, and
        # any input not converted makes the batch status non-success.
        self.stats['not_converted'] = [r['input'] for r in results if not r['success']]
        if not self.stats['not_converted']:
            self.stats['status'] = 'success'
        elif len(self.stats['not_converted']) == len(results):
            self.stats['status'] = 'failed'
        else:
            self.stats['status'] = 'partial'

        # Calculate statistics
        self.stats['processing_time'] = time.time() - start_time

        # Generate reports
        if self.output_dir:
            self._generate_reports(results)

        return {
            'statistics': self.stats,
            'results': results
        }

    def _split_output_collisions(self, files: List[Path]) -> Tuple[List[Path], List[Dict]]:
        """Separate inputs whose planned output is already claimed."""
        claimed: Dict[Path, Path] = {}
        keep: List[Path] = []
        collided: List[Dict] = []
        for f in files:
            outs = [o.resolve() for o in self.planned_outputs(f)]
            owner = next((claimed[o] for o in outs if o in claimed), None)
            if owner is not None:
                msg = (f"Not converted: output {outs[0].name} is also the "
                       f"output of {owner.name}; rename one input or convert "
                       "them into separate output directories")
                self._record_failure(f, msg, attempts=0)
                collided.append({'input': str(f), 'output': None,
                                 'success': False, 'error': msg})
                continue
            for o in outs:
                claimed[o] = f
            keep.append(f)
        return keep, collided

    def _convert_sequential(self, files: List[Path]) -> List[Dict]:
        """Convert files sequentially with progress bar."""
        results = []

        with tqdm(total=len(files), desc="Converting", unit="file") as pbar:
            for file in files:
                success, output_path, error = self.convert_file(file)

                results.append({
                    'input': str(file),
                    'output': str(output_path) if output_path else None,
                    'success': success,
                    'error': error
                })

                pbar.update(1)
                status = "✓" if success else "✗"
                pbar.set_postfix_str(f"{status} {file.name}")

        return results

    def _convert_file_collect_stats(
        self, file: Path
    ) -> Tuple[Tuple[bool, Optional[Path], Optional[str]], Dict[str, Any]]:
        """Worker entry point for parallel conversion.

        Runs in a child process where this instance is a pickled copy, so any
        ``self.stats`` mutations made by ``convert_file`` are confined to the
        child and lost when it exits. Returns both the conversion result and the
        per-file stats accumulated in the child so the parent can aggregate them
        (see #529 — without this the parent's ``self.stats`` stayed at zero in
        the parallel path).
        """
        # The pickled copy carries whatever the parent had already counted
        # (e.g. output collisions recorded before dispatch); start from zero
        # so the returned dict is a true per-file delta.
        self.stats = self._zero_stats()
        result = self.convert_file(file)
        return result, self.stats

    def _merge_worker_stats(self, worker_stats: Dict[str, Any]) -> None:
        """Fold a worker's per-file stats into the parent's ``self.stats``.

        Each worker starts from a zeroed copy of ``self.stats`` (set in
        ``__init__``) and mutates only the keys relevant to its single file, so
        the worker dict is effectively a per-file delta we can sum.
        """
        for key in ('successful', 'failed', 'skipped', 'validation_failed'):
            self.stats[key] += worker_stats.get(key, 0)

        for key in ('files_by_input_type', 'files_by_output_type'):
            for ext, count in worker_stats.get(key, {}).items():
                if ext in self.stats[key]:
                    self.stats[key][ext] += count

        self.stats['errors'].extend(worker_stats.get('errors', []))

    def _convert_parallel(self, files: List[Path]) -> List[Dict]:
        """Convert files in parallel using ProcessPoolExecutor."""
        results = []

        with ProcessPoolExecutor(max_workers=self.max_workers) as executor:
            # Submit all conversion tasks
            future_to_file = {
                executor.submit(self._convert_file_collect_stats, f): f
                for f in files
            }

            # Process results with progress bar
            with tqdm(total=len(files), desc="Converting (parallel)", unit="file") as pbar:
                for future in as_completed(future_to_file):
                    file = future_to_file[future]

                    try:
                        (success, output_path, error), worker_stats = future.result()

                        # Worker mutated its own pickled copy of self.stats; roll
                        # those per-file deltas back into the parent for parity
                        # with the serial path (#529).
                        self._merge_worker_stats(worker_stats)

                        results.append({
                            'input': str(file),
                            'output': str(output_path) if output_path else None,
                            'success': success,
                            'error': error
                        })

                        pbar.update(1)
                        status = "✓" if success else "✗"
                        pbar.set_postfix_str(f"{status} {file.name}")

                    except Exception as e:
                        logger.error(f"Parallel conversion error: {file.name} - {e}")
                        self.stats['failed'] += 1
                        self.stats['errors'].append({
                            'file': str(file),
                            'error': str(e),
                            'attempts': 0
                        })
                        results.append({
                            'input': str(file),
                            'output': None,
                            'success': False,
                            'error': str(e)
                        })
                        pbar.update(1)

        return results

    def _generate_reports(self, results: List[Dict]) -> Tuple[Path, Path]:
        """Generate Markdown and JSON conversion reports."""
        # Markdown report
        md_report = self.output_dir / 'conversion_report.md'

        with open(md_report, 'w', encoding='utf-8') as f:
            f.write("# OrcaFlex File Conversion Report\n\n")
            f.write(f"Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}\n\n")

            # Summary
            f.write("## Summary\n\n")
            f.write(f"- **Total Files**: {self.stats['total_files']}\n")
            f.write(f"- **Successful**: {self.stats['successful']}\n")
            f.write(f"- **Failed**: {self.stats['failed']}\n")
            f.write(f"- **Skipped**: {self.stats['skipped']}\n")
            f.write(f"- **Validation Failed**: {self.stats['validation_failed']}\n")
            f.write(f"- **Status**: {self.stats['status']}\n")
            f.write(f"- **Processing Time**: {self.stats['processing_time']:.2f}s\n")
            f.write(f"- **Output Format**: .{self.stats['output_format']}\n")
            f.write(f"- **Mode**: {'Mock' if self.use_mock else 'Real (OrcFxAPI)'}\n")
            f.write(f"- **Parallel**: {self.stats['parallel']} ({self.max_workers} workers)\n\n")

            # File types
            f.write("## Input File Types\n\n")
            for ext, count in self.stats['files_by_input_type'].items():
                if count > 0:
                    f.write(f"- **.{ext}**: {count}\n")
            f.write("\n")

            # Success rate
            attempted = self.stats['total_files'] - self.stats['skipped']
            if attempted > 0:
                success_rate = (self.stats['successful'] / attempted) * 100
                f.write(f"## Success Rate: {success_rate:.1f}%\n\n")

            # Every input that was not converted
            if self.stats['not_converted']:
                f.write("## Not Converted\n\n")
                for name in self.stats['not_converted']:
                    f.write(f"- `{name}`\n")
                f.write("\n")

            # Errors
            if self.stats['errors']:
                f.write("## Failed Conversions\n\n")
                for error in self.stats['errors']:
                    f.write(f"- `{Path(error['file']).name}`\n")
                    f.write(f"  - Error: {error['error']}\n")
                    f.write(f"  - Attempts: {error['attempts']}\n\n")

            # Sample successful conversions
            successful = [r for r in results if r['success']]
            if successful:
                f.write("## Sample Successful Conversions\n\n")
                for result in successful[:10]:
                    inp = Path(result['input']).name
                    out = Path(result['output']).name
                    f.write(f"- `{inp}` → `{out}`\n")

                if len(successful) > 10:
                    f.write(f"\n... and {len(successful) - 10} more\n")

        # JSON report
        json_report = self.output_dir / 'conversion_report.json'

        with open(json_report, 'w') as f:
            json.dump({
                'statistics': self.stats,
                'results': results,
                'timestamp': datetime.now().isoformat()
            }, f, indent=2)

        logger.info(f"✓ Reports saved: {md_report.name}, {json_report.name}")

        return md_report, json_report


def main():
    """Command-line interface for enhanced OrcaFlex converter."""
    parser = argparse.ArgumentParser(
        description='Enhanced OrcaFlex File Converter',
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
  # Convert single file .dat → .yml
  %(prog)s model.dat

  # Convert single file .yml → .dat
  %(prog)s model.yml --output-format dat

  # Batch convert directory
  %(prog)s --input-dir models/ --output-dir models_yml/

  # Batch convert with pattern
  %(prog)s --input-dir models/ --output-dir output/ --pattern "*.dat"

  # Parallel processing
  %(prog)s --input-dir models/ --parallel --workers 8

  # Mock mode (no OrcaFlex license)
  %(prog)s model.dat --mock
        """
    )

    parser.add_argument('input_file', nargs='?', help='Input file (for single file mode)')
    parser.add_argument('--input-dir', '-i', type=Path, help='Input directory (for batch mode)')
    parser.add_argument('--output-dir', '-o', type=Path, help='Output directory')
    parser.add_argument('--output-format', '-f', choices=['yml', 'dat', 'both'], default='yml',
                        help='Output format (default: yml)')
    parser.add_argument('--pattern', '-p', default='*', help='File pattern for batch mode')
    parser.add_argument('--mock', action='store_true', help='Use mock mode (no OrcFxAPI)')
    parser.add_argument('--no-validate', action='store_true', help='Skip validation')
    parser.add_argument('--max-retries', type=int, default=2,
                        help='Retries after the first attempt (0 = one attempt)')
    parser.add_argument('--parallel', action='store_true', help='Enable parallel processing')
    parser.add_argument('--workers', type=int, default=4, help='Number of parallel workers')
    parser.add_argument('--solver-threads', type=int, default=None,
                        help='Native OrcaFlex threads per model '
                             '(default: OrcFxAPI default, all processing cores)')
    parser.add_argument('--verbose', '-v', action='store_true', help='Verbose output')

    args = parser.parse_args()

    # Configure logging
    if args.verbose:
        logger.setLevel(logging.DEBUG)

    # Single file mode
    if args.input_file:
        converter = OrcaFlexConverterEnhanced(
            output_dir=args.output_dir,
            output_format=args.output_format,
            use_mock=args.mock,
            validate=not args.no_validate,
            max_retries=args.max_retries,
            solver_threads=args.solver_threads
        )

        success, output, error = converter.convert_file(Path(args.input_file))

        if success:
            print(f"✓ Converted: {args.input_file} → {output}")
            return 0
        else:
            print(f"✗ Failed: {error}")
            return 1

    # Batch mode
    elif args.input_dir:
        converter = OrcaFlexConverterEnhanced(
            input_dir=args.input_dir,
            output_dir=args.output_dir or args.input_dir,
            output_format=args.output_format,
            use_mock=args.mock,
            validate=not args.no_validate,
            max_retries=args.max_retries,
            parallel=args.parallel,
            max_workers=args.workers,
            solver_threads=args.solver_threads
        )

        results = converter.convert_batch(pattern=args.pattern)
        stats = results['statistics']

        print("\n" + "="*70)
        print("CONVERSION COMPLETE")
        print("="*70)
        print(f"Total: {stats['total_files']}")
        print(f"Successful: {stats['successful']}")
        print(f"Failed: {stats['failed']}")
        print(f"Skipped: {stats['skipped']}")
        print(f"Time: {stats['processing_time']:.2f}s")
        print("="*70)

        print(f"Status: {stats['status']}")
        for name in stats['not_converted']:
            print(f"  not converted: {name}")
        return 0 if stats['status'] == 'success' else 1

    else:
        parser.print_help()
        return 1


if __name__ == "__main__":
    sys.exit(main())
