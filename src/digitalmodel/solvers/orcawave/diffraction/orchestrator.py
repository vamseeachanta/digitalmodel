#!/usr/bin/env python3
"""
OrcaWave Generic Diffraction Analysis Orchestrator
Main execution module for automated diffraction analysis workflow
Supports multiple vessel configurations
"""

import os
import sys
import yaml
import json
import shutil
import logging
import argparse
import subprocess
from pathlib import Path
from datetime import datetime
from typing import Dict, List, Optional, Any
import math
import time
from string import Template

from digitalmodel.ansys.runner import license_failure_excerpt
from digitalmodel.common import validate
from digitalmodel.common.yaml_dump import NoAliasDumper

# Add parent directory to path
sys.path.append(str(Path(__file__).parent.parent.parent.parent))

# Setup logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(name)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)

class OrcaWaveOrchestrator:
    """Orchestrates the complete OrcaWave diffraction analysis workflow"""
    
    def __init__(self, config_path: str = None, vessel_name: str = None, dry_run: bool = False):
        """
        Initialize orchestrator
        
        Args:
            config_path: Path to configuration file
            vessel_name: Optional nonblank, single-component vessel identifier
            dry_run: If True, validate but don't execute
        """
        self.module_dir = Path(__file__).parent
        self.config_dir = self.module_dir / "configs"
        self.scripts_dir = self.module_dir / "scripts"
        self.results_dir = self.module_dir / "results"
        
        # Set vessel name
        if vessel_name is not None and (
            not isinstance(vessel_name, str) or not vessel_name.strip()
            or Path(vessel_name).name != vessel_name or vessel_name == ".."
            or "$" in vessel_name or "\\" in vessel_name
        ):
            raise ValueError("Invalid vessel name")
        self.vessel_name = vessel_name or "generic_vessel"
        
        # Load configuration
        if config_path:
            self.config_path = Path(config_path).resolve()
        elif vessel_name:
            # Create vessel-specific config from template
            self.config_path = self._create_vessel_config(vessel_name)
        else:
            self.config_path = self.config_dir / "base_diffraction_config.yml"
        
        self.config = self._load_config()
        vessel = self.config.get("analysis", {}).get("vessel", {})
        configured = vessel.get("name")
        if configured == "${VESSEL_NAME}":
            vessel["name"] = self.vessel_name
        elif "name" in vessel:
            if (not isinstance(configured, str) or not configured.strip()
                    or Path(configured).name != configured or configured == ".."
                    or "$" in configured or "\\" in configured):
                raise ValueError("Invalid configured vessel name")
            if vessel_name is not None and configured != vessel_name:
                raise ValueError("Requested and configured vessel names differ")
            self.vessel_name = configured
        self.dry_run = dry_run
        self.start_time = None
        self.workflow_state = {
            'geometry_validated': False,
            'orcawave_executed': False,
            'results_converted': False,
            'quality_checked': False
        }
        # #7050 (C3): "license", "solver_error" or "invocation" after a
        # failed phase 2; None otherwise.
        self.failure_kind: Optional[str] = None
    
    def _create_vessel_config(self, vessel_name: str) -> Path:
        """Create vessel-specific configuration from template"""
        
        # Check for vessel-specific config
        vessel_config_path = self.config_dir / "vessels" / f"{vessel_name}.yml"
        
        if not vessel_config_path.exists():
            logger.warning(f"Vessel config not found: {vessel_config_path}")
            logger.info("Using base configuration template")
            return self.config_dir / "base_diffraction_config.yml"
        
        # Load vessel-specific settings
        with open(vessel_config_path, 'r') as f:
            vessel_data = yaml.safe_load(f)
        
        # Load base template
        base_config_path = self.config_dir / "base_diffraction_config.yml"
        with open(base_config_path, 'r') as f:
            base_config_text = f.read()
        
        # Substitute vessel-specific values
        template = Template(base_config_text)
        config_text = template.safe_substitute(
            VESSEL_NAME=vessel_data['vessel']['name'],
            GEOMETRY_FILE=vessel_data['geometry']['primary_file'],
            GEOMETRY_PATH=vessel_data['geometry']['path'],
            PROJECT_NAME=vessel_data.get('project', {}).get('name', 'Diffraction Analysis'),
            DATE=datetime.now().strftime('%Y-%m-%d')
        )
        
        # Save generated config
        generated_config_path = self.config_dir / f"{vessel_name}_generated.yml"
        with open(generated_config_path, 'w') as f:
            f.write(config_text)
        
        # Merge with vessel-specific overrides
        generated_config = yaml.safe_load(config_text)
        self._merge_configs(generated_config, vessel_data)
        
        # Save final config
        final_config_path = self.config_dir / f"{vessel_name}_diffraction.yml"
        with open(final_config_path, 'w') as f:
            yaml.dump(generated_config, f, Dumper=NoAliasDumper,
                      default_flow_style=False, sort_keys=False)
        
        logger.info(f"Created vessel configuration: {final_config_path}")
        return final_config_path
    
    def _merge_configs(self, base: Dict, override: Dict):
        """Merge vessel-specific overrides into base config"""
        
        for key, value in override.items():
            if key in base and isinstance(base[key], dict) and isinstance(value, dict):
                self._merge_configs(base[key], value)
            elif key in base:
                base[key] = value
    
    def _load_config(self) -> Dict:
        """Load configuration from YAML file"""
        if not self.config_path.exists():
            raise FileNotFoundError(f"Configuration not found: {self.config_path}")
        
        with open(self.config_path, 'r') as f:
            config = yaml.safe_load(f)
        
        logger.info(f"Loaded configuration: {self.config_path}")
        return config
    
    def run_complete_workflow(self) -> bool:
        """
        Execute the complete diffraction analysis workflow
        
        Returns:
            bool: True if successful, False otherwise
        """
        self.start_time = time.time()
        vessel_info = f" - {self.vessel_name.upper()}" if self.vessel_name else ""
        logger.info("=" * 80)
        logger.info(f"Starting OrcaWave Diffraction Analysis Workflow{vessel_info}")
        logger.info("=" * 80)
        
        try:
            # Phase 1: Setup and Validation
            if not self._phase1_setup_validation():
                return False
            
            # Phase 2: OrcaWave Execution
            if not self._phase2_orcawave_execution():
                return False
            
            # Phase 3: Results Processing
            if not self._phase3_results_processing():
                return False
            
            # Phase 4: Quality Assurance
            if not self._phase4_quality_assurance():
                return False
            
            # Phase 5: Final Packaging
            if not self._phase5_packaging():
                return False
            
            # Generate final report
            self._generate_final_report()
            
            elapsed = time.time() - self.start_time
            logger.info(f"Workflow completed successfully in {elapsed/60:.1f} minutes")
            return True
            
        except Exception as e:
            logger.error(f"Workflow failed: {e}")
            self._save_error_state(str(e))
            return False
    
    def _phase1_setup_validation(self) -> bool:
        """Phase 1: Environment setup and geometry validation"""
        
        logger.info("\n" + "=" * 60)
        logger.info("PHASE 1: Setup and Validation")
        logger.info("=" * 60)
        
        # Check OrcaWave installation
        if not self._check_orcawave_installation():
            logger.error("OrcaWave installation check failed")
            return False
        
        # Validate geometry files
        if not self._validate_geometry_files():
            logger.error("Geometry validation failed")
            return False
        
        # Create output directories
        self._create_output_directories()
        
        self.workflow_state['geometry_validated'] = True
        logger.info("Phase 1 completed successfully")
        return True
    
    def _phase2_orcawave_execution(self) -> bool:
        """Phase 2: Execute OrcaWave analysis"""
        
        logger.info("\n" + "=" * 60)
        logger.info("PHASE 2: OrcaWave Execution")
        logger.info("=" * 60)
        
        self.failure_kind = None
        # S006 (#2738): the flag records a solver run only; a dry run or a
        # failed run leaves it False, also after an earlier successful run.
        self.workflow_state['orcawave_executed'] = False
        if self.dry_run:
            logger.info("DRY RUN: Skipping actual OrcaWave execution")
            return True
        
        # Execute batch script
        batch_script = self.scripts_dir / "run_diffraction_analysis.bat"
        
        if not batch_script.exists():
            logger.error(f"Batch script not found: {batch_script}")
            return False
        
        logger.info(f"Executing: {batch_script}")
        
        try:
            # No shell=True (Bandit B602). On Windows a .bat still runs
            # under cmd.exe, which parses the command line, so a config
            # path must not contain % or &.
            result = subprocess.run(
                [str(batch_script), str(self.config_path)],
                cwd=str(self.scripts_dir),
                capture_output=True,
                text=True,
            )
            
            # #7050: a licence denial is its own failure kind and outranks
            # the exit code, so a denial reported with exit code 0 still
            # fails closed. Output that is not text cannot be scanned and
            # also fails closed.
            licence_error = None
            for where, text in (("stdout", result.stdout), ("stderr", result.stderr)):
                if text is not None and not isinstance(text, str):
                    self.failure_kind = "invocation"
                    logger.error(f"OrcaWave {where} is not text; run not accepted")
                    return False
                excerpt = license_failure_excerpt(text or "")
                if excerpt is not None:
                    licence_error = f"OrcaWave {where} reported a licence failure: {excerpt!r}"
                    break
            if licence_error is not None:
                self.failure_kind = "license"
                logger.error(licence_error)
                return False
            if result.returncode != 0:
                self.failure_kind = "solver_error"
                logger.error(f"OrcaWave execution failed: {result.stderr}")
                return False
            
            logger.info("OrcaWave analysis completed successfully")
            self.workflow_state['orcawave_executed'] = True
            return True
            
        except Exception as e:
            self.failure_kind = "invocation"
            logger.error(f"Failed to execute OrcaWave: {e}")
            return False
    
    def _phase3_results_processing(self) -> bool:
        """Phase 3: Process and convert results"""
        
        logger.info("\n" + "=" * 60)
        logger.info("PHASE 3: Results Processing")
        logger.info("=" * 60)
        
        # Convert to OrcaFlex format
        if not self._convert_to_orcaflex():
            logger.error("OrcaFlex conversion failed")
            return False
        
        # Generate plots and summaries
        if not self._generate_visualizations():
            logger.warning("Visualization generation failed (non-critical)")
        
        self.workflow_state['results_converted'] = True
        logger.info("âœ“ Phase 3 completed successfully")
        return True
    
    def _phase4_quality_assurance(self) -> bool:
        """Phase 4: Quality checks and validation"""
        
        logger.info("\n" + "=" * 60)
        logger.info("PHASE 4: Quality Assurance")
        logger.info("=" * 60)
        
        # G5-STATE (issue 2738): failed checks and exceptions clear stale success.
        self.workflow_state['quality_checked'] = False
        checks_passed = self._run_quality_checks()
        
        if not checks_passed:
            logger.warning("Quality checks failed or NOT_EVALUATED")
            return False
        
        self.workflow_state['quality_checked'] = True
        logger.info("âœ“ Phase 4 completed")
        return True
    
    def _phase5_packaging(self) -> bool:
        """Package converter output for a nonblank, single-component vessel name.

        The main VesselType and optional compact General mapping must both
        identify the configured vessel. Named sources must include this vessel.
        Verify any HDF5 identity and include only its conversion report.
        """
        
        logger.info("\n" + "=" * 60)
        logger.info("PHASE 5: Results Packaging")
        logger.info("=" * 60)
        
        # Setup already scopes results_dir in a full run. Standalone
        # conversion and packaging both use the original results_dir.
        root = self.results_dir
        name = self.config.get("analysis", {}).get("vessel", {}).get("name", self.vessel_name)
        if (not isinstance(name, str) or not name.strip() or name != self.vessel_name
                or Path(name).name != name or name == ".." or "$" in name or "\\" in name):
            logger.error("Invalid or conflicting vessel name")
            return False
        vessel = root / "orcaflex" / f"{name}_vessel_type.yml"
        compact = vessel.with_name("compact_" + vessel.name)
        verified = {}
        for path, section in ((vessel, "VesselType"), (compact, "General")):
            if path == compact and not path.exists():
                continue
            try:
                payload = path.read_bytes()
                document = yaml.safe_load(payload)
            except (OSError, yaml.YAMLError, UnicodeError) as exc:
                logger.error("Cannot read vessel file %s: %s", path, exc)
                return False
            identity = document.get(section) if isinstance(document, dict) else None
            if not isinstance(identity, dict) or identity.get("Name") != name:
                logger.error("Expected vessel %s in %s", name, path)
                return False
            verified[path.name] = payload

        database = root / f"{name}.h5"
        workbook = root / f"{name}_hydrodynamics.xlsx"
        if not workbook.is_file():
            workbook = root / f"{name}.xlsx"
        if not (database.is_file() or workbook.is_file()) and (
                any(root.glob("*.h5")) or any(root.glob("*.xlsx"))):
            logger.error("No source file for vessel %s", name)
            return False
        if database.is_file():
            import h5py

            try:
                with h5py.File(database, "r") as source:
                    identity = source.attrs.get("vessel_name", name)
                    if isinstance(identity, bytes):
                        identity = identity.decode("utf-8")
                    if not isinstance(identity, str) or identity != name:
                        logger.error("Expected vessel %s in %s", name, database)
                        return False
            except (OSError, ValueError) as exc:
                logger.error("Cannot verify vessel in %s: %s", database, exc)
                return False

        package_dir = self.results_dir / f"{self.vessel_name}_package_{datetime.now():%Y%m%d_%H%M%S}"
        package_dir.mkdir(parents=True)
        for filename, payload in verified.items():
            (package_dir / filename).write_bytes(payload)
        report = vessel.parent / f"{name}_conversion_report.txt"
        if report.is_file():
            shutil.copy2(report, package_dir / "conversion_report.txt")
        files = [workbook, database, *(root / "validation").glob("validation_report*.txt")]
        for file in files:
            if file.is_file():
                shutil.copy2(file, package_dir)

        # Create README
        readme_content = self._generate_package_readme()
        (package_dir / "README.md").write_text(readme_content)
        
        logger.info(f"âœ“ Results packaged: {package_dir}")
        return True
    
    def _check_orcawave_installation(self) -> bool:
        """Check if OrcaWave is installed and licensed"""
        
        logger.info("Checking OrcaWave installation...")
        
        # Check for OrcaWave executable
        orcawave_paths = [
            r"C:\Program Files\Orcina\OrcaWave\bin\orcawave.exe",
            r"C:\Program Files (x86)\Orcina\OrcaWave\bin\orcawave.exe"
        ]
        
        orcawave_found = False
        for path in orcawave_paths:
            if Path(path).exists():
                logger.info(f"OrcaWave found: {path}")
                orcawave_found = True
                break
        
        if not orcawave_found:
            logger.warning("OrcaWave executable not found in standard locations")
            logger.info("Please ensure OrcaWave is installed and update path in batch script")
        
        return True  # Continue even if not found (user may have custom installation)
    
    def _validate_geometry_files(self) -> bool:
        """Validate geometry files using validation script"""
        
        logger.info("Validating geometry files...")
        
        validation_script = self.scripts_dir / "validate_geometry.py"
        
        if not validation_script.exists():
            logger.error(f"Validation script not found: {validation_script}")
            return False
        
        # Get geometry path from config
        geometry_path = self.config.get('analysis', {}).get('vessel', {}).get('geometry_path', '')
        
        # G0-GEOMETRY (issue 2738, S011/S012): the setting must be non-blank
        # text naming an existing directory; anything else fails validation.
        if not isinstance(geometry_path, str) or not geometry_path.strip():
            logger.error(
                "Geometry path not specified as text in configuration: "
                f"{geometry_path!r}")
            return False
        if "${" in geometry_path:
            logger.error(f"Geometry path placeholder not substituted: {geometry_path}")
            return False

        # Resolve path relative to repo root if not absolute
        geometry_path = Path(geometry_path)
        if not geometry_path.is_absolute():
            repo_root = self._find_repo_root()
            geometry_path = repo_root / geometry_path

        if not geometry_path.is_dir():
            logger.error(f"Geometry directory does not exist: {geometry_path}")
            return False
        
        try:
            # Run validation script with geometry path and vessel name
            result = subprocess.run(
                [
                    sys.executable,
                    str(validation_script),
                    "--path",
                    str(geometry_path),
                    "--vessel",
                    self.vessel_name,
                    "--no-parallel",
                ],
                capture_output=True,
                text=True,
            )
            
            if result.returncode != 0:
                logger.error(f"Geometry validation failed: {result.stderr}")
                return False
            
            logger.info("Geometry validation completed")
            
            # Parse validation results if available
            validation_results = self.results_dir / "validation" / "validation_results*.json"
            latest_result = sorted(validation_results.parent.glob(validation_results.name))
            
            if latest_result:
                with open(latest_result[-1], 'r') as f:
                    results = json.load(f)
                    for filename, stats in results.items():
                        logger.info(f"  {filename}: Quality score {stats['quality_score']:.1f}/10")
            
            return True
            
        except Exception as e:
            logger.error(f"Validation failed: {e}")
            return False
    
    def _create_output_directories(self):
        """Create necessary output directories"""
        
        # Vessel-specific results directory
        vessel_results_dir = self.results_dir / self.vessel_name
        
        directories = [
            vessel_results_dir,
            vessel_results_dir / "csv_outputs",
            vessel_results_dir / "orcaflex",
            vessel_results_dir / "validation",
            vessel_results_dir / "logs",
            vessel_results_dir / "cache"
        ]
        
        for directory in directories:
            directory.mkdir(parents=True, exist_ok=True)
        
        # Update results directory for this run
        self.results_dir = vessel_results_dir
        
        logger.info(f"Created output directories for {self.vessel_name}")
    
    def _convert_to_orcaflex(self) -> bool:
        """Convert results to OrcaFlex format"""
        
        logger.info("Converting results to OrcaFlex format...")
        
        conversion_script = self.scripts_dir / "convert_to_orcaflex.py"
        
        if not conversion_script.exists():
            logger.error(f"Conversion script not found: {conversion_script}")
            return False
        
        vessel_name = self.config.get('analysis', {}).get('vessel', {}).get('name', self.vessel_name)
        
        try:
            # Run conversion script
            result = subprocess.run(
                [
                    sys.executable, 
                    str(conversion_script),
                    "--input", str(self.results_dir),
                    "--output", str(self.results_dir / "orcaflex"),
                    "--vessel-name", vessel_name
                ],
                capture_output=True,
                text=True
            )
            
            if result.returncode != 0:
                logger.error(f"Conversion failed: {result.stderr}")
                return False
            
            logger.info("âœ“ OrcaFlex conversion completed")
            return True
            
        except Exception as e:
            logger.error(f"Conversion failed: {e}")
            return False
    
    def _generate_visualizations(self) -> bool:
        """Report the unimplemented visualization stage without claiming output."""
        logger.warning("NOT_EVALUATED: visualization generation is not implemented")
        return False

    def _find_repo_root(self) -> Path:
        """Find repository root by locating pyproject.toml or .git."""
        for parent in [self.module_dir] + list(self.module_dir.parents):
            if (parent / "pyproject.toml").exists() or (parent / ".git").exists():
                return parent
        return self.module_dir.parent
    
    def _run_quality_checks(self) -> bool:
        """Run quality checks on results"""
        
        logger.info("Running quality checks...")
        
        checks = {
            'Reciprocity': self._check_reciprocity(),
            'Energy Conservation': self._check_energy_conservation(),
            'Asymptotic Behavior': self._check_asymptotes(),
            'Data Completeness': self._check_data_completeness()
        }
        
        all_passed = True
        for check_name, passed in checks.items():
            status = "âœ“" if passed else "âœ—"
            logger.info(f"  {status} {check_name}")
            if not passed:
                all_passed = False
        
        return all_passed
    
    def _check_reciprocity(self) -> bool:
        """Check radiation-diffraction reciprocity relations"""
        logger.warning("NOT_EVALUATED: reciprocity validation is not implemented")
        return False
    
    def _check_energy_conservation(self) -> bool:
        """Check energy conservation in results"""
        logger.warning("NOT_EVALUATED: energy validation is not implemented")
        return False
    
    def _check_asymptotes(self) -> bool:
        """Check high/low frequency asymptotic behavior"""
        logger.warning("NOT_EVALUATED: asymptote validation is not implemented")
        return False
    
    def _check_data_completeness(self) -> bool:
        """Check if all expected data is present"""
        
        vessel_name = self.config.get('analysis', {}).get('vessel', {}).get('name', self.vessel_name)
        
        expected_files = [
            self.results_dir / f"{vessel_name}_hydrodynamics.xlsx",
            self.results_dir / "orcaflex" / f"{vessel_name}_vessel_type.yml"
        ]
        
        for file in expected_files:
            if not file.exists():
                logger.warning(f"Missing expected file: {file}")
                return False
        
        return True
    
    def _report_duration(self) -> str:
        """Elapsed workflow time as report text.

        Accepted domain: ``start_time`` is a finite real scalar (seconds since
        the epoch, as ``time.time()`` gives). Anything else, including None,
        NaN, booleans, text and datetime, reads "not recorded", never zero.
        """
        try:
            start = validate.finite("start_time", self.start_time)
        except (TypeError, ValueError):
            return "not recorded"
        return f"{(time.time() - start)/60:.1f} minutes"

    def _configured_heading_count(self) -> int:
        """Number of wave headings in the configured ``wave_directions`` grid.

        Accepted domain: a mapping with finite real ``start`` and ``end``
        (end >= start) and a positive ``increment`` that divides the span into
        a whole number of steps (within rel_tol 1e-9, so 0 to 1.5 by 0.1 is
        15 steps). Both ends are headings, so the count is steps + 1.
        Raises TypeError or ValueError for any other input.
        """
        grid = self.config.get('wave_directions')
        if not isinstance(grid, dict):
            raise TypeError(f"wave_directions must be a mapping, got {grid!r}")
        start = validate.finite("wave_directions start", grid.get('start'))
        end = validate.finite("wave_directions end", grid.get('end'))
        increment = validate.positive("wave_directions increment", grid.get('increment'))
        span = validate.non_negative("wave_directions end - start", end - start)
        steps = validate.finite("wave_directions steps", span / increment)
        whole = round(steps)
        if not (steps == whole or math.isclose(steps, whole, rel_tol=1e-9)):
            raise ValueError(
                f"wave_directions increment {increment} does not divide {start} to {end}")
        return whole + 1

    def _report_heading_count(self) -> str:
        """Configured heading count as report text, or "not established"."""
        try:
            return f"{self._configured_heading_count()} points"
        except (TypeError, ValueError) as exc:
            logger.warning(f"Heading count not established: {exc}")
            return "not established (no usable wave_directions grid)"

    def _generate_final_report(self):
        """Generate comprehensive final report"""
        
        report_file = self.results_dir / f"final_report_{datetime.now():%Y%m%d_%H%M%S}.txt"
        
        vessel_info = f" - {self.vessel_name.upper()}" if self.vessel_name else ""
        
        report = []
        report.append("=" * 80)
        report.append(f"ORCAWAVE DIFFRACTION ANALYSIS - FINAL REPORT{vessel_info}")
        report.append("=" * 80)
        report.append(f"Date: {datetime.now():%Y-%m-%d %H:%M:%S}")
        report.append(f"Duration: {self._report_duration()}")
        report.append("")
        report.append("Workflow Status:")
        for phase, completed in self.workflow_state.items():
            status = "âœ“ Completed" if completed else "âœ— Incomplete"
            report.append(f"  {phase}: {status}")
        report.append("")
        report.append("Configuration:")
        report.append(f"  Vessel: {self.config.get('analysis', {}).get('vessel', {}).get('name', 'Unknown')}")
        report.append(f"  Frequencies: {self.config.get('frequency_range', {}).get('steps', 'Unknown')} points")
        report.append(f"  Directions: {self._report_heading_count()}")
        report.append("")
        report.append("Output Files Generated:")
        for file in sorted(self.results_dir.glob("*")):
            if file.is_file():
                report.append(f"  - {file.name}")
        report.append("")
        report.append("=" * 80)
        report.append("Analysis completed successfully")
        report.append("=" * 80)
        
        report_text = "\n".join(report)
        report_file.write_text(report_text)
        
        logger.info(f"Final report saved: {report_file}")
        print("\n" + report_text)
    
    def _generate_package_readme(self) -> str:
        """Generate README for deliverable package"""
        
        vessel_name = self.config.get('analysis', {}).get('vessel', {}).get('name', self.vessel_name)
        
        readme = f"""# {vessel_name} Diffraction Analysis Results

## Generated: {datetime.now():%Y-%m-%d %H:%M:%S}

## Contents

The main vessel type is required. Other files are included when available.

### OrcaFlex Files
- `{vessel_name}_vessel_type.yml` - Main vessel type for OrcaFlex import
- `compact_{vessel_name}_vessel_type.yml` - Compact format for direct import

### Results
- `{vessel_name}_hydrodynamics.xlsx` - Complete hydrodynamic coefficients
- `{vessel_name}.h5` - HDF5 database with all results

### Reports
- `validation_report_*.txt` - Geometry validation results
- `conversion_report.txt` - OrcaFlex conversion summary when available for this vessel

## Usage

### Importing to OrcaFlex

1. Open OrcaFlex
2. Go to Model Browser > Vessel Types
3. Right-click and select "Import from file"
4. Select `{vessel_name}_vessel_type.yml`
5. Verify import and save

### Data Structure

The vessel type includes:
- Frequency-dependent added mass (6x6 matrices)
- Frequency-dependent damping (6x6 matrices)
- Wave load RAOs for all directions
- Vessel physical properties

## Contact

Generated by OrcaWave Module Agent
Configuration: {self.config_path.name}
"""
        return readme
    
    def _save_error_state(self, error_msg: str):
        """Save error state for debugging"""
        
        error_file = self.results_dir / f"error_{datetime.now():%Y%m%d_%H%M%S}.json"
        
        error_state = {
            'timestamp': datetime.now().isoformat(),
            'error': error_msg,
            'workflow_state': self.workflow_state,
            'failure_kind': self.failure_kind,
            'config': str(self.config_path),
            'vessel': self.vessel_name
        }
        
        with open(error_file, 'w') as f:
            json.dump(error_state, f, indent=2)
        
        logger.info(f"Error state saved: {error_file}")
    
    @classmethod
    def list_available_vessels(cls) -> List[str]:
        """List available vessel configurations"""
        
        module_dir = Path(__file__).parent
        vessels_dir = module_dir / "configs" / "vessels"
        
        if not vessels_dir.exists():
            return []
        
        vessels = []
        for vessel_file in vessels_dir.glob("*.yml"):
            vessels.append(vessel_file.stem)
        
        return vessels

def main():
    """Main execution function"""
    
    parser = argparse.ArgumentParser(
        description="OrcaWave Generic Diffraction Analysis Orchestrator"
    )
    parser.add_argument(
        '--config',
        help='Path to configuration file'
    )
    parser.add_argument(
        '--vessel',
        help='Name of vessel configuration to use'
    )
    parser.add_argument(
        '--list-vessels',
        action='store_true',
        help='List available vessel configurations'
    )
    parser.add_argument(
        '--dry-run',
        action='store_true',
        help='Validate configuration without executing'
    )
    parser.add_argument(
        '--phase',
        choices=['all', 'setup', 'execute', 'process', 'qa', 'package'],
        default='all',
        help='Run specific phase only'
    )
    
    args = parser.parse_args()
    
    # List vessels if requested
    if args.list_vessels:
        vessels = OrcaWaveOrchestrator.list_available_vessels()
        if vessels:
            print("Available vessel configurations:")
            for vessel in vessels:
                print(f"  - {vessel}")
        else:
            print("No vessel configurations found")
        return 0
    
    try:
        # Initialize orchestrator
        orchestrator = OrcaWaveOrchestrator(
            config_path=args.config,
            vessel_name=args.vessel,
            dry_run=args.dry_run
        )
        
        # Execute workflow
        if args.phase == 'all':
            success = orchestrator.run_complete_workflow()
        else:
            # Run specific phase
            phase_methods = {
                'setup': orchestrator._phase1_setup_validation,
                'execute': orchestrator._phase2_orcawave_execution,
                'process': orchestrator._phase3_results_processing,
                'qa': orchestrator._phase4_quality_assurance,
                'package': orchestrator._phase5_packaging
            }
            success = phase_methods[args.phase]()
        
        return 0 if success else 1
        
    except Exception as e:
        logger.error(f"Orchestrator failed: {e}")
        return 1

if __name__ == "__main__":
    sys.exit(main())
