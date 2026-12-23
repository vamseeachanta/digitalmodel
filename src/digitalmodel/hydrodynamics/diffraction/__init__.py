"""
Diffraction Analysis - Unified Output Module

Standardized schemas and converters for AQWA and OrcaWave diffraction results.

Phase 3: Automation + QA (Complete)

This module provides:
- Unified data schemas for RAO, added mass, and damping coefficients
- Converters from AQWA and OrcaWave to unified format
- OrcaFlex export in multiple formats (YAML, CSV, Excel)
- Comprehensive validation of results completeness and physical validity
- Batch processing for multiple vessels/configurations
- AQWA vs OrcaWave comparison framework
- Geometry quality validation
- Test utilities for converter validation

Inverse resolver example:
    from digitalmodel.hydrodynamics.diffraction import (
        Outcome, ResolverInputs, resolve,
    )
    spec, ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(mesh_file="box.gdf", water_depth=50.0, partial_spec={
            "vessel": {"inertia": {"mass": 82000, "centre_of_gravity": [5, 0, -1],
                                   "radii_of_gyration": [1.291, 2.944, 3.109]}}
        }),
    )
"""

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    # Main results containers
    DiffractionResults,
    RAOSet,
    AddedMassSet,
    DampingSet,

    # Component data structures
    RAOComponent,
    HydrodynamicMatrix,
    FrequencyData,
    HeadingData,

    # Enumerations
    DOF,
    Unit,

    # Validation functions
    validate_rao_completeness,
    validate_matrix_set,
    validate_diffraction_results
)

from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import OrcaFlexExporter

from digitalmodel.hydrodynamics.diffraction.aqwa_converter import (
    AQWAConverter,
    convert_aqwa_results
)

from digitalmodel.hydrodynamics.diffraction.output_validator import (
    OutputValidator,
    validate_results
)

# Phase 3: Automation + QA tools
from digitalmodel.hydrodynamics.diffraction.comparison_framework import (
    DiffractionComparator,
    compare_diffraction_results
)

from digitalmodel.hydrodynamics.diffraction.batch_processor import (
    BatchProcessor,
    BatchConfiguration,
    process_batch_from_config_file
)

from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
    GeometryQualityChecker,
    GeometryQualityReport
)

# WRK-029: OrcaWave runner
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunConfig,
    RunResult,
    RunStatus,
    run_orcawave,
)

# WRK-025: AQWA runner
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunner,
    AQWARunConfig,
    AQWARunResult,
    AQWARunStatus,
    run_aqwa,
)

# WRK-027 + WRK-028: AQWA batch runner + postprocessing
from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
    AQWAResultExtractor,
    AQWAExtractionResult,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_batch_runner import (
    AQWABatchRunner,
    AQWABatchConfig,
    AQWABatchJobConfig,
    AQWABatchJobResult,
    AQWABatchReport,
    AQWAExecutionMode,
    run_aqwa_batch,
    run_aqwa_batch_from_specs,
)

# WRK-030: Batch runner + postprocessing
from digitalmodel.hydrodynamics.diffraction.result_extractor import (
    ResultExtractor,
    ExtractionResult,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner import (
    OrcaWaveBatchRunner,
    OrcaWaveBatchConfig,
    BatchJobConfig,
    BatchJobResult,
    OrcaWaveBatchReport,
    ExecutionMode,
    run_orcawave_batch,
    run_orcawave_batch_from_specs,
)
from digitalmodel.hydrodynamics.diffraction.rao_plotter import RAOPlotter
from digitalmodel.hydrodynamics.diffraction.polars_exporter import PolarsExporter

# WRK-031: Multi-solver benchmark
from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import (
    MultiSolverComparator,
    BenchmarkReport,
    ComparisonPolicy,
    PairwiseResult,
    PairwiseRAOComparison,
    ConsensusMetrics,
)

try:
    from digitalmodel.hydrodynamics.diffraction.benchmark_plotter import BenchmarkPlotter
except ImportError:
    BenchmarkPlotter = None

try:
    from digitalmodel.hydrodynamics.diffraction.benchmark_runner import (
        BenchmarkRunner,
        BenchmarkConfig,
        BenchmarkRunResult,
        SolverType,
        run_benchmark,
    )
except ImportError:
    BenchmarkRunner = None
    BenchmarkConfig = None
    BenchmarkRunResult = None
    SolverType = None
    run_benchmark = None


# WRK-140: gmsh mesh builder (optional - requires gmsh package)
try:
    from digitalmodel.hydrodynamics.diffraction.gmsh_mesh_builder import (
        GmshMeshBuilder,
        GmshMeshSpec,
        MeshExportResult,
        GMSH_AVAILABLE,
    )
except ImportError:
    GmshMeshBuilder = None
    GmshMeshSpec = None
    MeshExportResult = None
    GMSH_AVAILABLE = False

from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
    AssumptionLedger,
    AssumptionRecord,
    AssumptionSource,
    Confidence,
)
from digitalmodel.hydrodynamics.diffraction.resolver import (
    Outcome,
    PrincipalDimensions,
    ResolverConfig,
    ResolverInputs,
    resolve,
)
# OrcFxAPI-dependent names (converter, extractor, OrcaWave test utilities)
# resolve on first attribute access (PEP 562). Importing this package, or
# any offline submodule through it, therefore attempts no import of the
# licensed interface (issue #2526). On a host without OrcFxAPI the solver
# names resolve to ``None`` and ORCAWAVE_AVAILABLE to ``False``.
_SOLVER_NAMES = (
    "OrcaWaveConverter",
    "convert_orcawave_results",
    "OrcaWaveDataExtractor",
    "extract_all_rao_data",
    "extract_all_added_mass",
    "extract_all_damping",
)
_TEST_UTILITY_NAMES = ("MockDataGenerator", "create_test_vessel")


def _resolve_solver_names() -> None:
    from digitalmodel.hydrodynamics.diffraction import solver

    resolved = {name: getattr(solver, name) for name in _SOLVER_NAMES}
    globals().update(resolved)
    globals()["ORCAWAVE_AVAILABLE"] = resolved["OrcaWaveConverter"] is not None


def _resolve_test_utilities() -> None:
    try:
        from digitalmodel.hydrodynamics.diffraction.orcawave_test_utilities import (
            MockDataGenerator,
            create_test_vessel,
        )
    except ImportError:
        MockDataGenerator = None
        create_test_vessel = None
    globals().update(
        MockDataGenerator=MockDataGenerator,
        create_test_vessel=create_test_vessel,
        TEST_UTILITIES_AVAILABLE=MockDataGenerator is not None,
    )


def __getattr__(name: str):
    if name in _SOLVER_NAMES or name == "ORCAWAVE_AVAILABLE":
        _resolve_solver_names()
    elif name in _TEST_UTILITY_NAMES or name == "TEST_UTILITIES_AVAILABLE":
        _resolve_test_utilities()
    else:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    return globals()[name]


__all__ = [
    # Results containers
    'DiffractionResults',
    'RAOSet',
    'AddedMassSet',
    'DampingSet',

    # Components
    'RAOComponent',
    'HydrodynamicMatrix',
    'FrequencyData',
    'HeadingData',

    # Enums
    'DOF',
    'Unit',

    # Validation
    'validate_rao_completeness',
    'validate_matrix_set',
    'validate_diffraction_results',
    'OutputValidator',
    'validate_results',

    # Export
    'OrcaFlexExporter',

    # Converters
    'AQWAConverter',
    'convert_aqwa_results',
    'OrcaWaveConverter',
    'convert_orcawave_results',
    'ORCAWAVE_AVAILABLE',

    # Phase 3: Automation + QA
    'DiffractionComparator',
    'compare_diffraction_results',
    'BatchProcessor',
    'BatchConfiguration',
    'process_batch_from_config_file',
    'GeometryQualityChecker',
    'GeometryQualityReport',
    'MockDataGenerator',
    'create_test_vessel',
    'OrcaWaveDataExtractor',
    'extract_all_rao_data',
    'extract_all_added_mass',
    'extract_all_damping',
    'TEST_UTILITIES_AVAILABLE',

    # WRK-029: OrcaWave runner
    'OrcaWaveRunner',
    'RunConfig',
    'RunResult',
    'RunStatus',
    'run_orcawave',

    # WRK-025: AQWA runner
    'AQWARunner',
    'AQWARunConfig',
    'AQWARunResult',
    'AQWARunStatus',
    'run_aqwa',

    # WRK-027 + WRK-028: AQWA batch runner + postprocessing
    'AQWAResultExtractor',
    'AQWAExtractionResult',
    'AQWABatchRunner',
    'AQWABatchConfig',
    'AQWABatchJobConfig',
    'AQWABatchJobResult',
    'AQWABatchReport',
    'AQWAExecutionMode',
    'run_aqwa_batch',
    'run_aqwa_batch_from_specs',

    # WRK-030: Batch runner + postprocessing
    'ResultExtractor',
    'ExtractionResult',
    'OrcaWaveBatchRunner',
    'OrcaWaveBatchConfig',
    'BatchJobConfig',
    'BatchJobResult',
    'OrcaWaveBatchReport',
    'ExecutionMode',
    'run_orcawave_batch',
    'run_orcawave_batch_from_specs',
    'RAOPlotter',
    'PolarsExporter',

    # WRK-031: Multi-solver benchmark
    'MultiSolverComparator',
    'BenchmarkReport',
    'ComparisonPolicy',
    'PairwiseResult',
    'PairwiseRAOComparison',
    'ConsensusMetrics',
    'BenchmarkPlotter',
    'BenchmarkRunner',
    'BenchmarkConfig',
    'BenchmarkRunResult',
    'SolverType',
    'run_benchmark',

    # WRK-140: gmsh mesh builder
    'GmshMeshBuilder',
    'GmshMeshSpec',
    'MeshExportResult',
    'GMSH_AVAILABLE',

    # Inverse resolver + assumption ledger
    'AssumptionLedger',
    'AssumptionRecord',
    'AssumptionSource',
    'Confidence',
    'Outcome',
    'PrincipalDimensions',
    'ResolverConfig',
    'ResolverInputs',
    'resolve',
]

__version__ = "3.0.0"
__author__ = "Digital Model Development Team"
__status__ = "Phase 3 - Automation + QA (Complete)"
