"""Shared fixtures for format converter tests."""

from pathlib import Path

import pytest

# Project root for the digitalmodel submodule
DIGITALMODEL_ROOT = Path(__file__).resolve().parents[4]
ORCAFLEX_DOCS_DIR = DIGITALMODEL_ROOT / 'docs' / 'domains' / 'orcaflex'
EXAMPLES_DIR = ORCAFLEX_DOCS_DIR / 'examples'
PIPELINE_DIR = ORCAFLEX_DOCS_DIR / 'pipeline'

# Checked-in model-library data the real-model tests depend on. These are
# required, not optional: a missing target fails the test instead of skipping.
A01_SINGLE_RELATIVE = 'A01/A01 Catenary riser.yml'
A01_MODULAR_RELATIVE = 'A01/A01 Catenary riser'
A01_SINGLE_FILE = EXAMPLES_DIR / 'raw' / A01_SINGLE_RELATIVE
A01_MODULAR_DIR = EXAMPLES_DIR / 'modular' / A01_MODULAR_RELATIVE
A01_MASTER_FILE = A01_MODULAR_DIR / 'master.yml'
SPEC_FILE = PIPELINE_DIR / 'installation' / 'floating' / '30in_pipeline' / 'spec.yml'

REQUIRED_FILES = (A01_SINGLE_FILE, A01_MASTER_FILE, SPEC_FILE)
REQUIRED_DIRS = (A01_MODULAR_DIR,)


def require_path(p: Path, *, is_dir: bool = False) -> Path:
    """Return ``p`` or fail the requesting test when the required data is absent."""
    present = p.is_dir() if is_dir else p.is_file()
    if not present:
        kind = 'directory' if is_dir else 'file'
        pytest.fail(f"Required test data {kind} not found: {p}", pytrace=False)
    return p


@pytest.fixture
def raw_single_dir() -> Path:
    """Path to raw single-file OrcaFlex examples."""
    return require_path(EXAMPLES_DIR / 'raw', is_dir=True)


@pytest.fixture
def modular_dir() -> Path:
    """Path to modular OrcaFlex examples."""
    return require_path(EXAMPLES_DIR / 'modular', is_dir=True)


@pytest.fixture
def a01_single_file(raw_single_dir: Path) -> Path:
    """Path to A01 Catenary riser single-file YAML."""
    return require_path(raw_single_dir / A01_SINGLE_RELATIVE)


@pytest.fixture
def a01_modular_dir(modular_dir: Path) -> Path:
    """Path to A01 Catenary riser modular directory."""
    return require_path(modular_dir / A01_MODULAR_RELATIVE, is_dir=True)


@pytest.fixture
def a01_master_file(a01_modular_dir: Path) -> Path:
    """Path to A01 Catenary riser master.yml."""
    return require_path(a01_modular_dir / A01_MASTER_FILE.name)


@pytest.fixture(scope="module")
def spec_file() -> Path:
    """Path to 30in pipeline spec file."""
    return require_path(SPEC_FILE)


@pytest.fixture
def sample_single_data() -> dict:
    """Minimal single-file OrcaFlex data for unit tests."""
    return {
        'General': {
            'UnitsSystem': 'SI',
            'ImplicitConstantTimeStep': 0.1,
            'StageDuration': [7, 35],
        },
        'Environment': {
            'WaterDepth': 100,
            'Density': 1.025,
            'WaveTrains': [
                {
                    'Name': 'Wave 1',
                    'WaveType': 'Dean stream',
                    'WaveHeight': 6,
                    'WavePeriod': 7,
                    'WaveDirection': 180,
                }
            ],
        },
        'LineTypes': [
            {
                'Name': 'Steel Riser',
                'OD': 0.3,
                'ID': 0.25,
            }
        ],
    }


@pytest.fixture
def sample_spec_data() -> dict:
    """Minimal spec data for unit tests."""
    return {
        'metadata': {
            'name': 'test_model',
            'description': 'Test model',
            'structure': 'pipeline',
            'operation': 'installation/floating',
        },
        'environment': {
            'water': {'depth': 100, 'density': 1.025},
            'waves': {'height': 6, 'period': 7, 'direction': 180},
            'current': {'speed': 0.7, 'direction': 270},
            'wind': {'speed': 0},
        },
        'pipeline': {
            'name': 'Test Line',
            'material': 'X65',
        },
        'simulation': {
            'time_step': 0.1,
            'stages': [7, 35],
        },
    }
