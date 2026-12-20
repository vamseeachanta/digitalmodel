"""
OrcaFlex Core Framework Module

This module provides the foundational components for the refactored OrcaFlex analysis system.
It includes interfaces, protocols and base classes.
"""

from .interfaces import (
    AnalyzerInterface,
    ProcessorInterface,
    ExtractorInterface,
    ConfigurationInterface,
    ModelInterface
)

from .base_classes import (
    BaseAnalyzer,
    BaseProcessor,
    BaseExtractor,
    BaseWorkflow
)

from .exceptions import (
    OrcaFlexError,
    ConfigurationError,
    AnalysisError,
    ValidationError,
    LicenseError
)

__all__ = [
    # Interfaces
    'AnalyzerInterface',
    'ProcessorInterface',
    'ExtractorInterface',
    'ConfigurationInterface',
    'ModelInterface',
    
    # Base Classes
    'BaseAnalyzer',
    'BaseProcessor',
    'BaseExtractor',
    'BaseWorkflow',
    
    # Exceptions
    'OrcaFlexError',
    'ConfigurationError',
    'AnalysisError',
    'ValidationError',
    'LicenseError'
]

# Module version
__version__ = '2.0.0'

# #4964: the component registry and the analysis engine that alone used it
# were removed; nothing in this repository or its dependents called them.
_REMOVED_4964 = {
    'ComponentRegistry': 'core/registry.py',
    'register_component': 'core/registry.py',
    'get_component': 'core/registry.py',
}


def __getattr__(name: str):
    """Explain public names removed in #4964 instead of a bare AttributeError."""
    if name in _REMOVED_4964:
        raise ImportError(
            f"digitalmodel.solvers.orcaflex.core.{name} was removed with "
            f"{_REMOVED_4964[name]} in #4964 (dead code: no caller in source, "
            "tests, scripts or the workflow registry); no replacement is provided."
        )
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
