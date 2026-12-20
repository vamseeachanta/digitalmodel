"""OrcFxAPI-dependent solver subpackage.

This subpackage hosts code that ultimately calls into OrcaFlex/OrcaWave.
Importing the subpackage itself MUST NOT fail when OrcFxAPI is absent,
because pure-Python helpers (e.g. ``build_report_data_from_solver_results``
in its minimal, no-OWR path) live alongside the licensed code and are
exercised by license-free callers (BenchmarkRunner, the diffraction CLI).

Strategy: each OrcFxAPI-dependent submodule is imported defensively. When
OrcFxAPI is unavailable on the host, the failing submodule's public names
are set to ``None`` and any direct invocation surfaces a clear
``ModuleNotFoundError`` from the call site (deferring the failure from
import time to call time). The OrcFxAPI-free helpers in
``report_extractors`` (most importantly ``build_report_data_from_solver_results``)
remain importable and callable on Linux without OrcFxAPI.

See workspace-hub #2614 (Cat A) for the regression this guards against:
hard ``import OrcFxAPI`` here previously broke 8 BenchmarkRunner tests
on any non-licensed-Windows machine via report_generator's optional-import
fallback collapsing the helper to ``None``.
"""
import importlib
from typing import Any

# Licensed names resolve on first attribute access (PEP 562), never at
# package import, so offline callers that only need report_extractors do
# not attempt ``import OrcFxAPI`` at all (issue #2526). On a host without
# the interface each name resolves to ``None`` as before, and a direct
# call surfaces the error at the call site.
_LAZY_SUBMODULE_NAMES = {
    "OrcaWaveConverter": "orcawave_converter",
    "convert_orcawave_results": "orcawave_converter",
    "OrcaWaveDataExtractor": "orcawave_data_extraction",
    "extract_all_rao_data": "orcawave_data_extraction",
    "extract_all_added_mass": "orcawave_data_extraction",
    "extract_all_damping": "orcawave_data_extraction",
}


def __getattr__(name: str) -> Any:
    # #5219: availability is asked of the orcaflex_api gate, which locates the
    # binding without importing it; the submodules reach it lazily through the
    # same gate, so resolving a name here never loads the binding.
    from digitalmodel.solvers.orcaflex import orcaflex_api

    if name == "OrcFxAPI":
        value = orcaflex_api.lazy_api() if orcaflex_api.available() else None
    elif name in _LAZY_SUBMODULE_NAMES:
        # Without the binding the public name is bound to ``None``, as before.
        if not orcaflex_api.available():
            globals()[name] = None
            return None
        try:
            module = importlib.import_module(
                f"{__name__}.{_LAZY_SUBMODULE_NAMES[name]}"
            )
            value = getattr(module, name)
        except ImportError:
            value = None
    else:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    globals()[name] = value
    return value


# report_extractors is OrcFxAPI-aware but its OrcFxAPI import is also
# lazy (see report_extractors.py). The minimal path of
# build_report_data_from_solver_results does NOT touch OrcFxAPI at all,
# so this re-export must succeed on Linux.
from .report_extractors import (
    extract_report_data_from_owr,
    build_report_data_from_solver_results,
)

__all__ = [
    "OrcFxAPI",
    "OrcaWaveConverter",
    "convert_orcawave_results",
    "OrcaWaveDataExtractor",
    "extract_all_rao_data",
    "extract_all_added_mass",
    "extract_all_damping",
    "extract_report_data_from_owr",
    "build_report_data_from_solver_results",
]
