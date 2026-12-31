"""Engine route for ``basename: mooring_tension_iteration`` (#1318).

The input section ``mooring_tension_iteration`` holds the iteration settings
read by :class:`IterationConfig` and exactly one model source:

* ``model_file``: an OrcaFlex model (.dat or .sim), relative to the input file.
  Needs the licensed OrcFxAPI; without it the run stops with ImportError.
* ``mock_lines``: the elastic stand-in of :class:`ElasticMockAPI`, for
  software tests only. Its tensions are not engineering results.

Accepted input: target tensions, EA, tolerance and Jacobian perturbations
positive and finite (kN, m, %); min_tolerance non-negative (kN);
damping_factor in (0, 1]; max_iterations a positive whole number. Booleans,
NaN, None, complex values and text are refused.

The result is written to ``cfg["mooring_tension_iteration"]["result"]``.
"""

import math
import os
from collections.abc import Mapping

from digitalmodel.common.validate import in_range, non_negative, positive

from .config import IterationConfig
from .orcaflex_interface import ElasticMockAPI, OrcaFlexModelInterface
from .tension_iterator import MooringTensionIterator


def router(cfg):
    section = cfg.get("mooring_tension_iteration")
    if not isinstance(section, Mapping):
        raise ValueError("input needs a mooring_tension_iteration section")
    model_file = section.get("model_file")
    mock_lines = section.get("mock_lines")
    if (model_file is None) == (mock_lines is None):
        raise ValueError(
            "mooring_tension_iteration needs exactly one of model_file "
            "(OrcaFlex model) or mock_lines (software-test stand-in)"
        )

    config = IterationConfig(config_dict={"mooring_tension_iteration": dict(section)})
    _check_domain(config)
    if mock_lines is not None:
        interface = OrcaFlexModelInterface(use_mock=True)
        interface.api = ElasticMockAPI(mock_lines)
        model_file = "elastic stand-in"
    else:
        interface = OrcaFlexModelInterface()
        if not os.path.isabs(model_file) and cfg.get("_config_dir_path"):
            model_file = os.path.join(cfg["_config_dir_path"], model_file)

    iterator = MooringTensionIterator(config, model_interface=interface)
    iterator.load_model(model_file)
    targets = config.get_target_tensions_dict()
    missing = sorted(set(targets) - set(interface.get_mooring_lines()))
    if missing:
        raise ValueError(f"target lines not in the model: {missing}")

    result = iterator.iterate_to_targets()
    analyzer = iterator.tension_analyzer
    lengths = iterator.line_manager.get_total_lengths()
    lines = []
    for name in sorted(targets):
        final = result.final_tensions.get(name, float("nan"))
        lines.append({
            "name": name,
            "target_tension_kN": float(targets[name]),
            "final_tension_kN": float(final),
            "final_length_m": float(lengths[name]),
            # A line with no final tension (NaN) has not converged.
            "converged": bool(
                math.isfinite(final) and analyzer.line_converged(final, targets[name])
            ),
        })
    cfg["mooring_tension_iteration"]["result"] = {
        "method": config.method,
        "converged": bool(result.converged),
        "iterations": int(result.iterations),
        "max_error_percent": float(result.max_error),
        "lines": lines,
        "stand_in": mock_lines is not None,
    }
    return cfg


def _check_domain(config):
    """Refuse non-finite, boolean or malformed settings that IterationConfig lets pass."""
    conv, jac = config.convergence, config.jacobian
    for line in config.lines:
        positive(f"target tension of {line.name}", line.target_tension)
        positive(f"EA of {line.name}", line.EA)
    positive("convergence.tolerance", conv.tolerance)
    non_negative("convergence.min_tolerance", conv.min_tolerance)
    in_range("convergence.damping_factor", conv.damping_factor, 0.0, 1.0, low_inclusive=False)
    if positive("convergence.max_iterations", conv.max_iterations) % 1:
        raise ValueError("convergence.max_iterations must be a whole number")
    conv.max_iterations = int(conv.max_iterations)
    positive("jacobian.perturbation_factor", jac.perturbation_factor)
    positive("jacobian.min_perturbation", jac.min_perturbation)
