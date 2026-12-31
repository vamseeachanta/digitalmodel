"""Explicit screening inputs; bounds follow docs/screening-basis.md, V1-V4."""
import math
from pathlib import PureWindowsPath

import numpy as np
from collections.abc import Mapping

from digitalmodel.common import validate
from digitalmodel.orcaflex.pipelay_analysis import LayOperability, PipelayPipeProperties
from digitalmodel.pipelay.reeling_stages import _scalar

PIPE_REQUIRED = {'outer_diameter', 'wall_thickness', 'steel_density',
                 'coating_thickness', 'coating_density', 'seawater_density'}
COMMON_DEFAULTS = {'allowable_overbend_strain': 0.002}
JLAY_DEFAULTS = {'allowable_sagbend_strain': 0.002, **COMMON_DEFAULTS}
REEL_DEFAULTS = {'allowable_reeling_strain': 0.02, 'straightener_efficiency': 0.95,
                 'residual_out_of_straightness_span_m': 12.0, **COMMON_DEFAULTS}
# Optional reel-lay keys that request the reeling-cycle ECA inputs (#5870).
CYCLE_CHECKS = {
    'cycle_aligner_radius_m': validate.positive,
    'cycle_hardening_ratio': lambda n, v: validate.in_range(n, v, 0.0, 1.0, high_inclusive=False),
    'cycle_straightener_curvature_1_per_m': validate.finite,
}
OUTPUT_DEFAULTS = {'directory': 'results/pipelay', 'summary_json': 'pipelay_summary.json'}
# Boundary units of docs/agent-pack.md section 2 (#2763); inputs are never converted.
UNIT_CONTRACT = {'length': 'm', 'force': 'kN', 'density': 'kg/m**3', 'angle': 'degree', 'stress': 'Pa'}


def check_keys(values, allowed, label):
    if not isinstance(values, Mapping):
        raise ValueError(f'{label} must be a mapping')
    unknown = set(values) - set(allowed)
    if unknown:
        raise ValueError(f'Unknown {label} keys: {", ".join(sorted(map(str, unknown)))}')


def require(values, keys, label):
    missing = set(keys) - set(values)
    if missing:
        raise ValueError(f'Missing required {label} keys: {", ".join(sorted(missing))}')


def finite_number(value, key, lower=0.0, upper=math.inf, inclusive=False):
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f'{key} must be a finite number')
    try:
        number = float(value)
    except (TypeError, ValueError, OverflowError) as error:
        raise ValueError(f'{key} must be a finite number') from error
    in_range = lower <= number <= upper if inclusive else lower < number < upper
    if not math.isfinite(number) or not in_range:
        bounds = f'[{lower}, {upper}]' if inclusive else f'({lower}, {upper})'
        raise ValueError(f'{key} must be finite and in {bounds}')
    return number


def validate_outputs(outputs):
    """Check the output destination before any calculation or file creation (#2763).

    ``summary_json`` shall be a bare ``.json`` file name: a separator, ``..`` or an
    absolute path would place the summary outside ``directory``. ``directory`` shall
    be non-empty text; a relative directory resolves against the config folder.
    """
    check_keys(outputs, OUTPUT_DEFAULTS, 'outputs')
    directory = outputs.get('directory', OUTPUT_DEFAULTS['directory'])
    if not isinstance(directory, str) or not directory.strip():
        raise ValueError('outputs.directory must be a non-empty path string')
    name = outputs.get('summary_json', OUTPUT_DEFAULTS['summary_json'])
    if (not isinstance(name, str) or name in ('.json', '..') or '/' in name or '\\' in name
            or PureWindowsPath(name).drive or not name.lower().endswith('.json') or name != name.strip()):
        raise ValueError('outputs.summary_json must be a bare .json file name inside outputs.directory')
    return outputs


def validate_units(units):
    """Check an optional ``pipelay.units`` declaration against UNIT_CONTRACT (#2763).

    Each value shall be a unit text that Pint reads as exactly the contract unit
    ("metre" for "m" is accepted). A convertible but different unit ("mm", "MPa",
    "radian") is refused, because the workflow does not convert its inputs.
    Returns the full contract and the omitted keys as applied defaults.
    """
    from digitalmodel.common.validate import quantity
    from digitalmodel.units import Q_

    check_keys(units, UNIT_CONTRACT, 'units')
    for key, declared in units.items():
        name, contract = f'units.{key}', UNIT_CONTRACT[key]
        quantity(name, 1.0, declared)  # refuses non-text, blank and malformed unit text
        factor = quantity(name, Q_(1.0, declared), contract)
        if not math.isclose(factor, 1.0, rel_tol=1e-12):
            raise ValueError(f'{name} must be {contract}; got {declared!r} (inputs are not converted)')
    return dict(UNIT_CONTRACT), {f'units.{k}': v for k, v in UNIT_CONTRACT.items() if k not in units}


def validate_cycle(config):
    """Split and check the optional ``cycle_*`` keys; ``{}`` when none are given.

    ``cycle_aligner_radius_m`` (real, finite, positive) is required once any
    ``cycle_*`` key is given; ``cycle_hardening_ratio`` is real in ``[0, 1)``
    (default 0, elastic-perfectly-plastic); ``cycle_straightener_curvature_1_per_m``
    is real and finite (omitted: the zero-residual setting). Booleans, NaN,
    infinities, None, text, complex, dates, times and masked values are refused.
    """
    cycle = {k: config.pop(k) for k in list(config) if k in CYCLE_CHECKS}
    if cycle and 'cycle_aligner_radius_m' not in cycle:
        raise ValueError('cycle_aligner_radius_m is required when any cycle_* key is given')
    return {k: _scalar(CYCLE_CHECKS[k], k, v) for k, v in cycle.items()}


def validate_settings(settings, method):
    """Reject unknown fields before missing-field checks; return applied defaults."""
    check_keys(settings, {'method', 'case', 'pipe', 'config', 'operability', 'outputs', 'vessel_motion', 'units'}, 'pipelay')
    validate_units(settings.get('units', {}))  # direct run_jlay/run_reel_lay calls too
    required = ({'water_depth_m', 'tower_angle_deg', 'top_tension_kN'}
                if method == 'J-Lay' else {'reel_core_radius_m'})
    defaults = JLAY_DEFAULTS if method == 'J-Lay' else REEL_DEFAULTS
    pipe_cfg, config = settings.get('pipe', {}), settings.get('config', {})
    check_keys(pipe_cfg, PipelayPipeProperties.model_fields, 'pipe')
    cycle_keys = CYCLE_CHECKS.keys() if method != 'J-Lay' else set()
    check_keys(config, required | defaults.keys() | cycle_keys, 'config')
    check_keys(settings.get('case', {}), {'id', 'description'}, 'case')
    check_keys(settings.get('outputs', {}), OUTPUT_DEFAULTS, 'outputs')
    check_keys(settings.get('operability', {}), LayOperability.model_fields, 'operability')
    require(config, required, 'config')
    require(pipe_cfg, PIPE_REQUIRED, 'pipe')
    # PyYAML loads 207.0e9 (no exponent sign) as text; the model refuses text (#6583).
    pipe_cfg = {k: finite_number(v, f'pipe.{k}', lower=-math.inf) if isinstance(v, str) else v
                for k, v in pipe_cfg.items()}
    config = {**defaults, **config}
    cycle = validate_cycle(config)
    for key, value in config.items():
        upper = {'allowable_sagbend_strain': 0.01, 'allowable_reeling_strain': 0.05,
                 'allowable_overbend_strain': 1.0}.get(key, math.inf)
        config[key] = finite_number(value, key, upper=upper,
                                    inclusive=key == 'straightener_efficiency')
    if 'straightener_efficiency' in config:
        config['straightener_efficiency'] = finite_number(
            config['straightener_efficiency'], 'straightener_efficiency', upper=1.0, inclusive=True)
    applied = {f'config.{k}': v for k, v in defaults.items() if k not in settings.get('config', {})}
    applied.update({f'pipe.{k}': f.default for k, f in PipelayPipeProperties.model_fields.items()
                    if k not in pipe_cfg})
    if 'method' not in settings:
        applied['method'] = method
    if 'operability' in settings:
        applied.update({f'operability.{k}': f.default for k, f in LayOperability.model_fields.items()
                        if k not in settings['operability']})
    if cycle:
        if 'cycle_hardening_ratio' not in cycle:
            cycle['cycle_hardening_ratio'] = applied['config.cycle_hardening_ratio'] = 0.0
        config['cycle'] = cycle
    return PipelayPipeProperties(**pipe_cfg), config, applied
