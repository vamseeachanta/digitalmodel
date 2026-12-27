"""Fracture mechanics assessment entry point for asset integrity."""

import warnings

from .common.run_status import (check_record, flaw_limits_record,
                                 input_digest, solution_basis_record)


def fracture_mechanics(cfg):
    """Run configured flaw checks, warning when they are NOT_EVALUATED.

    With ``flaw_limits`` disabled, no calculation component is imported or
    initialized. Any earlier ``Result`` is replaced by a NOT_EVALUATED record
    bound to this run's input digest, so a stale outcome cannot be returned
    as this run's assessment (#3279 A88).
    Enabled analysis retains its existing component sequence and return value.
    """
    try:
        enabled = cfg['default']['Analysis']['fracture_mechanics']['flaw_limits']
    except (KeyError, TypeError) as exc:
        raise ValueError("fracture_mechanics.flaw_limits is required") from exc
    if not isinstance(enabled, bool):
        raise ValueError("fracture_mechanics.flaw_limits must be boolean")
    if not enabled:
        # Explicit disabled-check signal required by issue 2598.
        # https://github.com/vamseeachanta/digitalmodel/issues/2598
        warnings.warn(
            "Fracture mechanics NOT_EVALUATED: flaw_limits is disabled",
            RuntimeWarning,
            stacklevel=2,
        )
        cfg['Result'] = {
            'fracture_mechanics_check_status': {
                'flaw_limits': check_record(
                    'Analysis.fracture_mechanics.flaw_limits',
                    'flaw limit', False, input_digest(cfg)),
            }
        }
        return cfg

    from datetime import datetime
    t_start = datetime.now()

    digest = input_digest(cfg)
    # Outcomes from an earlier execution are never carried into this one (A88).
    cfg['Result'] = {}

    from .common.fracture_mechanics_components import \
        FractureMechanicsComponents
    fracture_components = FractureMechanicsComponents(cfg)

    fracture_components.evaluate_FAD()
    fracture_components.critical_flaw_limits()
    fracture_components.get_flaw_growth_for_fatigue_loading()
    fracture_components.get_initial_allowable_flaw_for_life()
    fracture_components.save_result_tables()
    fracture_components.create_visualizations()

    # A flaw length outside the applicability checks is not assessed; the
    # check is then not plainly EVALUATED (#3279 A72).
    not_assessed = []
    tables = {}
    for attribute, names in (
            ('bs7910_2013_critical_flaw', ()),
            ('bs7910_2013_flaw_growth', (
                ('approximate_min_initial_flaw', 'approximate_flaw_growth_df'),
                ('flaw_growth', 'flaw_growth_df')))):
        engine = getattr(fracture_components, attribute, None)
        entries = getattr(engine, 'not_assessed_flaws', None)
        if isinstance(entries, list):
            not_assessed.extend(entries)
        for table_name, table_attribute in names:
            tables[table_name] = getattr(engine, table_attribute, None)
    critical = getattr(fracture_components, 'bs7910_2013_critical_flaw', None)
    result = getattr(critical, 'result', None)
    if isinstance(result, dict):
        for location, outcome in result.items():
            if isinstance(outcome, dict):
                tables['unstable_fracture_limits.' + str(location)] = \
                    outcome.get('fracture_limit')
    status = {
        'flaw_limits': flaw_limits_record(
            'Analysis.fracture_mechanics.flaw_limits', not_assessed, digest),
    }
    # Each saved table states whether its stress-intensity basis is
    # qualified; the approximate constant-coefficient step never is (A74).
    basis = solution_basis_record(
        {name: table for name, table in tables.items()
         if type(table).__name__ == 'DataFrame'})
    if basis:
        status['stress_intensity_solution'] = basis
    cfg.setdefault('Result', {})['fracture_mechanics_check_status'] = status

    t_end = datetime.now()
    print("Time taken to process: {0} seconds".format((t_end - t_start).seconds))
    return cfg


