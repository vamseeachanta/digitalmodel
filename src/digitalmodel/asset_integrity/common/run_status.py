"""Per-run check-status records for asset-integrity entry points (#3279 A88)."""

import hashlib
import json


def input_digest(cfg):
    """SHA-256 of the inputs (everything except ``Result``) for this run."""
    payload = {key: value for key, value in cfg.items() if key != 'Result'}
    try:
        text = json.dumps(payload, sort_keys=True, default=str)
    except TypeError:
        text = repr(payload)
    return hashlib.sha256(text.encode('utf-8')).hexdigest()


def check_record(flag, name, enabled, digest):
    """EVALUATED / NOT_EVALUATED record bound to this run's input digest."""
    if enabled:
        return {'status': 'EVALUATED',
                'reason': '{0} enabled; computed in this run'.format(flag),
                'input_digest': digest}
    return {'status': 'NOT_EVALUATED',
            'reason': '{0} disabled; no {1} outcome in this run'.format(flag, name),
            'input_digest': digest}


def flaw_limits_record(flag, not_assessed, digest):
    """Status of an enabled flaw-limit run (#3279 A72).

    EVALUATED only when every swept flaw length was assessed. Otherwise
    PARTIALLY_EVALUATED, with each not-assessed length and its reason.
    """
    if not not_assessed:
        return check_record(flag, 'flaw limit', True, digest)
    return {'status': 'PARTIALLY_EVALUATED',
            'reason': '{0} enabled; {1} flaw length(s) not assessed: outside '
                      'the solution applicability checks'.format(
                          flag, len(not_assessed)),
            'not_assessed': [dict(entry) for entry in not_assessed],
            'input_digest': digest}


def _is_bool(value):
    return type(value).__name__ in ('bool', 'bool_')


def _is_true(value):
    """True only for a boolean True (Python or NumPy), never 1 or 'True'."""
    return _is_bool(value) and bool(value)


def solution_basis_record(tables):
    """Stress-intensity basis per saved table (#3279 A74).

    ``tables`` maps a table name to a DataFrame. A table is qualified only
    when every assessed row explicitly qualifies a table solution.
    Only an explicit boolean False marks a skipped row.
    """
    record = {}
    for name, table in tables.items():
        columns = getattr(table, 'columns', None)
        if columns is None or not hasattr(table, '__len__'):
            continue
        valid_flags = True
        if 'assessed' in columns:
            flags = table['assessed']
            valid_flags = all(_is_bool(value) for value in flags)
            table = table.loc[flags.map(_is_true)]
        basis_column = 'stress_intensity_solution_basis'
        qualified_column = 'stress_intensity_solution_qualified'
        bases = (sorted({str(value) for value in table[basis_column]})
                 if basis_column in columns else [])
        qualified = (valid_flags and bases == ['table'] and qualified_column in columns and
                     all(_is_true(value) for value in table[qualified_column]))
        record[name] = {'bases': bases, 'qualified': bool(qualified)}
    return record
