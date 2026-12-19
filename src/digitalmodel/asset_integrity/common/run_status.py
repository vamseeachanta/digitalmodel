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
