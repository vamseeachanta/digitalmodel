"""Available WOB counts collar weight only, never drill pipe (#7869, finding F1).

Hand check on the SYNTHETIC-PENDULUM inputs (all assumed teaching values):
bit 1 ft and pilot collar 30 ft at 80 lbf/ft give 2480 lbf below the drill pipe.
Buoyancy factor 1 - 10/65.5 and margin 0.15 give 2480 x (55.5/65.5) x 0.85 lbf.
"""
from copy import deepcopy
import hashlib
import shutil

import pytest
import yaml

from digitalmodel.bha_database import load_database
from digitalmodel.bha_database.loader import DEFAULT_ROOT

LBF_N = 4.4482216152605
BELOW_DP_LBF = 31 * 80.0
AVAILABLE_N = BELOW_DP_LBF * (1 - 10 / 65.5) * (1 - 0.15) * LBF_N


def catalogue_without_hwdp(tmp_path):
    root = tmp_path / 'database'
    shutil.copytree(DEFAULT_ROOT, root)
    doc = yaml.safe_load((root / 'examples.yml').read_text())
    assembly = deepcopy(next(a for a in doc['assemblies']
                             if a['bha_id'] == 'SYNTHETIC-PENDULUM'))
    assembly['bha_id'] = 'SYNTHETIC-NO-HWDP'
    assembly['items'] = [item for item in assembly['items']
                         if item['component_id'] != 'SYN-HWDP']
    for pos, item in enumerate(assembly['items'], start=1):
        item['pos'] = pos
    doc['assemblies'].append(assembly)
    raw = yaml.safe_dump(doc, sort_keys=False).encode()
    (root / 'examples.yml').write_bytes(raw)
    manifest = {'schema_version': 1, 'files': {'examples.yml': {
        'sha256': hashlib.sha256(raw).hexdigest(),
        **{key: len(doc[key]) for key in ('sources', 'components', 'assemblies')},
    }}}
    (root / 'manifest.yaml').write_text(yaml.safe_dump(manifest))
    return root


def test_pendulum_available_wob_matches_hand_value():
    result = load_database().summary('SYNTHETIC-PENDULUM')
    assert result['r7']['available_wob_N']['value'] == pytest.approx(AVAILABLE_N, rel=1e-12)


def test_drill_pipe_weight_is_not_available_wob(tmp_path):
    result = load_database(catalogue_without_hwdp(tmp_path)).summary('SYNTHETIC-NO-HWDP')
    assert result['r7']['available_wob_N']['value'] == pytest.approx(AVAILABLE_N, rel=1e-12)
