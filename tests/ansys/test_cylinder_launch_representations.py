"""Equivalent launch representations through serializer and consumer (#2129).

Synthetic evidence only. Each accepted variant of a resource identity contract
is passed through the canonical serializer and the immediate agreement
consumer, and the retained raw source must still hold the literal observation.
"""
import base64
import json

import pytest

from digitalmodel.ansys.analysis_records import canonical_bytes
from digitalmodel.ansys.cylinder_cfd_owner_evidence import resolve_owner_evidence
from digitalmodel.ansys.cylinder_wrapper_consoles import verify_agreement
from tests.ansys import test_cylinder_controller_arguments as argument_tests
from tests.ansys import test_cylinder_console_branches as branch_tests
from tests.ansys.test_cylinder_cfd_owner_evidence import facts as _facts_fixture
from tests.ansys.test_cylinder_wrapper_consoles import (
    supplemented as _supplemented_fixture,
)

facts = _facts_fixture
supplemented = _supplemented_fixture

CONTROLLER_VARIANTS = [
    ('rotation_queue.py', 'controller-config-r5.json', 'observed_interpreter_cwd'),
    ('C:/control/rotation_queue.py', 'C:/control/controller-config-r5.json', 'absolute_argument'),
    ('c:\\CONTROL\\ROTATION_QUEUE.PY', 'c:\\CONTROL\\controller-config-r5.json', 'absolute_argument'),
]


def _decoded(text):
    return json.loads(base64.b64decode(text.encode('ascii')).decode('utf-8'))


@pytest.mark.parametrize('script,config,basis', CONTROLLER_VARIANTS)
def test_controller_variant_serializes_and_keeps_literal_argv(facts, script, config, basis):
    argument_tests.set_arguments(facts, script, config, basis)
    operation, binding, read, _ = argument_tests.assemble(facts)
    owner = resolve_owner_evidence(operation, binding, read)
    assert json.loads(canonical_bytes(owner)) == owner
    verify_agreement(operation, binding, owner)
    receipt = _decoded(owner['raw_receipt_base64'])
    controller = receipt['current_cfd_owner_evidence']['ancestors'][2]
    assert controller['argv'][1:] == [script, config]
    assert controller['sources'][0]['argv_literal'] == script
    assert owner['matched_joins']['controller'] == controller['pid'] == 2


@pytest.mark.parametrize('parents', [(1, 3), (2, 4), (2, 3)])
def test_console_variant_serializes_and_keeps_observed_parents(supplemented, parents):
    branch_tests._attach(supplemented, parents)
    operation, binding, snapshot, read, _, _ = supplemented
    owner = resolve_owner_evidence(operation, binding, read)
    classification = branch_tests._classify(snapshot, binding)
    assert json.loads(canonical_bytes(owner)) == owner
    assert json.loads(canonical_bytes(classification)) == classification
    verify_agreement(operation, binding, owner, classification)
    evidence = owner['wrapper_console_evidence']
    source = _decoded(evidence['raw_base64'])
    observed = {row['pid']: row['parent_pid'] for row in source['rows'] if row['pid'] in (200, 201)}
    assert observed == dict(zip((200, 201), parents))
    assert evidence['pids'] == owner['wrapper_console_pids'] == [200, 201]


@pytest.mark.parametrize('parents', [(1, 3), (2, 3)])
@pytest.mark.parametrize('claimed', [[200], [201, 200], [200, 202], [], [True, 201]])
def test_console_consumer_refuses_claims_beside_valid_variant(supplemented, parents, claimed):
    branch_tests._attach(supplemented, parents)
    operation, binding, snapshot, read, _, _ = supplemented
    owner = resolve_owner_evidence(operation, binding, read)
    classification = branch_tests._classify(snapshot, binding)
    for target in (owner, classification):
        changed = dict(target, wrapper_console_pids=claimed)
        pair = (changed, classification) if target is owner else (owner, changed)
        with pytest.raises(ValueError, match='agreement'):
            verify_agreement(operation, binding, *pair)
