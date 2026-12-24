"""Knowledge-pack acceptance contracts for audit section 11."""
import re
from pathlib import Path


def test_followup_register_has_five_concrete_issue_links():
    path = Path(__file__).parents[2] / 'src/digitalmodel/marine_ops/docs/agent-pack.md'
    content = path.read_text(encoding='utf-8')
    assert 'issue pending' not in content
    for number in range(2768, 2773):
        assert f'https://github.com/vamseeachanta/digitalmodel/issues/{number}' in content
    checks = re.findall(r'^\| C\d.*$', content, re.MULTILINE)
    assert checks
    assert all('`' in row and 'test_' in row for row in checks)


def test_current_disposition_matrix_names_function_and_executable_check():
    """Issue #2768 acceptance: each of S01-S16 names a package function and tests.

    Every function must resolve in the envelope modules and every named test
    must be defined in tests/marine_ops. Missing evidence must deny qualification.
    """
    from digitalmodel.marine_ops import envelope_numerics, operation_envelope

    root = Path(__file__).parents[2]
    content = (root / 'src/digitalmodel/marine_ops/docs/agent-pack.md').read_text(encoding='utf-8')
    block = content.split('## Current S01–S16 disposition matrix\n', 1)[1].split('\n## ', 1)[0]
    rows = re.findall(r'^\| (S\d\d) \| `([\w.]+)\(\)` \| [^|]+ \| ([^|]+) \| ([^|]+) \|$',
                      block, re.MULTILINE)
    assert [row[0] for row in rows] == [f'S{i:02d}' for i in range(1, 17)]
    defined = set()
    for path in (root / 'tests/marine_ops').glob('test_*.py'):
        defined.update(re.findall(r'^def (test_\w+)', path.read_text(encoding='utf-8'), re.MULTILINE))
    for item, function, checks, disposition in rows:
        owner, *attributes = function.split('.')
        target = getattr(operation_envelope, owner, None) or getattr(envelope_numerics, owner)
        for attribute in attributes:
            target = getattr(target, attribute)
        assert callable(target), item
        named = re.findall(r'`(test_\w+)`', checks)
        assert named and set(named) <= defined, item
        assert disposition.split(';')[0].strip() in {'Implemented', 'Denies design qualification'}, item
    denied = {row[0] for row in rows if row[3].startswith('Denies design qualification')}
    assert denied == {'S13', 'S14'}
