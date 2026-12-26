# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Two module-report branches merge one after the other without conflict (#8157)."""

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / 'scripts/reporting/capability_report_inventory.py'
spec = importlib.util.spec_from_file_location('capability_report_inventory_8157', SCRIPT)
inv = importlib.util.module_from_spec(spec)
spec.loader.exec_module(inv)

ARTIFACTS = ('index.html', 'results.json', 'changes.json', 'README.md', 'manifest.json')


def _git(repo, *args, check=True):
    env = {**os.environ, 'GIT_CONFIG_NOSYSTEM': '1', 'GIT_CONFIG_GLOBAL': os.devnull,
           'GIT_AUTHOR_NAME': 'worker', 'GIT_AUTHOR_EMAIL': 'worker@example.invalid',
           'GIT_COMMITTER_NAME': 'worker', 'GIT_COMMITTER_EMAIL': 'worker@example.invalid'}
    return subprocess.run(['git', '-C', str(repo), *args], capture_output=True, text=True,
                          check=check, env=env, timeout=60)


def _rebuild(repo, observations):
    inv.write_outputs(inv.build_inventory(repo, observations), repo / 'docs/audits')


def _commit_all(repo, message):
    _git(repo, 'add', 'docs', 'scripts', '.gitignore')
    _git(repo, 'commit', '-q', '-m', message)


def _add_report(repo, slug, observations):
    folder = repo / 'docs/reports/modules' / slug
    folder.mkdir(parents=True)
    for name in ARTIFACTS:
        (folder / name).write_text(f'{slug} {name}\n', encoding='utf-8')
    (folder / 'scratch.log').write_text('ignored build scratch\n', encoding='utf-8')
    builder = repo / f'scripts/reports/build_{slug}_module_report.py'
    builder.write_text(f'# builder for {slug}\n', encoding='utf-8')
    _git(repo, 'add', 'docs', 'scripts')
    tracked = set(_git(repo, 'ls-files').stdout.split())
    expected = {f'docs/reports/modules/{slug}/{name}' for name in ARTIFACTS}
    expected.add(f'scripts/reports/build_{slug}_module_report.py')
    assert expected <= tracked, sorted(expected - tracked)
    assert f'docs/reports/modules/{slug}/scratch.log' not in tracked
    _rebuild(repo, observations)
    _commit_all(repo, f'docs: {slug} module report')


def test_two_report_branches_merge_in_turn_without_conflict(tmp_path):
    repo = tmp_path / 'clone'
    repo.mkdir()
    _git(repo, 'init', '-q', '-b', 'main')
    shutil.copy(ROOT / '.gitignore', repo / '.gitignore')
    (repo / 'scripts/reports').mkdir(parents=True)
    (repo / 'scripts/reports/module_report_kit.py').write_text('# kit\n', encoding='utf-8')
    page = repo / 'docs/reports/modules/alpha/index.html'
    page.parent.mkdir(parents=True)
    page.write_text('<h1>Reviewed synthetic report</h1>\n', encoding='utf-8')
    _git(repo, 'add', '-f', 'docs', 'scripts', '.gitignore')
    _git(repo, 'commit', '-q', '-m', 'base')
    path = 'docs/reports/modules/alpha/index.html'
    observations = {
        'source_revision': _git(repo, 'rev-parse', 'HEAD').stdout.strip(),
        'observed_at': '2026-12-25T00:00:00Z', 'scope_roots': ['docs/reports'],
        'revision_history': [{'revision': '0', 'date': '2026-12-25', 'change': 'Synthetic.'}],
        'reports': [{
            'id': 'alpha', 'report_path': path, 'generator_path': None, 'test_paths': [],
            'capability': 'Synthetic', 'evidence_status': 'UNKNOWN', 'qualification': 'UNKNOWN',
            'evidence_refs': [], 'criterion': 'None reviewed.', 'observation': 'Synthetic page.',
            'limitations': ['Synthetic.'], 'proposed_card_link': None,
            'source_digests': {path: hashlib.sha256(page.read_bytes()).hexdigest()}}],
    }
    _rebuild(repo, observations)
    _commit_all(repo, 'inventory')
    for slug in ('aaa_first', 'zzz_second'):
        _git(repo, 'checkout', '-q', '-b', slug, 'main')
        _add_report(repo, slug, observations)
    _git(repo, 'checkout', '-q', 'main')
    for slug in ('aaa_first', 'zzz_second'):
        merged = _git(repo, 'merge', '--no-ff', '-q', '-m', f'merge {slug}', slug, check=False)
        assert merged.returncode == 0, merged.stdout + merged.stderr
    committed = {name: (repo / 'docs/audits' / name).read_bytes()
                 for name in ('capability-report-inventory.json', 'capability-report-inventory.html')}
    _rebuild(repo, observations)
    for name, data in committed.items():
        assert (repo / 'docs/audits' / name).read_bytes() == data, name
    full = inv.build_inventory(repo, observations)
    assert full['generated']['discovered_report_count'] == 3
    assert full['generated']['unreviewed_report_count'] == 2
    saved = json.loads(committed['capability-report-inventory.json'])
    assert 'discovered_report_count' not in saved['generated']
