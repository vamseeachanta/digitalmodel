"""Review finding 4: an identifier cleanup must not change numeric data.

A JSON file re-serialised during the C11 cleanup changed two floats in their
last digit (``...212`` became ``...213``), and two timing artefacts were
rewritten by a test run. ``scripts/legal/check_numeric_text.py`` compares the
numeric tokens of each changed data file between two refs and fails on any
difference, so a redaction commit can prove it only touched text.
"""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
SCRIPT = REPO / "scripts" / "legal" / "check_numeric_text.py"

_GIT_BINDINGS = ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE")


def _env():
    return {k: v for k, v in os.environ.items() if k not in _GIT_BINDINGS}


def _git(repo: Path, *args: str) -> str:
    out = subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, env=_env()
    )
    assert out.returncode == 0, out.stderr
    return out.stdout.strip()


@pytest.fixture()
def repo(tmp_path):
    r = tmp_path / "r"
    r.mkdir()
    _git(r, "init", "-q")
    _git(r, "config", "user.email", "t@example.com")
    _git(r, "config", "user.name", "t")
    _git(r, "config", "core.autocrlf", "false")
    return r


def _commit(repo: Path, files: dict[str, str]) -> str:
    for name, text in files.items():
        p = repo / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text, encoding="utf-8", newline="\n")
    _git(repo, "add", "-A")
    _git(repo, "commit", "-q", "-m", "c")
    return _git(repo, "rev-parse", "HEAD")


def _run(repo: Path, *args: str):
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=repo,
        capture_output=True,
        text=True,
        env=_env(),
    )


def test_a_float_repr_change_fails(repo):
    base = _commit(repo, {"a.json": '{"x": [106.06601717798212, 2]}\n'})
    head = _commit(repo, {"a.json": '{"x": [106.06601717798213, 2]}\n'})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout
    assert "a.json" in out.stdout


def test_a_text_only_change_passes(repo):
    base = _commit(repo, {"m.yml": "# File: old/place/x.yml\nname: alpha\nL: 12.5\n"})
    head = _commit(repo, {"m.yml": "# File: new/x.yml\nname: vessel-a\nL: 12.5\n"})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout


def test_a_number_inside_a_redacted_path_is_not_data(repo):
    bs = "\\"
    old = "Include: " + "Q:" + bs + "9999 job" + bs + "run3.yml\nL: 1.5\n"
    base = _commit(repo, {"m.yml": old})
    head = _commit(repo, {"m.yml": "Include: <redacted>" + bs + "run.yml\nL: 1.5\n"})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout


def test_a_csv_value_change_fails(repo):
    base = _commit(repo, {"d.csv": "a,b\n1,2.25\n"})
    head = _commit(repo, {"d.csv": "a,b\n1,2.5\n"})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout


def test_removed_integers_can_be_allowed_for_a_redaction(repo):
    base = _commit(repo, {"c.json": '{"crane": "Lifter 5000", "swl": 12.5}\n'})
    head = _commit(repo, {"c.json": '{"crane": "Crane-A", "swl": 12.5}\n'})
    assert _run(repo, base, head).returncode == 1
    out = _run(repo, base, head, "--allow-removed-integers")
    assert out.returncode == 0, out.stdout


def test_allowing_removed_integers_still_catches_a_changed_float(repo):
    base = _commit(repo, {"c.json": '{"crane": "Lifter 5000", "swl": 12.5}\n'})
    head = _commit(repo, {"c.json": '{"crane": "Crane-A", "swl": 12.6}\n'})
    out = _run(repo, base, head, "--allow-removed-integers")
    assert out.returncode == 1, out.stdout


# Review r2 finding 1: a multiset of tokens loses which field a number
# belongs to, skips renamed files, excuses a deleted field as a "removed
# integer" and reads YAML's 12_000 as 1.


def test_swapped_json_values_fail(repo):
    base = _commit(repo, {"s.json": '{"x": 1, "y": 2}\n'})
    head = _commit(repo, {"s.json": '{"x": 2, "y": 1}\n'})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout
    assert "s.json" in out.stdout


def test_swapped_yaml_values_fail(repo):
    base = _commit(repo, {"s.yml": "x: 1.5\ny: 2.5\n"})
    head = _commit(repo, {"s.yml": "x: 2.5\ny: 1.5\n"})
    assert _run(repo, base, head).returncode == 1


def test_swapped_csv_cells_fail(repo):
    base = _commit(repo, {"s.csv": "a,b\n1,2\n3,4\n"})
    head = _commit(repo, {"s.csv": "a,b\n3,4\n1,2\n"})
    assert _run(repo, base, head).returncode == 1


def test_reordered_json_keys_with_the_same_values_pass(repo):
    base = _commit(repo, {"s.json": '{"x": 1, "y": 2.5}\n'})
    head = _commit(repo, {"s.json": '{"y": 2.5, "x": 1}\n'})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout


def test_a_redacted_key_with_the_same_values_passes_and_is_listed(repo):
    # The cleanup renames objects keyed by a private name (a vessel, a line
    # type). Every number stays at the same place under the new key.
    base = _commit(repo, {"m.yml": "Vessels:\n  zzship:\n    X: 1.5\n    Y: 2\n"})
    head = _commit(repo, {"m.yml": "Vessels:\n  iv02:\n    X: 1.5\n    Y: 2\n"})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout
    assert "renamed key" in out.stdout


def test_a_redacted_key_with_a_changed_value_fails(repo):
    base = _commit(repo, {"m.yml": "Vessels:\n  zzship:\n    X: 1.5\n"})
    head = _commit(repo, {"m.yml": "Vessels:\n  iv02:\n    X: 1.25\n"})
    assert _run(repo, base, head).returncode == 1


def test_keys_swapped_in_place_are_not_a_rename(repo):
    # {"x": 1, "y": 2} -> {"y": 1, "x": 2}: same numbers at the same places,
    # but x changed from 1 to 2. A rename to a name already present is a swap.
    base = _commit(repo, {"s.json": '{"x": 1, "y": 2}\n'})
    head = _commit(repo, {"s.json": '{"y": 1, "x": 2}\n'})
    assert _run(repo, base, head).returncode == 1


@pytest.mark.parametrize(
    "name,before,after",
    [
        ("d.json", '{"x": 10, "y": 20}\n', '{"x": 10}\n'),
        ("d.yml", "x: 10\ny: 20\n", "x: 10\n"),
        ("d.json", '{"x": 10, "ids": [1, 2]}\n', '{"x": 10, "ids": [1]}\n'),
        ("d.csv", "a,b\n1,2\n3,4\n", "a,b\n1,2\n"),
    ],
)
def test_a_deleted_numeric_field_is_never_excused(repo, name, before, after):
    base = _commit(repo, {name: before})
    head = _commit(repo, {name: after})
    out = _run(repo, base, head, "--allow-removed-integers")
    assert out.returncode == 1, out.stdout


def test_a_numeric_value_turned_into_text_is_never_excused(repo):
    base = _commit(repo, {"d.yml": "id: 4711\nL: 2.5\n"})
    head = _commit(repo, {"d.yml": "id: vessel-a\nL: 2.5\n"})
    out = _run(repo, base, head, "--allow-removed-integers")
    assert out.returncode == 1, out.stdout


def test_a_yaml_integer_removed_from_a_string_can_be_allowed(repo):
    base = _commit(repo, {"c.yml": "crane: Lifter 5000\nswl: 12.5\n"})
    head = _commit(repo, {"c.yml": "crane: Crane-A\nswl: 12.5\n"})
    assert _run(repo, base, head).returncode == 1
    out = _run(repo, base, head, "--allow-removed-integers")
    assert out.returncode == 0, out.stdout


def test_a_decimal_removed_from_a_string_is_not_excused(repo):
    base = _commit(repo, {"c.json": '{"note": "draft 12.5 m"}\n'})
    head = _commit(repo, {"c.json": '{"note": "draft"}\n'})
    assert _run(repo, base, head, "--allow-removed-integers").returncode == 1


def _body(value: str) -> str:
    rows = "".join(f'  "k{i}": "text line {i:03d} unchanged",\n' for i in range(20))
    return "{\n" + rows + f'  "v": {value}\n' + "}\n"


def test_a_renamed_file_is_compared(repo):
    base = _commit(repo, {"old/a.json": _body("1.25")})
    (repo / "old" / "a.json").unlink()
    head = _commit(repo, {"new/a.json": _body("1.5")})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout
    assert "new/a.json" in out.stdout


def test_a_pure_rename_passes_and_is_counted(repo):
    base = _commit(repo, {"old/a.json": _body("1.25")})
    (repo / "old" / "a.json").unlink()
    head = _commit(repo, {"new/a.json": _body("1.25")})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout
    assert "1 changed data file" in out.stdout


@pytest.mark.parametrize(
    "before,after,code",
    [
        ("a: 12_000\n", "a: 13_000\n", 1),
        ("a: 12_000\nb: 13_000\n", "a: 13_000\nb: 12_000\n", 1),
        ("a: 12_000\n", "a: 12000\n", 0),
        ("a: 1_000.5\n", "a: 1_000.25\n", 1),
    ],
)
def test_yaml_underscore_numbers_are_read_whole(repo, before, after, code):
    base = _commit(repo, {"u.yml": before})
    head = _commit(repo, {"u.yml": after})
    out = _run(repo, base, head)
    assert out.returncode == code, out.stdout


def test_an_unparseable_yaml_file_is_compared_in_order(repo):
    # A template that is not valid YAML falls back to the ordered token
    # sequence, which still catches a swap.
    base = _commit(repo, {"t.yml": "x: {{ a }} 1.5\ny: {{ b }} 2.5\n"})
    head = _commit(repo, {"t.yml": "x: {{ a }} 2.5\ny: {{ b }} 1.5\n"})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout


def test_files_other_than_data_are_ignored(repo):
    base = _commit(repo, {"n.md": "value 1.0\n"})
    head = _commit(repo, {"n.md": "value 2.0\n"})
    assert _run(repo, base, head).returncode == 0


def test_a_bad_ref_is_an_error(repo):
    _commit(repo, {"a.json": "{}\n"})
    out = _run(repo, "no-such-ref", "HEAD")
    assert out.returncode not in (0, 1)


_H1 = "0a7a15e29ee958e103a12419045a8891e14200c7a611bb767634c67c544c6431"
_H2 = "22255f492c317f6ba7ca473522706496f88cf8500cec55b72e088d2a20179781"
_G1 = "da39a3ee5e6b4b0d3255bfef95601890afd80709"
_G2 = "8882f1a33c0b9e6e5e2a8f1d3a1b0c9d8e7f6a5b"


def _map(sha: str, commit: str, line: int, count: int, version: str) -> str:
    return (
        f"version: '{version}'\n"
        f"extensions:\n  .sha256: {count}\n"
        "families:\n- implementations:\n"
        f"  - line: {line}\n    file_sha256: {sha}\n    body_sha256: {sha}\n"
        f"    source: {commit}\n"
    )


def test_a_change_to_only_content_hashes_passes(repo):
    base = _commit(repo, {"m.yaml": _map(_H1, _G1, 35, 1, "1.2")})
    head = _commit(repo, {"m.yaml": _map(_H2, _G2, 35, 1, "1.2")})
    out = _run(repo, base, head)
    assert out.returncode == 0, out.stdout


@pytest.mark.parametrize(
    "args",
    [(_H1, _G1, 35, 2, "1.2"), (_H1, _G1, 35, 1, "1.3"), (_H1, _G1, 36, 1, "1.2")],
    ids=["count-under-hash-named-key", "version", "line"],
)
def test_a_real_number_change_beside_hashes_still_fails(repo, args):
    base = _commit(repo, {"m.yaml": _map(_H1, _G1, 35, 1, "1.2")})
    head = _commit(repo, {"m.yaml": _map(*args)})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout


def test_a_hash_change_with_a_real_number_change_still_fails(repo):
    base = _commit(repo, {"m.yaml": _map(_H1, _G1, 35, 1, "1.2")})
    head = _commit(repo, {"m.yaml": _map(_H2, _G2, 35, 1, "1.3")})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout
    assert "version" in out.stdout and "sha256" not in out.stdout


# Follow-up to #5851 (review by Codex, 22 Dec 2026): a hash exemption must
# need a recognised digest value, and a numeric string is never a digest.


def _scanner():
    import importlib.util

    spec = importlib.util.spec_from_file_location("check_numeric_text", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _json_diffs(key: str, old: str, new: str) -> list[str]:
    import json

    m = _scanner()

    def scan(value):
        return m.numbers("m.json", json.dumps({key: value}))

    return m.compare(scan(old), scan(new), False)[0]


@pytest.mark.parametrize(
    "key,old,new",
    [
        ("digester_pressure", "1.2 bar", "1.3 bar"),
        (".sha256", "1", "2"),
        ("mass_mg", "1".zfill(40), "2".zfill(40)),
        ("mass_mg", "1".zfill(64), "2".zfill(64)),
        ("mass_mg", "1e3".zfill(40), "2e3".zfill(40)),
        ("load_kN", "1.5E+3", "1.6E+3"),
        ("sha256_count", "1", "2"),
        ("file_sha256", "1.2 bar", "1.3 bar"),
        ("theta_hash", "00001e30", "00002e30"),
    ],
    ids=[
        "digest-substring-in-key",
        "dot-sha256-key",
        "zero-padded-40",
        "zero-padded-64",
        "sci-notation-40-wide",
        "sci-notation",
        "hash-word-not-last",
        "number-under-hash-key",
        "sci-notation-under-hash-key",
    ],
)
def test_a_numeric_string_change_is_never_a_hash(key, old, new):
    assert _json_diffs(key, old, new)


_M1 = "d41d8cd98f00b204e9800998ecf8427e"
_M2 = "9e107d9d372bb6826bd81d3542a419d6"


@pytest.mark.parametrize(
    "key,old,new",
    [
        ("mass_mg", _H1, _H2),
        ("source", _G1, _G2),
        ("source", _G1.upper(), _G2.upper()),
        ("file_sha256", "1".zfill(64), "2".zfill(64)),
        ("sha1", "1".zfill(40), "2".zfill(40)),
        ("MD5", _M1, _M2),
        ("partition_md5", "1".zfill(32), "2".zfill(32)),
        ("checksum", _H1, _H2),
        ("digest", _G1, _G2),
        ("theta_hash", "4f8f1b2cdd3b9a01", "9e1c0d7a2b3f4e56"),
    ],
)
def test_a_recognised_digest_change_passes(key, old, new):
    assert _json_diffs(key, old, new) == []


def test_codex_repro_digester_pressure_fails_through_git(repo):
    base = _commit(repo, {"m.json": '{"digester_pressure": "1.2 bar"}\n'})
    head = _commit(repo, {"m.json": '{"digester_pressure": "1.3 bar"}\n'})
    out = _run(repo, base, head)
    assert out.returncode == 1, out.stdout
