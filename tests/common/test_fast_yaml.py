"""fast_yaml must be indistinguishable from PyYAML's pure-Python safe loader."""

import io

import pytest
import yaml

from digitalmodel.common import fast_yaml

TEXTS = {
    "orcaflex": "%YAML 1.1\n---\nGeneral:\n  UnitsSystem: SI\n  Stage: [8, 16]\n  Flag: Yes\n  Tilde: ~\n",
    "scalars": "a: 1e3\nb: 1.0e+3\nc: 0o17\nd: 017\ne: 2024-01-02\ng: '1'\nh: |\n  x\n  y\n",
    "anchors": "base: &b {x: 1}\nuse:\n  <<: *b\n  y: 2\n",
    "duplicate keys": "a: 1\na: 2\n",
    "empty": "",
    "leading byte-order mark": "\ufeffa: 1\n",
    "byte-order mark inside": "a: 1\n\ufeff\nb: 2\n",
    "tab indent": "a:\n\tb: 1\n",
    "tab after value": "a: 1\t# note\n",
    "unclosed": "a: [1, 2\n",
    "unknown tag": "a: !unknown 1\n",
    "bare tag": "a: !\n",
    "question mark in a flow sequence": "a: [a?b]\n",
    "question mark in an open flow sequence": "a: [1, 2\n  ? 3, 4]\n",
    "question mark after a quoted bracket": "a: [']'\n  ? 3]\n",
    "comment against a block header": "a: |#\n  x\n",
    "comment against a folded header": "a: >-#\n  x\n",
    "comment against a directive": "%YAML 1.1# note\n---\na: 1\n",
    "OrcaFlex key and quoted text": "a:\n  ? Connection, x\n  : - [! 'Knot, 1', 2]\n",
    "two documents": "a: 1\n---\nb: 2\n",
    "question mark and bracket in a comment": "a: 1  # why? [2, 3]\nb: [4, 5]  # {6}\n",
    "question mark and brackets in a quoted script": 'a: "if x[0]: {\\n  ok? }"\nb: [1]\n',
    "question mark after a closed flow sequence": "a: [1]\n? b\n: {c: 2}\n",
    "question mark in a later flow sequence": "\u00e9: [1]  # ?\nb: [\u00e9?c]\n",
    "question mark in a flow key": "{a?b: 1}: 2\n",
    "question mark in an anchored flow sequence": "a: &x [b?c]\nd: *x\n",
    "recursive alias": "a: &x\n  - *x\n  - b  # ? [\n",
    "two documents with question marks": "a: 1  # ? [\n---\nb: 2\n",
}


def outcome(load, stream):
    try:
        value = load(stream)
        return repr(value) if "..." in repr(value) else value  # == does not end on a recursive value
    except Exception as error:  # noqa: BLE001 - the error itself is compared
        return type(error), str(error)


@pytest.mark.parametrize("text", TEXTS.values(), ids=TEXTS.keys())
def test_same_data_or_same_error(text, tmp_path):
    assert outcome(fast_yaml.safe_load, text) == outcome(yaml.safe_load, text)
    raw = text.encode()
    assert outcome(fast_yaml.safe_load, raw) == outcome(yaml.safe_load, raw)
    assert outcome(fast_yaml.safe_load, io.StringIO(text)) == outcome(yaml.safe_load, io.StringIO(text))
    path = tmp_path / "model.yml"
    path.write_text(text, encoding="utf-8")
    with path.open(encoding="utf-8") as ours, path.open(encoding="utf-8") as theirs:
        assert outcome(fast_yaml.safe_load, ours) == outcome(yaml.safe_load, theirs)


@pytest.mark.parametrize("text", TEXTS.values(), ids=TEXTS.keys())
def test_same_documents_or_same_error(text):
    def reference(stream):
        return list(yaml.safe_load_all(stream))

    assert outcome(fast_yaml.safe_load_all, text) == outcome(reference, text)
    assert outcome(fast_yaml.safe_load_all, text.encode()) == outcome(reference, text.encode())


def test_libyaml_is_used_when_available(monkeypatch):
    if not yaml.__with_libyaml__:
        pytest.skip("PyYAML built without libyaml")
    monkeypatch.setattr(yaml, "safe_load", lambda stream: pytest.fail("Python parser used"))
    monkeypatch.setattr(yaml, "safe_load_all", lambda stream: pytest.fail("Python parser used"))
    assert fast_yaml.safe_load("a: 1") == {"a": 1}
    assert fast_yaml.safe_load_all("a: 1\n---\nb: 2\n") == [{"a": 1}, {"b": 2}]
    assert fast_yaml.safe_load("a:\n  ? Connection, x\n  : - [1, 2]\n") == {"a": {"Connection, x": [[1, 2]]}}
    assert fast_yaml.safe_load("a: [1]  # why? [\n") == {"a": [1]}
    assert fast_yaml.safe_load_all("a: [1]  # why? [\n") == [{"a": [1]}]


class BlankKeepingLoader(yaml.SafeLoader):
    """A safe loader with one more constructor, as OrcaFlexLoader has."""


BlankKeepingLoader.add_constructor(
    "tag:yaml.org,2002:null", lambda loader, node: "" if loader.construct_scalar(node) == "" else None)


@pytest.mark.parametrize("text", [*TEXTS.values(), "a:\nb: ~\nc: null\n", "a:  # ? [\nb: ~\n"])
def test_same_data_with_a_safe_loader_subclass(text):
    def reference(stream):
        return yaml.load(stream, Loader=BlankKeepingLoader)  # nosec B506 - a SafeLoader subclass

    def ours(stream):
        return fast_yaml.safe_load(stream, BlankKeepingLoader)

    # repr: a recursive value cannot be compared with ==
    assert repr(outcome(ours, text)) == repr(outcome(reference, text))
    assert fast_yaml.safe_load("a:\n") == {"a": None}, "the plain safe loader keeps its own constructors"


def shape(node):
    if isinstance(node, yaml.MappingNode):
        return node.tag, [(shape(key), shape(value)) for key, value in node.value]
    if isinstance(node, yaml.SequenceNode):
        return node.tag, [shape(item) for item in node.value]
    return None if node is None else (node.tag, node.value)


@pytest.mark.parametrize("text", TEXTS.values(), ids=TEXTS.keys())
def test_same_nodes_or_same_error(text):
    def ours(stream):
        return [shape(node) for node in fast_yaml.compose_all(stream)]

    def reference(stream):
        return [shape(node) for node in yaml.compose_all(stream, Loader=yaml.SafeLoader)]

    assert outcome(ours, text) == outcome(reference, text)
    assert outcome(ours, text.encode()) == outcome(reference, text.encode())
