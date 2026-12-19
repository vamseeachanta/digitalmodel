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
    "two documents": "a: 1\n---\nb: 2\n",
}


def outcome(load, stream):
    try:
        return load(stream)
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


def flat(node):
    if node is None:
        return None
    value = node.value
    if isinstance(node, yaml.MappingNode):
        value = [(flat(key), flat(child)) for key, child in value]
    elif isinstance(node, yaml.SequenceNode):
        value = [flat(child) for child in value]
    return node.tag, node.start_mark.line, value


@pytest.mark.parametrize("text", TEXTS.values(), ids=TEXTS.keys())
def test_compose_all_gives_the_same_nodes_and_lines(text):
    def ours(source):
        return [flat(node) for node in fast_yaml.compose_all(source)]

    def python(source):
        return [flat(node) for node in yaml.compose_all(source, Loader=yaml.SafeLoader)]

    assert outcome(ours, text) == outcome(python, text)


def test_libyaml_is_used_when_available(monkeypatch):
    if not yaml.__with_libyaml__:
        pytest.skip("PyYAML built without libyaml")
    monkeypatch.setattr(yaml, "safe_load", lambda stream: pytest.fail("Python parser used"))
    assert fast_yaml.safe_load("a: 1") == {"a": 1}
