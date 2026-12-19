"""Safe YAML reading through libyaml, with the results of ``yaml.safe_load``.

PyYAML's pure-Python parser is several times slower than its libyaml binding.
The two give the same data on every YAML file tracked in this repository,
except that libyaml accepts some text the Python parser rejects (a byte-order
mark inside the text). Text with such a mark or a tab, and text libyaml
rejects, therefore goes to the Python parser, so the accepted input and the
error messages do not change.

Not for dumping: the two emitters format some values differently.
"""

from __future__ import annotations

from typing import IO, Any

import yaml

_C_LOADER = getattr(yaml, "CSafeLoader", None)


def _uses_libyaml(text: str | bytes) -> bool:
    if _C_LOADER is None:
        return False
    if isinstance(text, bytes):
        return b"\t" not in text and b"\xef\xbb\xbf" not in text and b"\x00" not in text
    return "\t" not in text and "\ufeff" not in text


def safe_load(stream: str | bytes | IO) -> Any:
    """Return what ``yaml.safe_load(stream)`` returns, or raise what it raises."""
    if isinstance(stream, (str, bytes)):
        text = stream
    else:
        start = stream.tell()
        text = stream.read()
    if _uses_libyaml(text):
        try:
            return yaml.load(text, Loader=_C_LOADER)  # nosec B506 - CSafeLoader
        except yaml.YAMLError:
            pass  # the Python parser decides, with its own message
    if text is not stream:
        stream.seek(start)  # keeps the file name in the error message
    return yaml.safe_load(stream)


def compose_all(text: str | bytes) -> list[yaml.Node | None]:
    """Return the nodes of ``yaml.compose_all(text, Loader=yaml.SafeLoader)``."""
    if _uses_libyaml(text):
        try:
            return list(yaml.compose_all(text, Loader=_C_LOADER))
        except yaml.YAMLError:
            pass
    return list(yaml.compose_all(text, Loader=yaml.SafeLoader))
