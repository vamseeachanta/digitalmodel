"""YAML dumpers that never write anchors or aliases.

PyYAML writes an object that appears twice in the data once, with an anchor
(``&id001``), and refers back to it with an alias (``*id001``). The OrcaFlex and
OrcaWave YAML readers do not accept anchors and aliases, so every file that goes
to another program is written with one of the dumpers below.

These are subclasses. The setting applies only where the dumper is passed, never
to ``yaml.SafeDumper`` or ``yaml.Dumper`` themselves. Changing those classes in
place alters every ``yaml.safe_dump`` in the program once the changing module is
imported (assetutilities #250).
"""

from __future__ import annotations

from typing import Any

import yaml


class NoAliasMixin:
    """Representer mix-in: write every repeated object in full."""

    def ignore_aliases(self, data: Any) -> bool:
        return True


class NoAliasDumper(NoAliasMixin, yaml.Dumper):
    """``yaml.Dumper`` (the default of ``yaml.dump``) without anchors or aliases."""


class NoAliasSafeDumper(NoAliasMixin, yaml.SafeDumper):
    """``yaml.SafeDumper`` (used by ``yaml.safe_dump``) without anchors or aliases."""


def no_alias_dump(data: Any, stream: Any = None, **kwargs: Any) -> Any:
    """``yaml.dump`` with :class:`NoAliasDumper`; returns text when ``stream`` is None."""
    return yaml.dump(data, stream, Dumper=NoAliasDumper, **kwargs)


def no_alias_safe_dump(data: Any, stream: Any = None, **kwargs: Any) -> Any:
    """``yaml.safe_dump`` with :class:`NoAliasSafeDumper`; returns text when ``stream`` is None."""
    return yaml.dump(data, stream, Dumper=NoAliasSafeDumper, **kwargs)
