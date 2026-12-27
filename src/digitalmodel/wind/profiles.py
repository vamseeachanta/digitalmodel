"""Power-law and log-law height profiles with the exponent or roughness sourced.

The profile equations reuse :mod:`digitalmodel.wind_energy.atmosphere`::

    power law  U(z) = U(z_ref) * (z / z_ref) ** alpha
    log law    U(z) = U(z_ref) * ln(z / z0) / ln(z_ref / z0)

The code-specific number (``alpha`` or ``z0``) is a plain input or a
:class:`~digitalmodel.wind.sources.SourcedValue` from the register. Register
entries that hold a table (terrain -> value) are selected with ``item``.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.wind.sources import Source, SourcedValue, as_number
from digitalmodel.wind_energy.atmosphere import log_law, power_law


def _resolve(value: float | SourcedValue, item: str | None, name: str) -> tuple[float, Source | None]:
    if isinstance(value, SourcedValue):
        raw = value.require()
        if isinstance(raw, dict):
            if item is None:
                raise ValueError(f"{value.key} is a table; choose one of {sorted(raw)} with item=")
            if item not in raw:
                raise KeyError(f"{value.key}: no entry {item!r}; entries are {sorted(raw)}")
            raw = raw[item]
        return as_number(raw, name), value.source
    return as_number(value, name), None


@dataclass(frozen=True)
class PowerLawProfile:
    name: str
    alpha: float
    source: Source | None = None

    @classmethod
    def from_value(cls, name: str, alpha: float | SourcedValue, item: str | None = None) -> "PowerLawProfile":
        number, source = _resolve(alpha, item, "alpha")
        return cls(name=name, alpha=number, source=source)

    def speed(self, u_ref: float, z_ref: float, z: float) -> float:
        return float(power_law(u_ref, z_ref, z, self.alpha))


@dataclass(frozen=True)
class LogLawProfile:
    name: str
    z0: float
    source: Source | None = None

    @classmethod
    def from_value(cls, name: str, z0: float | SourcedValue, item: str | None = None) -> "LogLawProfile":
        number, source = _resolve(z0, item, "z0")
        return cls(name=name, z0=number, source=source)

    def speed(self, u_ref: float, z_ref: float, z: float) -> float:
        return float(log_law(u_ref, z_ref, z, self.z0))


Profile = PowerLawProfile | LogLawProfile
