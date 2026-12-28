"""Strict, provenance-bearing BHA records (physical quantities stay as received)."""
from __future__ import annotations

import math
from typing import Literal

import pint
from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

from digitalmodel.common import validate

# In drilling, one barrel is 42 US gal (SLB Energy Glossary). Define the
# underlying unit so Pint resolves plurals and conversion targets identically.
UNITS = pint.UnitRegistry()
UNITS.define('barrel = oil_barrel = bbl = Bbl = BBL = BBLS')
DataClass = Literal['STANDARD-NOMINAL', 'VENDOR-PUBLISHED', 'REAL-EXTERNAL',
                    'SYNTHETIC-EXAMPLE', 'CLIENT-PRIVATE']
COMPONENT_TYPES = {
    'bit': 'Bit', 'drill_collar': 'DrillCollar', 'nm_drill_collar': 'DrillCollar',
    'pony_collar': 'DrillCollar', 'hwdp': 'HeavyWeightDrillPipe',
    'drill_pipe': 'DrillPipe', 'jar': 'Jar', 'mwd': 'Mwd',
    'stabilizer': 'Stabilizer', 'rss': 'SteerableRotaryTool',
    **dict.fromkeys(('bit_sub', 'float_sub', 'motor', 'lwd', 'roller_reamer',
                     'hole_opener', 'crossover_sub', 'accelerator', 'shock_sub',
                     'circulating_sub', 'other'), 'Other'),
}


class StrictModel(BaseModel):
    model_config = ConfigDict(extra='forbid', strict=True)


class Quantity(StrictModel):
    """A finite real magnitude with its original catalogue unit and provenance."""

    value: float
    unit: str = Field(min_length=1)
    source_key: str = Field(min_length=1)
    basis: Literal['published', 'computed', 'assumed']
    as_published: str = Field(min_length=1, pattern=r'\S')
    as_published_on: str = Field(min_length=1, pattern=r'\S')
    formula: str | None = None

    @field_validator('value', mode='before')
    @classmethod
    def finite_value(cls, value: object) -> float:
        """Check the real scalar before Pydantic can cast a NumPy bool or complex."""
        try:
            return validate.finite('value', value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_validator(mode='after')
    def check_basis_and_unit(self):
        if self.basis == 'computed' and not self.formula:
            raise ValueError('computed quantity needs formula')
        self.to(self.unit)
        return self

    def to(self, unit: str) -> float:
        """Convert a finite magnitude between complete, compatible BHA unit strings."""
        # Use the shared syntax check before Pint drops comments or commas.
        # The catalogue's oilfield aliases belong to this registry only.
        for expression in (self.unit, unit):
            if (not isinstance(expression, str) or not expression.strip()
                    or len(expression) > validate._MAX_UNIT_LENGTH
                    or not validate._whole_unit_expression(expression)):
                raise ValueError('expected a complete unit expression')
        value = validate.finite('value', self.value)
        result = UNITS.Quantity(value, self.unit).to(unit)
        return validate.finite('converted value', result.magnitude)


def physical(value: Quantity, unit: str, *, zero: bool = False) -> float:
    result = value.to(unit)
    if not math.isfinite(result) or result < 0 or (not zero and result == 0):
        raise ValueError('physical quantity outside positive range')
    return result


class Source(StrictModel):
    key: str
    type: Literal['standard', 'vendor', 'open-data', 'open-code', 'book', 'synthetic']
    title: str
    publisher: str
    edition: str
    locator: str
    url: str | None = None
    terms: str
    checked: str


class Connection(StrictModel):
    label: str = Field(pattern=r'^(?:NC46|NC50)$')
    gender: Literal['pin', 'box']


class Component(StrictModel):
    component_id: str
    type: str
    data_class: DataClass
    source_key: str
    od: Quantity
    id: Quantity
    od_max: Quantity
    length: Quantity
    weight_per_length: Quantity
    top_connection: Connection
    bottom_connection: Connection | None = None
    blade_od: Quantity | None = None
    blade_length: Quantity | None = None
    blade_bottom_to_component_bottom: Quantity | None = None
    role: Literal['near_bit', 'string'] | None = None

    @model_validator(mode='after')
    def geometry(self):
        if self.type not in COMPONENT_TYPES:
            raise ValueError('unknown component type')
        od = physical(self.od, 'm')
        tubular = self.type in ('drill_pipe', 'hwdp', 'drill_collar', 'nm_drill_collar', 'pony_collar')
        bore = physical(self.id, 'm', zero=not tubular)
        if bore >= od or math.isclose(bore, od, rel_tol=1e-12):
            raise ValueError('bore must be less than OD')
        if physical(self.od_max, 'm') < od:
            raise ValueError('maximum OD below body OD')
        physical(self.length, 'm')
        physical(self.weight_per_length, 'N/m')
        for name in ('blade_od', 'blade_length', 'blade_bottom_to_component_bottom'):
            if (q := getattr(self, name)) is not None:
                physical(q, 'm', zero=name.endswith('bottom'))
        if (self.blade_length is None) != (self.blade_bottom_to_component_bottom is None):
            raise ValueError('blade length and offset must be provided together')
        if self.blade_length and self.blade_bottom_to_component_bottom:
            envelope = self.blade_length.to('m') + self.blade_bottom_to_component_bottom.to('m')
            if envelope > self.length.to('m'):
                raise ValueError('blade envelope exceeds component length')
        if self.type == 'stabilizer' and not self.blade_od:
            raise ValueError('stabilizer needs blade OD')
        if self.blade_od and self.blade_od.to('m') < od:
            raise ValueError('blade OD below body OD')
        if self.type != 'stabilizer' and self.role is not None:
            raise ValueError('stabilizer role on another component')
        return self


class Item(StrictModel):
    pos: int = Field(ge=1)
    component_id: str
    count: int = Field(default=1, ge=1)
    role: Literal['near_bit', 'string', 'nm_spacing', 'crossover'] | None = None
    length_override: Quantity | None = None
    note: str | None = None


class Assembly(StrictModel):
    bha_id: str
    name: str
    data_class: DataClass
    purpose: Literal['pendulum', 'building', 'holding', 'motor', 'rss', 'other']
    hole_size: Quantity
    source_key: str
    checked: str
    mud_weight_basis: Quantity | None = None
    material_density: Quantity | None = None
    planned_wob: Quantity | None = None
    wob_margin: Quantity | None = None
    items: list[Item] = Field(min_length=1)

    @model_validator(mode='after')
    def inputs(self):
        physical(self.hole_size, 'm')
        for name, unit in (('mud_weight_basis', 'kg/m^3'),
                           ('material_density', 'kg/m^3'), ('planned_wob', 'N')):
            if (q := getattr(self, name)) is not None:
                physical(q, unit, zero=name != 'material_density')
        if self.wob_margin:
            if self.wob_margin.unit not in ('dimensionless', '1', '%', 'percent'):
                raise ValueError('margin must be a ratio or percentage')
            if not 0 <= self.wob_margin.to('dimensionless') < 1:
                raise ValueError('margin must be in [0,1)')
        if self.mud_weight_basis and self.material_density:
            if self.mud_weight_basis.to('kg/m^3') >= self.material_density.to('kg/m^3'):
                raise ValueError('mud density must be below material density')
        return self


class Document(StrictModel):
    schema_version: Literal[1]
    sources: list[Source]
    components: list[Component]
    assemblies: list[Assembly]
