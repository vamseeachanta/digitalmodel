"""A stand-in for a solved OrcaFlex model: it returns only the results a test gave it.

A result name, line end or arc length the test did not provide raises ``KeyError``, so a test
also checks which channel the code under test reads. Values are in OrcaFlex units (kN, kPa, m, deg).
"""

from __future__ import annotations

from types import SimpleNamespace


class ObjectType:
    RayleighDampingCoefficients = "Rayleigh damping"


class FakeOfx:
    """The few OrcFxAPI names the readers use; each extra becomes a plain, comparable value."""

    oeEndA, oeEndB, pnStaticState, rpOuter = "A", "B", "static state", "outer"
    ObjectType = ObjectType

    @staticmethod
    def oeArcLength(x):
        return ("arc", round(float(x), 6))

    @staticmethod
    def oeWinch(i):
        return ("winch", i)

    @staticmethod
    def oeVessel(point):
        return ("vessel", tuple(point))

    @staticmethod
    def oeLine(**kw):
        return kw

    @staticmethod
    def Period(n):
        return ("period", n)

    @staticmethod
    def SpecifiedPeriod(start, stop):
        return ("span", start, stop)

    @staticmethod
    def arSpecifiedArclengths(lo, hi):
        return (lo, hi)

    @staticmethod
    def ModalAnalysisSpecification(**kw):
        return kw

    @staticmethod
    def Modes(model, spec):
        return model.modes


OFX = FakeOfx()


def _pick(table, name, extra):
    value = table[name]
    if callable(value):
        return value(extra)
    return value[extra] if isinstance(value, dict) else value


class FakeObject:
    """``static``, ``history`` and ``ranges`` map a result name to a value, to {extra: value} or to a function
    of the extra. A range graph is (arc lengths, values) or (arc lengths, minima, maxima)."""

    def __init__(self, name, type_name="Line", *, static=None, history=None, ranges=None, data=None, **attributes):
        self.name, self.typeName = name, type_name
        self._static, self._history, self._ranges, self._data = static or {}, history or {}, ranges or {}, data or {}
        self.periods = []
        for key, value in attributes.items():
            setattr(self, key, value)

    def StaticResult(self, name, extra=None):
        return _pick(self._static, name, extra)

    def TimeHistory(self, name, period, extra=None):
        self.periods.append(period)
        return _pick(self._history, name, extra)

    def RangeGraph(self, name, period, extra=None, arclengthRange=None):
        self.periods.append(period)
        x, lo, *hi = _pick(self._ranges, name, extra)
        hi = hi[0] if hi else lo
        a, b = arclengthRange or (min(x), max(x))
        keep = [i for i, v in enumerate(x) if a <= v <= b]
        return SimpleNamespace(X=[x[i] for i in keep], Mean=[lo[i] for i in keep], Min=[lo[i] for i in keep],
                               Max=[hi[i] for i in keep])

    def GetData(self, name, index):
        value = self._data[name]
        return value[index] if isinstance(value, list) else value

    def SetData(self, name, index, value):
        self._data[name][index] = value

    def GetDataRowCount(self, name):
        return len(self._data[name])


class FakeModel:
    def __init__(self, *objects, times=(0.0, 1.0, 2.0, 3.0), stop_time=3.0, modes=None, **general):
        self.objects = list(objects)
        self.general = SimpleNamespace(**general)
        self.simulationStopTime, self.modes, self._times = stop_time, modes, list(times)

    def __getitem__(self, name):
        for o in self.objects:
            if o.name == name:
                return o
        raise KeyError(name)

    def SampleTimes(self, period):
        return self._times

    def CreateObject(self, type_name, name):
        self.objects.append(FakeObject(name, type_name))
        return self.objects[-1]


LOADS = {"Effective tension": 100.0, "Wall tension": 120.0, "x bend moment": 3.0, "y bend moment": -4.0,
         "Bend moment": 5.0, "x shear force": 6.0, "y shear force": 7.0, "Internal pressure": 800.0,
         "External pressure": 90.0}
LOAD_KEYS = {"te": 100.0, "tw": 120.0, "mx": 3.0, "my": -4.0, "m": 5.0, "sx": 6.0, "sy": 7.0, "pi": 800.0, "po": 90.0}
