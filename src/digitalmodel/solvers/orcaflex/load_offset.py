"""Load-offset curves of a moored vessel from a grid of static positions.

The vessel is held at each offset in each direction, statics are solved, and the
loads of the connected lines are summed. One table per direction gives the
restoring force, the vertical force, the yaw moment and the highest line tension
with the line's name. A position whose statics fail is a row marked ``failed``;
it is never left out.

Two solvers share the runner:

``OrcaFlexStatics``
    Moves the vessel in a loaded OrcaFlex model. Needs a licence.
``CatenaryStatics``
    Elastic catenaries on a flat, frictionless seabed, built from the typed
    ``mooring`` section. Needs no licence, so it gives the curve to compare with.

Units are m, kN and degrees. Directions are global, anticlockwise from X.

Command line::

    python -m digitalmodel.solvers.orcaflex.load_offset spec.yml \\
        --directions 0 45 90 --offsets 0 10 20 --output curves/
"""

from __future__ import annotations

import argparse
import csv
import math
from collections.abc import Iterable, Sequence
from dataclasses import asdict, dataclass, fields
from pathlib import Path
from typing import Any, Protocol

from digitalmodel.common.validate import finite_values

__all__ = [
    "CaseRow", "CatenaryStatics", "LineLoad", "LoadOffsetResult", "OffsetGrid",
    "OrcaFlexStatics", "StaticsFailed", "run_load_offset", "write_case_models",
]

Vector = tuple[float, float, float]


class StaticsFailed(RuntimeError):
    """Statics did not converge at one position."""


@dataclass(frozen=True)
class LineLoad:
    """Load of one line end on the vessel.

    Attributes:
        line: Line name.
        point: Global position of the line end (m).
        force: Global force the line applies to the vessel (kN).
        max_tension: Highest effective tension along the line (kN).
    """

    line: str
    point: Vector
    force: Vector
    max_tension: float
    moment_z: float = 0.0  # Global end couple on the vessel (kN m)


class StaticsSolver(Protocol):
    """Solves the mooring with the vessel held at one position."""

    origin: Vector

    def solve(self, x: float, y: float) -> Sequence[LineLoad]:
        """Return the line loads, or raise ``StaticsFailed``."""


@dataclass(frozen=True)
class OffsetGrid:
    """Directions (deg) and offsets (m) to solve; offsets start at zero."""

    directions: tuple[float, ...]
    offsets: tuple[float, ...]

    def __post_init__(self) -> None:
        for name in ("directions", "offsets"):
            raw = getattr(self, name)
            if isinstance(raw, (str, bytes)) or not isinstance(raw, Iterable):
                raise ValueError(f"{name} requires a sequence of numbers")
            values = finite_values(name, tuple(raw))
            if values.ndim != 1 or not values.size:
                raise ValueError(f"{name} must be one-dimensional and not empty")
            object.__setattr__(self, name, tuple(values.tolist()))
        if len({d % 360.0 for d in self.directions}) != len(self.directions):
            raise ValueError("directions must not repeat")
        if self.offsets[0] != 0.0 or list(self.offsets) != sorted(set(self.offsets)):
            raise ValueError("offsets must start at 0 and increase")

    def position(self, origin: Vector, direction: float, offset: float) -> tuple[float, float]:
        """Global X and Y of the vessel at one grid point."""
        angle = math.radians(direction)
        return (
            round(origin[0] + offset * math.cos(angle), 9) + 0.0,
            round(origin[1] + offset * math.sin(angle), 9) + 0.0,
        )


@dataclass(frozen=True)
class CaseRow:
    """One row of a load-offset table; loads are None when statics failed.

    ``restoring_force`` is positive when the mooring pulls the vessel back along
    the offset direction. ``side_force`` acts 90 degrees anticlockwise from it.
    The yaw moment is about the vessel origin at its offset position.
    """

    direction_deg: float
    offset_m: float
    x_m: float
    y_m: float
    status: str
    restoring_force_kn: float | None = None
    side_force_kn: float | None = None
    horizontal_force_kn: float | None = None
    force_direction_deg: float | None = None
    vertical_force_kn: float | None = None
    yaw_moment_knm: float | None = None
    worst_line: str | None = None
    worst_tension_kn: float | None = None
    message: str = ""


@dataclass(frozen=True)
class LoadOffsetResult:
    """All rows of a load-offset run, in grid order."""

    vessel: str
    rows: tuple[CaseRow, ...]

    @property
    def failed(self) -> tuple[CaseRow, ...]:
        """Rows whose statics failed."""
        return tuple(r for r in self.rows if r.status != "ok")

    def table(self, direction: float) -> tuple[CaseRow, ...]:
        """Rows of one direction, by offset."""
        rows = tuple(r for r in self.rows if r.direction_deg == direction)
        if not rows:
            raise KeyError(f"no rows for direction {direction:g}")
        return rows

    def stiffness(self, direction: float) -> float:
        """Restoring stiffness over the first offset step (kN/m)."""
        rows = self.table(direction)
        if len(rows) < 2 or any(r.status != "ok" for r in rows[:2]):
            raise ValueError(
                f"direction {direction:g}: the first two offsets must be solved"
            )
        return (rows[1].restoring_force_kn - rows[0].restoring_force_kn) / (
            rows[1].offset_m - rows[0].offset_m)

    def write(self, folder: Path) -> list[Path]:
        """Write one CSV file per direction and return the paths."""
        folder = Path(folder)
        folder.mkdir(parents=True, exist_ok=True)
        paths = []
        for direction in dict.fromkeys(r.direction_deg for r in self.rows):
            path = folder / f"load_offset_{_label(direction)}deg.csv"
            with open(path, "w", encoding="utf-8", newline="") as handle:
                writer = csv.DictWriter(
                    handle, [f.name for f in fields(CaseRow)], lineterminator="\n")
                writer.writeheader()
                for row in self.table(direction):
                    writer.writerow({
                        # Adding zero turns a rounded -0.0 into 0.0.
                        k: f"{round(v, 3) + 0.0:.3f}" if isinstance(v, float) else v
                        for k, v in asdict(row).items()
                    })
            paths.append(path)
        return paths


def run_load_offset(solver: StaticsSolver, grid: OffsetGrid, vessel: str) -> LoadOffsetResult:
    """Solve every grid point and tabulate the loads.

    The position without offset is shared by all directions and solved once.
    Only ``StaticsFailed`` marks a row as failed. Any other error is a fault in
    the model or the set-up, and stops the run.
    """
    solved: dict[tuple[float, float], Sequence[LineLoad] | StaticsFailed] = {}
    rows = []
    for direction in grid.directions:
        for offset in grid.offsets:
            x, y = grid.position(solver.origin, direction, offset)
            if (x, y) not in solved:
                try:
                    solved[x, y] = _checked(solver.solve(x, y))
                except StaticsFailed as error:
                    solved[x, y] = error
            loads = solved[x, y]
            if isinstance(loads, StaticsFailed):
                message = " ".join(str(loads).split()) or "statics failed"
                rows.append(CaseRow(direction, offset, x, y, "failed", message=message))
            else:
                rows.append(_summarise(direction, offset, x, y, loads))
    return LoadOffsetResult(vessel=vessel, rows=tuple(rows))


def _checked(loads: Sequence[LineLoad]) -> Sequence[LineLoad]:
    if not loads:
        raise ValueError("no line is connected to the vessel")
    for load in loads:
        if not all(map(math.isfinite, (*load.point, *load.force, load.max_tension, load.moment_z))):
            raise StaticsFailed(f"line {load.line!r} has a result that is not a number")
    return loads


def _summarise(
    direction: float, offset: float, x: float, y: float, loads: Sequence[LineLoad]
) -> CaseRow:
    fx, fy, fz = (math.fsum(load.force[i] for load in loads) for i in range(3))
    yaw = math.fsum(
        (load.point[0] - x) * load.force[1] - (load.point[1] - y) * load.force[0]
        + load.moment_z
        for load in loads
    )
    cosine, sine = math.cos(math.radians(direction)), math.sin(math.radians(direction))
    worst = max(loads, key=lambda load: load.max_tension)
    horizontal = math.hypot(fx, fy)
    # A balanced mooring has no force direction; do not report roundoff as one.
    balanced = horizontal <= 1e-6 * worst.max_tension
    return CaseRow(
        direction_deg=direction, offset_m=offset, x_m=x, y_m=y, status="ok",
        restoring_force_kn=-(fx * cosine + fy * sine),
        side_force_kn=-fx * sine + fy * cosine,
        horizontal_force_kn=horizontal,
        force_direction_deg=(
            None if balanced else math.degrees(math.atan2(fy, fx)) % 360.0),
        vertical_force_kn=fz, yaw_moment_knm=yaw,
        worst_line=worst.line, worst_tension_kn=worst.max_tension,
    )


# ------------------------------------------------------------ case models
def write_case_models(
    base_model: Path, vessel: str, origin: Vector, grid: OffsetGrid, folder: Path
) -> list[Path]:
    """Write one OrcaFlex variation model per position, for a batch run.

    Each file loads ``base_model`` and changes only the vessel position, holding
    the vessel there in statics. The position without offset is written once.
    """
    from .modular_generator.writers.basefile import write_variation_model

    paths: dict[tuple[float, float], Path] = {}
    for direction in grid.directions:
        for offset in grid.offsets:
            x, y = grid.position(origin, direction, offset)
            if (x, y) in paths:
                continue
            name = (f"case_{_label(direction)}deg_{_label(offset)}m" if offset
                    else "case_no_offset")
            paths[x, y] = write_variation_model(
                base_model,
                {"Vessels": {vessel: {
                    "IncludedInStatics": "None",
                    "InitialPosition": [x, y, origin[2]],
                }}},
                Path(folder) / f"{name}.yml",
            )
    return list(paths.values())


def _label(value: float) -> str:
    """Sortable file label: 5 -> 005, 22.5 -> 022p5, -90 -> m090."""
    whole, _, part = f"{abs(value):g}".partition(".")
    return f"{'m' if value < 0 else ''}{whole:0>3}{'p' + part if part else ''}"


# ---------------------------------------------------------------- OrcaFlex
class OrcaFlexStatics:
    """Statics of an OrcaFlex model with the vessel held at each position.

    Args:
        model: A loaded ``OrcFxAPI.Model``.
        vessel: Name of the vessel to move.
        api: The ``OrcFxAPI`` module.
        hosts: Objects whose line ends load the vessel. Give the turret or
            buoy names when lines do not connect to the vessel itself; those
            objects must move with the vessel.

    OrcaFlex reports the load on the A side of a point from the B side. At end A
    that is the load of the line on its parent, and at end B the reverse (help,
    "Line results: End loads"), so end B loads change sign here.
    """

    def __init__(self, model: Any, vessel: str, api: Any, hosts: Iterable[str] | None = None):
        if model.general.UnitsSystem != "SI":
            raise ValueError("load offsets require SI model units (m, kN)")
        self._model, self._api = model, api
        self._vessel = model[vessel]
        hosts = {name.casefold() for name in (hosts or (vessel,))}
        objects = list(model.objects)
        self._ends = [
            (obj, end) for obj in objects if obj.type == api.ObjectType.Line
            for end, parent in (("A", obj.EndAConnection), ("B", obj.EndBConnection))
            if parent.casefold() in hosts
        ]
        if not self._ends:
            raise ValueError(
                f"no line is connected to {sorted(hosts)}; name the turret or buoy "
                "that holds the lines in hosts"
            )
        # Protected-line results alone omit the stiffener reaction.
        stiffeners = {obj.Name.casefold() for obj in objects
                      if obj.type == api.ObjectType.StiffenerType}
        if stiffeners and any(name.casefold() in stiffeners
                              for line, _ in self._ends for name in line.AttachmentType):
            raise ValueError("attached stiffeners require combined end loads")
        others = [
            obj.Name for obj in objects if obj.type in (api.ObjectType.Winch, api.ObjectType.Link)
            and any(str(c).casefold() in hosts for c in obj.Connection)
        ]
        if others:
            # Their loads would be missing from the sum without any sign of it.
            raise ValueError(
                f"winches or links on the vessel are not supported: {others}; "
                "connect the lines directly"
            )
        self._vessel.IncludedInStatics = "None"
        self.origin = (self._vessel.InitialX, self._vessel.InitialY, self._vessel.InitialZ)

    def solve(self, x: float, y: float) -> list[LineLoad]:
        """Move the vessel, solve statics and read the line end loads."""
        self._model.Reset()
        self._vessel.InitialX, self._vessel.InitialY = x, y
        try:
            self._model.CalculateStatics()
        except self._api.DLLError as error:
            if error.status != self._api.StatusCode.StaticsFailed:
                raise   # a licence or data fault is not a failed position
            raise StaticsFailed(error.errorString) from error
        loads = []
        for line, end in self._ends:
            at, sign = (
                (self._api.oeEndA, 1.0) if end == "A" else (self._api.oeEndB, -1.0))
            profile = line.RangeGraph("Effective tension").Mean
            if not len(profile) or not all(map(math.isfinite, profile)):
                raise StaticsFailed(f"line {line.Name!r} has invalid effective tension")
            loads.append(LineLoad(
                line=line.Name,
                point=tuple(float(line.StaticResult(n, at)) for n in ("X", "Y", "Z")),
                force=tuple(
                    sign * float(line.StaticResult(f"End G{axis} force", at))
                    for axis in "XYZ"
                ),
                moment_z=sign * float(line.StaticResult("End GZ moment", at)),
                max_tension=float(max(profile)),
            ))
        return loads


# ---------------------------------------------------------------- catenary
class CatenaryStatics:
    """Elastic catenary mooring from a typed spec, without a licence.

    Each leg must have one segment and connect straight to the vessel. The
    seabed is flat at the anchor level and has no friction, and there is no
    current, so compare with an OrcaFlex run in still water.
    """

    def __init__(self, spec: Any, vessel: str):
        from .modular_generator.routers.mooring_router import MooringRouter

        if spec.mooring is None or spec.generic is None:
            raise ValueError("the spec needs a mooring section and a generic host vessel")
        host = next((v for v in spec.generic.vessels if v.name == vessel), None)
        if host is None or host.initial_position is None:
            raise ValueError(f"no vessel {vessel!r} with an initial_position in generic")
        if any(host.properties.get("Orientation", (0, 0, 0))) or host.properties.get(
                "InitialHeading"):
            raise ValueError("the catenary solver needs the vessel at zero heading")
        self.origin = tuple(float(v) for v in host.initial_position)

        types = {
            t["name"]: t["properties"]
            for t in MooringRouter().route(spec.mooring)["line_types"]
        }
        density = spec.environment.water.density
        self._legs = []
        for line in spec.mooring.lines:
            if (len(line.segments) != 1 or line.attachments or line.pretension is not None
                    or line.fairlead.vessel != vessel):
                raise ValueError(
                    f"leg {line.name!r}: the catenary solver needs one segment, no "
                    f"attachments, no pretension winch and a fairlead on {vessel!r}"
                )
            segment = line.segments[0]
            data = types[MooringRouter._linetype_name(segment)]
            displaced = density * math.pi * data["OD"] ** 2 / 4.0
            weight = (data["MassPerUnitLength"] - displaced) * 9.80665
            if weight <= 0:
                raise ValueError(f"leg {line.name!r} floats; a catenary needs weight")
            self._legs.append(
                (line.name, line.anchor.position, line.fairlead.position,
                 segment.length, weight, data["EA"]))

    def solve(self, x: float, y: float) -> list[LineLoad]:
        """Solve every leg with the vessel at global ``x``, ``y``."""
        return [self._leg(x, y, *leg) for leg in self._legs]

    def _leg(self, x: float, y: float, name: str, anchor: Sequence[float],
             fairlead: Sequence[float], length: float, weight: float, ea: float) -> LineLoad:
        from digitalmodel.floating_wind.fowt_static_checks import (
            catenary_endpoint, solve_catenary,
        )

        point = (x + fairlead[0], y + fairlead[1], self.origin[2] + fairlead[2])
        dx, dy = anchor[0] - point[0], anchor[1] - point[1]
        span, rise = math.hypot(dx, dy), point[2] - anchor[2]
        if span + rise <= length:
            raise StaticsFailed(
                f"{name} is slack: {length:g} m of line for a span of {span:.1f} m")
        try:
            # The kernel works in N and takes forces of that size as a guess.
            h, v = solve_catenary(span, rise, length, weight * 1e3, ea * 1e3)
            reached = catenary_endpoint(h, v, length, weight * 1e3, ea * 1e3)
        except (RuntimeError, OverflowError, ZeroDivisionError, ValueError) as error:
            # catenary_endpoint refuses a non-positive tension (#5364); the
            # line is then reported as failed, not passed.
            raise StaticsFailed(f"{name}: {error}") from error
        if math.dist(reached, (span, rise)) > 1e-6 * length:
            raise StaticsFailed(f"{name}: catenary does not reach the fairlead")
        h, v = h / 1e3, v / 1e3
        return LineLoad(
            line=name, point=point,
            force=(h * dx / span, h * dy / span, -v),
            max_tension=math.hypot(h, v),   # the fairlead is the highest point
        )


# ------------------------------------------------------------ command line
def main(argv: Sequence[str] | None = None) -> int:
    """Run the command line; return 1 if any position failed."""
    parser = argparse.ArgumentParser(
        prog="load_offset", description="Load-offset curves of a moored vessel.")
    parser.add_argument("model", type=Path, help="typed spec (catenary) or OrcaFlex model")
    parser.add_argument("--vessel", help="vessel name; optional if a spec has only one")
    parser.add_argument("--directions", type=float, nargs="+", required=True, metavar="DEG")
    parser.add_argument("--offsets", type=float, nargs="+", required=True, metavar="M",
                        help="offsets in m, starting at 0")
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--engine", choices=("catenary", "orcaflex"), default="catenary",
                        help="orcaflex uses a licence")
    parser.add_argument("--hosts", nargs="+",
                        help="objects that hold the lines, if not the vessel (orcaflex)")
    args = parser.parse_args(argv)
    grid = OffsetGrid(tuple(args.directions), tuple(args.offsets))

    if args.engine == "orcaflex":
        if not args.vessel:
            parser.error("--engine orcaflex needs --vessel")
        import OrcFxAPI as api

        vessel = args.vessel
        solver: StaticsSolver = OrcaFlexStatics(
            api.Model(str(args.model.resolve())), vessel, api, args.hosts)
    else:
        from .modular_generator.schema import ProjectInputSpec
        from .yaml_utils import load_yaml_document

        spec = ProjectInputSpec(**load_yaml_document(args.model))
        names = [v.name for v in spec.generic.vessels] if spec.generic else []
        if not args.vessel and len(names) != 1:
            parser.error(f"choose --vessel from {names}")
        vessel = args.vessel or names[0]
        solver = CatenaryStatics(spec, vessel)

    result = run_load_offset(solver, grid, vessel)
    for path in result.write(args.output):
        print(path)
    for row in result.failed:
        print(f"FAILED {row.direction_deg:g} deg, {row.offset_m:g} m: {row.message}")
    print(f"{len(result.rows) - len(result.failed)} of {len(result.rows)} positions solved")
    return 1 if result.failed else 0


if __name__ == "__main__":
    raise SystemExit(main())
