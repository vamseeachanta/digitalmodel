"""UV-workflow router for minimum-curvature directional surveys."""

from __future__ import annotations

import csv
import math
from pathlib import Path
from typing import Any

from digitalmodel.common.validate import finite, positive


REPO_ROOT = Path(__file__).resolve().parents[4]


def router(cfg: dict) -> dict:
    """Read finite real station columns and a positive DLS course length.

    Supply two or more stations with increasing nonnegative measured depths,
    inclination in [0, 180] degrees and finite azimuth. Opposite tangents
    need an intermediate station to determine the plane of curvature.
    """
    settings = cfg.get("wellpath") or {}
    stations = _checked_stations(settings.get("stations"))
    dls_normalization = _positive_float(settings, "dls_normalization", 30.0)

    rows = _minimum_curvature_survey(stations, dls_normalization)
    csv_path = _results_csv_path(cfg, settings)
    _write_results_csv(csv_path, rows)

    max_dls_row = max(rows, key=lambda row: float(row["dls"]))
    cfg["wellpath"] = {
        "points": len(rows),
        "total_depth": float(rows[-1]["md"]),
        "total_tvd": float(rows[-1]["tvd"]),
        "max_dls": float(max_dls_row["dls"]),
        "max_dls_depth": float(max_dls_row["md"]),
        "dls_normalization": dls_normalization,
        "wellpath_csv": _display_path(csv_path),
    }
    return cfg


METHOD = (
    "minimum curvature: a circular arc between successive stations, scaled by the "
    "ratio factor RF = (2/D) tan(D/2) (USGS WRI 83-4275, equations 1 to 5)"
)
LIMITATIONS = (
    "no position uncertainty (error model) is computed",
    "no anti-collision or separation check is made",
    "azimuths are used as given: grid or magnetic corrections are the user's",
)
DOGLEG_180_TOLERANCE_RAD = 1.0e-9


def minimum_curvature_survey(
    stations: list[dict[str, float]],
    *,
    tie_in: dict[str, float] | None = None,
    vertical_section_azimuth_deg: float = 0.0,
    dls_course_length: float = 30.0,
) -> dict[str, Any]:
    """Well path from a directional survey by the minimum-curvature method.

    ``stations`` are mappings with ``measured_depth_m``, ``inclination_deg``
    and ``azimuth_deg``; lengths may be in any one unit (metres or feet), and
    every length in the result is in that unit. The first station is the
    tie-in point; ``tie_in`` gives its ``tvd``, ``north`` and ``east`` (zero
    by default). Dogleg severity is in degrees per ``dls_course_length``
    (30 m by default). Vertical section is the horizontal position projected
    on ``vertical_section_azimuth_deg``.

    Raises ``ValueError`` for fewer than two stations, a measured depth that
    does not increase, an inclination outside 0 to 180 degrees, or a dogleg
    of 180 degrees between two stations (the ratio factor is unbounded).
    """
    checked = _checked_stations(stations)
    tie = _checked_tie_in(tie_in)
    vs_azimuth = _finite(vertical_section_azimuth_deg, "vertical_section_azimuth_deg")
    course = _finite(dls_course_length, "dls_course_length")
    if course <= 0.0:
        raise ValueError("wellpath dls_course_length must be positive")

    rows = _minimum_curvature_survey(checked, course, tie_in=tie)
    cos_vs = math.cos(math.radians(vs_azimuth))
    sin_vs = math.sin(math.radians(vs_azimuth))
    for row in rows:
        row["vertical_section"] = row["north"] * cos_vs + row["east"] * sin_vs
    max_row = max(rows, key=lambda row: row["dls"])
    last = rows[-1]
    return {
        "stations": rows,
        "max_dls": max_row["dls"],
        "max_dls_depth": max_row["md"],
        "total_tvd": last["tvd"],
        "horizontal_displacement": math.hypot(
            last["north"] - tie["north"], last["east"] - tie["east"]
        ),
        "dls_course_length": course,
        "vertical_section_azimuth_deg": vs_azimuth,
        "method": METHOD,
        "limitations": list(LIMITATIONS),
    }


def _checked_stations(stations: Any) -> list[dict[str, float]]:
    if not isinstance(stations, list) or len(stations) < 2:
        raise ValueError("wellpath needs at least two survey stations")
    checked = _stations({"stations": stations})
    for index, (previous, current) in enumerate(zip(checked, checked[1:]), start=1):
        # pi - D = 2 asin(|t1 + t2| / 2) for unit tangents t1, t2: exact near
        # 180 degrees, where acos of the rounded cosine is not.
        t1, t2 = _tangent(previous), _tangent(current)
        gap = 2.0 * math.asin(min(1.0, 0.5 * math.dist(t1, tuple(-c for c in t2))))
        if gap <= DOGLEG_180_TOLERANCE_RAD:
            raise ValueError(
                f"wellpath dogleg of 180 degrees between stations {index - 1} and {index}: "
                "the minimum-curvature ratio factor is unbounded"
            )
    return checked


def _tangent(station: dict[str, float]) -> tuple[float, float, float]:
    inc = math.radians(station["inclination_deg"])
    azi = math.radians(station["azimuth_deg"])
    return (math.sin(inc) * math.cos(azi), math.sin(inc) * math.sin(azi), math.cos(inc))


def _checked_tie_in(tie_in: dict[str, float] | None) -> dict[str, float]:
    tie = {"tvd": 0.0, "north": 0.0, "east": 0.0}
    for key in tie:
        if tie_in is not None and tie_in.get(key) is not None:
            tie[key] = _finite(tie_in[key], f"tie_in.{key}")
    return tie


def _finite(value: Any, name: str) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"wellpath {name} must be finite")
    return value


def _minimum_curvature_survey(
    stations: list[dict[str, float]],
    dls_normalization: float,
    tie_in: dict[str, float] | None = None,
) -> list[dict[str, float]]:
    tie = tie_in or {"tvd": 0.0, "north": 0.0, "east": 0.0}
    tvd, north, east = tie["tvd"], tie["north"], tie["east"]
    rows = [
        {
            "md": stations[0]["measured_depth_m"],
            "inc": stations[0]["inclination_deg"],
            "azi": stations[0]["azimuth_deg"],
            "tvd": tvd,
            "north": north,
            "east": east,
            "dls": 0.0,
        }
    ]

    for previous, current in zip(stations, stations[1:]):
        delta_md = current["measured_depth_m"] - previous["measured_depth_m"]
        inc_1 = math.radians(previous["inclination_deg"])
        inc_2 = math.radians(current["inclination_deg"])
        azi_1 = math.radians(previous["azimuth_deg"])
        azi_2 = math.radians(current["azimuth_deg"])

        dogleg = _dogleg_angle(inc_1, inc_2, azi_1, azi_2)
        ratio_factor = _ratio_factor(dogleg)
        tvd += (
            delta_md
            * 0.5
            * (math.cos(inc_1) + math.cos(inc_2))
            * ratio_factor
        )
        north += (
            delta_md
            * 0.5
            * (
                math.sin(inc_1) * math.cos(azi_1)
                + math.sin(inc_2) * math.cos(azi_2)
            )
            * ratio_factor
        )
        east += (
            delta_md
            * 0.5
            * (
                math.sin(inc_1) * math.sin(azi_1)
                + math.sin(inc_2) * math.sin(azi_2)
            )
            * ratio_factor
        )

        rows.append(
            {
                "md": current["measured_depth_m"],
                "inc": current["inclination_deg"],
                "azi": current["azimuth_deg"],
                "tvd": tvd,
                "north": north,
                "east": east,
                "dls": math.degrees(dogleg) * dls_normalization / delta_md,
            }
        )
    return rows


def _dogleg_angle(
    inc_1: float,
    inc_2: float,
    azi_1: float,
    azi_2: float,
) -> float:
    cosine = (
        math.sin(inc_1) * math.sin(inc_2) * math.cos(azi_2 - azi_1)
        + math.cos(inc_1) * math.cos(inc_2)
    )
    if cosine > -0.5:
        return math.acos(max(-1.0, min(1.0, cosine)))
    # Beyond 120 degrees acos of the rounded cosine loses the gap to pi, which
    # the ratio factor magnifies; D = 2 atan2(|t2 - t1|, |t2 + t1|) keeps it.
    t1 = _unit_tangent(inc_1, azi_1)
    t2 = _unit_tangent(inc_2, azi_2)
    return 2.0 * math.atan2(math.dist(t1, t2), math.dist(t1, tuple(-c for c in t2)))


def _unit_tangent(inc: float, azi: float) -> tuple[float, float, float]:
    return (math.sin(inc) * math.cos(azi), math.sin(inc) * math.sin(azi), math.cos(inc))


def _ratio_factor(dogleg: float) -> float:
    if abs(dogleg) <= 1.0e-12:
        return 1.0
    return (2.0 / dogleg) * math.tan(dogleg / 2.0)


def _stations(settings: dict[str, Any]) -> list[dict[str, float]]:
    raw_stations = settings.get("stations")
    if not isinstance(raw_stations, list) or not raw_stations:
        raise ValueError("wellpath stations must be a non-empty list")

    stations = []
    for index, station in enumerate(raw_stations):
        if not isinstance(station, dict):
            raise ValueError(f"wellpath stations[{index}] must be a mapping")
        stations.append(
            {
                "measured_depth_m": _required_float(
                    station, "measured_depth_m", f"stations[{index}]"
                ),
                "inclination_deg": _required_float(
                    station, "inclination_deg", f"stations[{index}]"
                ),
                "azimuth_deg": _required_float(
                    station, "azimuth_deg", f"stations[{index}]"
                ),
            }
        )

    previous_md = None
    for index, station in enumerate(stations):
        measured_depth = station["measured_depth_m"]
        inclination = station["inclination_deg"]
        if measured_depth < 0.0:
            raise ValueError(f"wellpath stations[{index}].measured_depth_m must be >= 0")
        if previous_md is not None and measured_depth <= previous_md:
            raise ValueError("wellpath measured_depth_m values must be increasing")
        if not 0.0 <= inclination <= 180.0:
            raise ValueError(
                f"wellpath stations[{index}].inclination_deg must be between 0 and 180"
            )
        previous_md = measured_depth
    return stations


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    stem = _input_stem(cfg)
    return output_dir / f"{stem}_wellpath.csv"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "wellpath"))


def _write_results_csv(path: Path, rows: list[dict[str, float]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(
            stream, fieldnames=["md", "inc", "azi", "tvd", "north", "east", "dls"]
        )
        writer.writeheader()
        writer.writerows(rows)


def _required_float(source: dict[str, Any], name: str, context: str) -> float:
    """Require a finite real station coordinate or angle."""
    try:
        return finite(f"wellpath {context}.{name}", source.get(name))
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive_float(settings: dict[str, Any], name: str, default: float) -> float:
    """Read a finite positive real setting, defaulting only when omitted."""
    try:
        return positive(f"wellpath {name}", settings.get(name, default))
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)

