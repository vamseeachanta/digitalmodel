"""Rebuild the standalone synthetic inspection example for issue #2695."""

import json
from math import sqrt
from pathlib import Path
from string import Template

ROOT = Path(__file__).resolve().parents[2]
PAGE = ROOT / "docs/api/installation/inspection-uncertainty.html"
TEMPLATE = Path(__file__).with_name("inspection_uncertainty.html.template")

# Invented annual observations in mm. Only the first (reference) value is exact.
READINGS = {2020: 12.000, 2021: 11.820, 2022: 11.590, 2023: 11.400, 2024: 11.200}
LIMIT = 10.000
NOISE = 0.100
PRIOR_RATE = 0.300
PRIOR_SD = 0.020
Z = 1.96  # central 95% of a standard normal, rounded
START = min(READINGS)
LAST = max(READINGS)
BASE = READINGS[START]


def forecast(prior: bool) -> dict:
    """Fit loss = rate × time, with or without a Gaussian prior on rate.

    Completing the square in sum((loss - rate*t)^2) / noise^2 gives
    precision sum(t^2) / noise^2. Independent prior precision adds to it.
    The linear-kernel GP has a single random slope, so its band edges
    are straight and the endpoint pairs fully specify the plotted arrays.
    """
    weight = (NOISE / PRIOR_SD) ** 2 if prior else 0.0
    xx = sum((year - START) ** 2 for year in READINGS) + weight
    xy = sum((year - START) * (BASE - mm) for year, mm in READINGS.items())
    rate = (xy + weight * PRIOR_RATE) / xx
    spread = Z * NOISE / sqrt(xx)
    if rate <= spread:
        raise ValueError("The upper edge has no finite future crossing")
    slopes = (rate + spread, rate, rate - spread)
    return {
        "rate_mm_per_year": rate,
        "crossing_years": [START + (BASE - LIMIT) / slope for slope in slopes],
        "forecast_mm": {
            year: [BASE - (year - START) * slope for slope in slopes]
            for year in (LAST, 2034)
        },
    }


def point(year: int, mm: float) -> str:
    """SVG units from the calibration ticks in the page template."""
    return f"{36 + 22 * (year - START)},{26 + 48 * (12 - mm):.3f}"


def fan(model: dict, style: str) -> str:
    """Map years 2020–2034 and thicknesses 8–12 mm onto the SVG axes."""
    series = model["forecast_mm"]

    colour = "#12569a" if style == "line" else "#96361a"
    dash = "none" if style == "line" else "6 3"

    def edge(index: int) -> list[str]:
        return [point(year, values[index]) for year, values in series.items()]

    band = " ".join(edge(0) + edge(2)[::-1])
    mean = " ".join([point(START, BASE), *edge(1)])
    return (
        f'<g class="{style}"><polygon points="{band}" fill="{colour}" fill-opacity=".18"/>'
        f'<polyline points="{mean}" stroke="{colour}" stroke-width="2" fill="none" stroke-dasharray="{dash}"/></g>'
    )


def range_bar(label: str, model: dict, style: str) -> str:
    low, centre, high = model["crossing_years"]
    # Shared 2026–2034 calendar axis, with an independent marker for the mean trend.
    return f"""<div class="{style}">
<strong>{label} · {centre:.2f}</strong> ({low:.2f}–{high:.2f})
<div class="track" aria-hidden="true">
<span style="left:{(low - 2026) * 12.5:.3f}%;width:{(high - low) * 12.5:.3f}%"></span>
<i style="left:{(centre - 2026) * 12.5:.3f}%"></i></div></div>"""


def render() -> str:
    line, gp = forecast(False), forecast(True)
    readings = ", ".join(f"{year} ({mm:.3f})" for year, mm in READINGS.items())
    points = "".join(
        f'<circle transform="translate({point(year, mm)})" r="3.5"/>'
        for year, mm in READINGS.items()
    )
    data = dict(
        synthetic=True,
        readings_mm=READINGS,
        threshold_mm=LIMIT,
        noise_mm=NOISE,
        prior_rate_mm_per_year=PRIOR_RATE,
        prior_sd_mm_per_year=PRIOR_SD,
        z=Z,
        straight_line=line,
        linear_gp=gp,
    )
    return Template(TEMPLATE.read_text(encoding="utf-8")).substitute(
        readings=readings,
        points=points,
        limit=f"{LIMIT:.3f}",
        line=fan(line, "line"),
        gp=fan(gp, "gp"),
        line_bar=range_bar("Straight line", line, "line"),
        gp_bar=range_bar("Linear GP", gp, "gp"),
        first=f"{min(line['crossing_years'][0], gp['crossing_years'][0]):.2f}",
        arrays=json.dumps(data, indent=2, allow_nan=False),
    )


if __name__ == "__main__":
    PAGE.parent.mkdir(parents=True, exist_ok=True)
    PAGE.write_text(render(), encoding="utf-8", newline="\n")
