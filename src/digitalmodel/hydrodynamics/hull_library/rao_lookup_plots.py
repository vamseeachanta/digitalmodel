"""
ABOUTME: Plotly graph generation for RAO lookup results — Phase 4 of WRK-043.

Provides client-facing interactive figures for inspecting and comparing
hull RAO data stored in a RAODatabase. Plots require nonempty, finite frequency
and heading vectors with six finite nonnegative amplitudes per grid point.
Declared rad/m and deg/m rotations display in deg/m. Undeclared rotations
retain their raw values and cannot share a rotation axis with declared data.

Functions
---------
per_hull_rao_plot(entry)
    Six-subplot figure showing RAO amplitude vs frequency for all DOFs,
    at all available wave heading directions.

comparison_plot(entries)
    Overlaid RAO curves for multiple hull variants (heave DOF by default,
    with hover info showing hull parameters).

parameter_sweep_plot(entries, param_name, dof)
    A single figure showing how RAO changes with a swept parameter.

export_html(fig, path)
    Write an interactive HTML file.

export_png(fig, path)
    Write a static PNG (requires kaleido).
"""

from __future__ import annotations

from pathlib import Path
from typing import TYPE_CHECKING

import numpy as np

from digitalmodel.common.validate import finite, finite_values, in_range, non_negative_values

if TYPE_CHECKING:
    import plotly.graph_objects as go


# ---------------------------------------------------------------------------
# DOF metadata
# ---------------------------------------------------------------------------

_DOF_NAMES = ["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"]
_UNDECLARED = "not stated in source"

# Default heading index to use when a single heading is plotted
_DEFAULT_DIR_IDX = 0


# ---------------------------------------------------------------------------
# Public figures
# ---------------------------------------------------------------------------


def _rotation_unit(entry: "RAODatabaseEntry") -> str | None:
    """Read explicit RAO declarations only. Fixture basis is a storage convention."""
    units = (
        getattr(entry.rao_data, "rotation_unit", None),
        entry.metadata.get("rotation_unit"),
        entry.metadata.get("orcawave_source", {}).get("rotation_unit"),
    )
    declared = {unit for unit in units if unit is not None}
    if len(declared) > 1 or not declared.issubset({"rad/m", "deg/m"}):
        raise ValueError("Unsupported or conflicting rotation units")
    return next(iter(declared), None)


def _plot_arrays(entry: "RAODatabaseEntry") -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """Return finite frequency and heading axes and nonnegative six-motion amplitudes.

    Convert declared radians to degrees without modifying the stored responses.
    """
    rao = entry.rao_data
    frequencies = finite_values("frequencies", rao.frequencies)
    directions = finite_values("directions", rao.directions)
    amplitudes = non_negative_values("amplitudes", rao.amplitudes)
    if frequencies.ndim != 1 or directions.ndim != 1 or not frequencies.size or not directions.size:
        raise ValueError("RAO frequencies and directions must be nonempty vectors")
    if amplitudes.shape != (frequencies.size, directions.size, 6):
        raise ValueError("Expected six amplitudes per frequency and direction")
    if _rotation_unit(entry) == "rad/m":
        amplitudes = amplitudes.copy()
        amplitudes[:, :, 3:] = np.rad2deg(amplitudes[:, :, 3:])
    return frequencies, directions, amplitudes


def _same_rotation_basis(entries: list["RAODatabaseEntry"]) -> str:
    """Return the shared display unit for declared or wholly undeclared entries."""
    units = {_rotation_unit(entry) for entry in entries}
    if None in units and len(units) > 1:
        raise ValueError(
            "Rotation units are declared for some entries only; "
            "their rotation RAOs cannot share an axis"
        )
    return _UNDECLARED if None in units else "deg/m"


def per_hull_rao_plot(entry: "RAODatabaseEntry") -> "go.Figure":
    """Return a 6-subplot figure of RAO amplitudes for all DOFs.

    Each subplot shows amplitude vs frequency (rad/s) for every wave
    heading direction present in the RAOData.  The variation ID is used
    as the figure title.

    Parameters
    ----------
    entry:
        A ``RAODatabaseEntry`` containing RAOData.

    Returns
    -------
    plotly.graph_objects.Figure
    """
    import plotly.graph_objects as go
    from plotly.subplots import make_subplots

    frequencies, directions, amplitudes = _plot_arrays(entry)
    n_dirs = len(directions)
    rotation_label = _same_rotation_basis([entry])

    fig = make_subplots(
        rows=2,
        cols=3,
        subplot_titles=_DOF_NAMES,
        shared_xaxes=False,
    )

    colors = _direction_colors(n_dirs)

    for dof_idx in range(6):
        row = dof_idx // 3 + 1
        col = dof_idx % 3 + 1

        for dir_idx in range(n_dirs):
            direction = directions[dir_idx]
            amp = amplitudes[:, dir_idx, dof_idx]

            trace = go.Scatter(
                x=frequencies,
                y=amp,
                mode="lines",
                name=f"{direction:g}°",
                line={"color": colors[dir_idx]},
                showlegend=(dof_idx == 0),
                legendgroup=f"dir_{dir_idx}",
                hovertemplate=(
                    f"Dir: {direction:g}°<br>"
                    "Freq: %{x:.3f} rad/s<br>"
                    "Amp: %{y:.4f}<extra></extra>"
                ),
            )
            fig.add_trace(trace, row=row, col=col)

        fig.update_xaxes(title_text="Freq (rad/s)", row=row, col=col)
        fig.update_yaxes(
            title_text="m/m" if dof_idx < 3 else rotation_label, row=row, col=col
        )

    fig.update_layout(
        title_text=f"RAO — {entry.variation_id}",
        height=600,
        legend_title="Heading",
    )
    return fig


def comparison_plot(entries: list["RAODatabaseEntry"]) -> "go.Figure":
    """Return an overlaid RAO comparison figure for multiple hull variants.

    Shows all motions at the first available heading, with heave visible
    by default. Hull parameters must be finite. Rotation declarations
    must be present for all entries or absent for all entries.

    Parameters
    ----------
    entries:
        List of ``RAODatabaseEntry`` objects to compare.

    Returns
    -------
    plotly.graph_objects.Figure
    """
    import plotly.graph_objects as go

    rotation_label = _same_rotation_basis(entries)
    fig = go.Figure()

    for entry in entries:
        frequencies, _, amplitudes = _plot_arrays(entry)
        params_str = ", ".join(
            f"{k}={finite(k, v):.3g}" for k, v in sorted(entry.hull_params.items())
        )

        # Show all DOFs as separate traces, heave highlighted
        for dof_idx in range(6):
            amp = amplitudes[:, _DEFAULT_DIR_IDX, dof_idx]
            unit = "m/m" if dof_idx < 3 else rotation_label
            dof_name = _DOF_NAMES[dof_idx]
            is_heave = dof_idx == 2

            fig.add_trace(
                go.Scatter(
                    x=frequencies,
                    y=amp,
                    mode="lines",
                    name=f"{entry.variation_id} / {dof_name}",
                    visible=True if is_heave else "legendonly",
                    hovertemplate=(
                        f"ID: {entry.variation_id}<br>"
                        f"DOF: {dof_name} ({unit})<br>"
                        f"Params: {params_str}<br>"
                        "Freq: %{x:.3f} rad/s<br>"
                        "Amp: %{y:.4f}<extra></extra>"
                    ),
                )
            )

    fig.update_layout(
        title_text="RAO Comparison",
        xaxis_title="Frequency (rad/s)",
        yaxis_title="Amplitude",
        legend_title="ID / DOF",
    )
    return fig


def parameter_sweep_plot(
    entries: list["RAODatabaseEntry"],
    param_name: str,
    dof: int = 2,
) -> "go.Figure":
    """Return a figure showing RAO variation with a swept parameter.

    Trace colours follow the entry order. The legend shows the parameter
    value when supplied.

    Parameters
    ----------
    entries:
        Ordered list of ``RAODatabaseEntry`` objects (ideally varying
        only the ``param_name`` dimension).
    param_name:
        Nonblank hull parameter key. Supplied values must be finite.
        Missing keys use the variation ID as the legend label.
    dof:
        Integer index (0=surge … 5=yaw). Rotations require a shared basis.

    Returns
    -------
    plotly.graph_objects.Figure
    """
    import plotly.graph_objects as go

    # in_range refuses bool, NaN, None, time and complex values; the type
    # test then refuses a fractional index such as 2.0 or 2.5.
    try:
        in_range("dof", dof, 0, 5)
    except (TypeError, ValueError) as exc:
        raise ValueError("dof must be an integer from 0 through 5") from exc
    if not isinstance(dof, (int, np.integer)):
        raise ValueError("dof must be an integer from 0 through 5")
    dof = int(dof)
    dof_label = _DOF_NAMES[dof]
    if not isinstance(param_name, str) or not param_name.strip():
        raise ValueError("param_name must be a nonblank string")
    unit = "m/m" if dof < 3 else _same_rotation_basis(entries)
    fig = go.Figure()
    colors = _sequential_colors(len(entries))

    for i, entry in enumerate(entries):
        frequencies, _, amplitudes = _plot_arrays(entry)
        amp = amplitudes[:, _DEFAULT_DIR_IDX, dof]
        legend_label = entry.variation_id
        param_hover = ""
        if param_name in entry.hull_params:
            pval = finite(param_name, entry.hull_params[param_name])
            legend_label = f"{param_name}={pval:.3g}"
            param_hover = f"{param_name}: {pval:.4g}<br>"

        fig.add_trace(
            go.Scatter(
                x=frequencies,
                y=amp,
                mode="lines",
                name=legend_label,
                line={"color": colors[i]},
                hovertemplate=(
                    f"ID: {entry.variation_id}<br>{param_hover}"
                    "Freq: %{x:.3f} rad/s<br>"
                    "Amp: %{y:.4f}<extra></extra>"
                ),
            )
        )

    fig.update_layout(
        title_text=f"RAO Sweep — {param_name} / {dof_label}",
        xaxis_title="Frequency (rad/s)",
        yaxis_title=f"{dof_label} Amplitude ({unit})",
        legend_title=param_name,
    )
    return fig


# ---------------------------------------------------------------------------
# Export helpers
# ---------------------------------------------------------------------------


def export_html(fig: "go.Figure", path: str | Path) -> Path:
    """Write an interactive HTML file for the figure.

    Creates parent directories if they do not exist.

    Parameters
    ----------
    fig:
        A plotly Figure object.
    path:
        Destination file path (should end in ``.html``).

    Returns
    -------
    pathlib.Path
        Resolved absolute path of the written file.
    """
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.write_html(str(path), include_plotlyjs="cdn")
    return path.resolve()


def export_png(fig: "go.Figure", path: str | Path,
               width: int = 1200, height: int = 800) -> Path:
    """Write a static PNG image for the figure.

    Requires the ``kaleido`` package to be installed.

    Parameters
    ----------
    fig:
        A plotly Figure object.
    path:
        Destination file path (should end in ``.png``).
    width:
        Image width in pixels.
    height:
        Image height in pixels.

    Returns
    -------
    pathlib.Path
        Resolved absolute path of the written file.

    Raises
    ------
    ImportError
        If ``kaleido`` is not installed.
    """
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.write_image(str(path), width=width, height=height)
    return path.resolve()


# ---------------------------------------------------------------------------
# Private helpers
# ---------------------------------------------------------------------------


def _direction_colors(n: int) -> list[str]:
    """Return n distinct CSS colour strings for heading directions."""
    _palette = [
        "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728",
        "#9467bd", "#8c564b", "#e377c2", "#7f7f7f",
    ]
    if n <= len(_palette):
        return _palette[:n]
    # Repeat palette if more directions than colours
    return [_palette[i % len(_palette)] for i in range(n)]


def _sequential_colors(n: int) -> list[str]:
    """Return n colours from a blue-to-red sequential scale."""
    if n == 0:
        return []
    if n == 1:
        return ["#1f77b4"]
    import colorsys

    colors = []
    for i in range(n):
        # Hue from 0.67 (blue) to 0.0 (red)
        hue = 0.67 * (1.0 - i / (n - 1))
        r, g, b = colorsys.hsv_to_rgb(hue, 0.85, 0.9)
        colors.append(
            f"#{int(r*255):02x}{int(g*255):02x}{int(b*255):02x}"
        )
    return colors


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

__all__ = [
    "per_hull_rao_plot",
    "comparison_plot",
    "parameter_sweep_plot",
    "export_html",
    "export_png",
]
