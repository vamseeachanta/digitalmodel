"""Visualization module for mooring analysis."""

from typing import Optional


class Visualizer:
    """Plots for mooring analysis results (not implemented).

    The plot methods drew empty, titled axes and saved them, whatever data they
    were given, so a blank picture read as an analysis that found nothing
    (#1630). They refuse, and write no file, until the plots are implemented.
    """

    _NOT_IMPLEMENTED = (
        "Visualizer.{} is not implemented and writes no figure; see issue #1630."
    )

    def __init__(self, dpi: int = 150):
        """Initialize visualizer.

        Args:
            dpi: DPI for saved figures
        """
        self.dpi = dpi

    def plot_pretension_convergence(self, metrics, save_path: Optional[str] = None):
        """Plot pretension convergence (raises NotImplementedError)."""
        raise NotImplementedError(
            self._NOT_IMPLEMENTED.format("plot_pretension_convergence"))

    def plot_stiffness_matrix(self, matrix, save_path: Optional[str] = None):
        """Plot a stiffness matrix (raises NotImplementedError)."""
        raise NotImplementedError(self._NOT_IMPLEMENTED.format("plot_stiffness_matrix"))

    def plot_fender_utilization(self, metrics, save_path: Optional[str] = None):
        """Plot fender utilization (raises NotImplementedError)."""
        raise NotImplementedError(self._NOT_IMPLEMENTED.format("plot_fender_utilization"))
