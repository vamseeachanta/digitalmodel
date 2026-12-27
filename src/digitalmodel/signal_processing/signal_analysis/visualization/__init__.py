# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Signal visualization module.

``plot_filter_comparison`` returns a Plotly figure with
original and filtered time traces and their one-sided
amplitude spectra. There are no spectrogram or rainflow
histogram plots here.

"""

from .filter_comparison import plot_filter_comparison

__all__ = ["plot_filter_comparison"]
