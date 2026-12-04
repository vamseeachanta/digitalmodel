import pandas as pd
import pytest

from digitalmodel.infrastructure.utils.time_series_components import (
    TimeSeriesComponents as InfrastructureComponents,
)
from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)
from digitalmodel.signal_processing.time_series.time_series_components_bop import (
    TimeSeriesComponents as BopComponents,
)


@pytest.mark.parametrize(
    "component",
    [InfrastructureComponents, TimeSeriesComponents, BopComponents],
    ids=["infrastructure", "signal_processing", "bop"],
)
def test_trapz_single_and_double_integration(component):
    cfg = {"default": {"analysis": {"integration": {"solver": "trapz", "double": True}}}}
    series = component(cfg)
    samples = pd.DataFrame(
        {"time": pd.to_timedelta([0, 0.5, 1], unit="s"), "signal": [2, 4, 8]}
    )

    series.integration_for_df(samples, {"label": "samples"})

    result = series.output_integration_samples
    assert result["single_integration_signal"].tolist() == [0, 1.5, 4.5]
    assert result["double_integration_signal"].tolist() == [0, 0.375, 1.875]
