"""KinematicResult keeps its time series, summary and chain consistent (#2313).

Hand calculation for the synthetic record: times 0, 1, 2 s and accelerations
0, 1, 1 m/s^2. With no baseline or filter, the trapezoid gives velocity
0, 0.5, 1.5 m/s and displacement 0, 0.25, 1.25 m; the summary has 3 samples,
dt 1 s, duration 2 s and PGA 1 m/s^2.
"""

import copy
import pickle
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.seismic.readers.ascii import AccelerogramRecord
from digitalmodel.seismic.response_spectrum.calculations import (
    KinematicResult,
    compute_kinematics,
)


def _record(acceleration=(0.0, 1.0, 1.0), time=(0.0, 1.0, 2.0)):
    return AccelerogramRecord(
        time_s=np.array(time),
        acceleration_m_s2=np.array(acceleration),
        units="m_s2",
        source_path=Path("synthetic.txt"),
        source_digest="synthetic-digest",
    )


def _result():
    return compute_kinematics(
        _record(), baseline={"method": "none"}, frequency_filter={"enabled": False}
    )


def _parts(result):
    return dict(
        record=result.record,
        timeseries=result.timeseries,
        summary=result.summary,
        processing_chain=result.processing_chain,
        method=result.method,
    )


def test_hand_values():
    result = _result()
    assert result.summary == {
        "npts": 3, "dt_s": 1.0, "duration_s": 2.0,
        "pga_m_s2": 1.0, "pga_g": 1.0 / 9.80665,
    }
    assert result.timeseries["velocity_m_s"].tolist() == [0.0, 0.5, 1.5]
    assert result.timeseries["displacement_m"].tolist() == [0.0, 0.25, 1.25]


def test_writes_to_a_read_frame_do_not_reach_the_result():
    result = _result()
    frame = result.timeseries
    frame.loc[0, "velocity_m_s"] = 99.0
    frame["acceleration_m_s2"].to_numpy()[:] = 99.0
    frame.drop(columns="displacement_m", inplace=True)
    again = result.timeseries
    assert again["velocity_m_s"].tolist() == [0.0, 0.5, 1.5]
    assert again["acceleration_m_s2"].tolist() == [0.0, 1.0, 1.0]
    assert "displacement_m" in again.columns


def test_writes_to_summary_and_chain_do_not_reach_the_result():
    result = _result()
    result.summary["pga_g"] = 99.0
    result.processing_chain[0]["method"] = "tampered"
    result.processing_chain.append({"step": "extra"})
    assert result.summary["pga_g"] == 1.0 / 9.80665
    assert [step["method"] for step in result.processing_chain] == ["none", "none"]


def test_caller_aliases_do_not_reach_the_result():
    parts = _parts(_result())
    frame, summary, chain = parts["timeseries"], parts["summary"], parts["processing_chain"]
    result = KinematicResult(**parts)
    frame.loc[1, "time_s"] = 99.0
    summary["npts"] = 99
    chain[0]["method"] = "tampered"
    assert result.timeseries["time_s"].tolist() == [0.0, 1.0, 2.0]
    assert result.summary["npts"] == 3
    assert result.processing_chain[0]["method"] == "none"


@pytest.mark.parametrize("key, value", [
    ("pga_g", 99.0), ("npts", 4), ("duration_s", 2.0000000001),
])
def test_summary_that_differs_from_the_record_is_refused(key, value):
    parts = _parts(_result())
    parts["summary"][key] = value
    with pytest.raises(ValueError, match="summary"):
        KinematicResult(**parts)


def test_summary_with_an_extra_or_missing_key_is_refused():
    parts = _parts(_result())
    parts["summary"]["pgv_m_s"] = 1.5
    with pytest.raises(ValueError, match="summary"):
        KinematicResult(**parts)
    parts = _parts(_result())
    del parts["summary"]["pga_g"]
    with pytest.raises(ValueError, match="summary"):
        KinematicResult(**parts)


@pytest.mark.parametrize("column", ["time_s", "acceleration_m_s2"])
def test_record_columns_that_differ_from_the_record_are_refused(column):
    parts = _parts(_result())
    parts["timeseries"].loc[2, column] = 1.5
    with pytest.raises(ValueError, match=column):
        KinematicResult(**parts)


def test_missing_extra_or_short_columns_are_refused():
    parts = _parts(_result())
    parts["timeseries"] = parts["timeseries"].drop(columns="velocity_m_s")
    with pytest.raises(ValueError, match="columns"):
        KinematicResult(**parts)
    parts = _parts(_result())
    parts["timeseries"]["extra"] = 0.0
    with pytest.raises(ValueError, match="columns"):
        KinematicResult(**parts)
    parts = _parts(_result())
    parts["timeseries"] = parts["timeseries"].iloc[:2]
    with pytest.raises(ValueError, match="rows"):
        KinematicResult(**parts)


@pytest.mark.parametrize("bad", [np.nan, np.inf, -np.inf])
@pytest.mark.parametrize("row", [0, 1, 2])
def test_non_finite_cells_are_refused(bad, row):
    parts = _parts(_result())
    parts["timeseries"].loc[row, "velocity_m_s"] = bad
    with pytest.raises(ValueError, match="velocity_m_s must be finite"):
        KinematicResult(**parts)


@pytest.mark.parametrize("bad", [
    1.0, True, 1 + 2j, "1.0", None,
    np.datetime64("2026-01-01"), np.timedelta64(1, "s"),
])
def test_object_columns_are_refused_whatever_they_hold(bad):
    parts = _parts(_result())
    frame = parts["timeseries"].astype({"velocity_m_s": object})
    frame.loc[1, "velocity_m_s"] = bad
    parts["timeseries"] = frame
    with pytest.raises(ValueError, match="velocity_m_s must have an integer or float dtype"):
        KinematicResult(**parts)


@pytest.mark.parametrize("dtype", ["bool", "complex128", "datetime64[ns]", "timedelta64[ns]", "U3"])
def test_non_real_column_dtypes_are_refused(dtype):
    parts = _parts(_result())
    parts["timeseries"]["displacement_m"] = np.zeros(3, dtype=dtype)
    with pytest.raises(ValueError, match="displacement_m must have an integer or float"):
        KinematicResult(**parts)


def test_nan_record_is_refused_by_compute_kinematics():
    record = _record(acceleration=(10.0, np.nan, 10.0), time=(0.0, 0.02, 0.04))
    with pytest.raises(ValueError, match="acceleration_m_s2 must be finite"):
        compute_kinematics(record, baseline={"method": "none"})


def test_numpy_integer_samples_keep_their_dtype():
    record = _record(
        acceleration=np.array([0, 1, 1], dtype=np.int32),
        time=np.array([0, 1, 2], dtype=np.int32),
    )
    result = compute_kinematics(
        record, baseline={"method": "none"}, frequency_filter={"enabled": False}
    )
    assert result.timeseries["acceleration_m_s2"].dtype == np.int32
    assert result.timeseries["velocity_m_s"].tolist() == [0.0, 0.5, 1.5]
    assert result.summary["npts"] == 3


@pytest.mark.parametrize("field, value, match", [
    ("record", "not a record", "record"),
    ("timeseries", {"time_s": [0.0, 1.0, 2.0]}, "DataFrame"),
    ("summary", [("npts", 3)], "summary"),
    ("processing_chain", ({"step": "baseline"},), "processing_chain"),
    ("processing_chain", ["baseline"], "processing_chain"),
    ("method", 1, "method"),
])
def test_wrong_types_are_refused(field, value, match):
    parts = _parts(_result())
    parts[field] = value
    with pytest.raises(TypeError, match=match):
        KinematicResult(**parts)


def test_frame_subclass_is_refused():
    class Frame(pd.DataFrame):
        pass

    parts = _parts(_result())
    parts["timeseries"] = Frame(parts["timeseries"])
    with pytest.raises(TypeError, match="DataFrame"):
        KinematicResult(**parts)


@pytest.mark.parametrize("clone", [
    copy.copy, copy.deepcopy, lambda r: pickle.loads(pickle.dumps(r)),
])
def test_copy_and_pickle_keep_equal_protected_results(clone):
    result = _result()
    cloned = clone(result)
    assert cloned == result
    frame = cloned.timeseries
    frame.loc[0, "velocity_m_s"] = 99.0
    cloned.summary["pga_g"] = 99.0
    assert cloned == result
    assert cloned.timeseries["velocity_m_s"].tolist() == [0.0, 0.5, 1.5]


def test_equality_tracks_every_field():
    result = _result()
    assert result == result
    assert result == _result()
    assert result != "not a result"
    other = _parts(_result())
    other["processing_chain"][0]["method"] = "changed"
    assert result != KinematicResult(**other)
    other = _parts(_result())
    other["method"] = "other"
    assert result != KinematicResult(**other)
    other = _parts(_result())
    other["timeseries"].loc[2, "displacement_m"] = 1.0
    assert result != KinematicResult(**other)


def test_frame_axes_are_independent_on_construction_and_read():
    parts = _parts(_result())
    frame = parts["timeseries"]
    frame.index = pd.Index([10, 20, 30])
    result = KinematicResult(**parts)
    frame.index.to_numpy()[0] = 99
    read = result.timeseries
    read.index.to_numpy()[1] = 88
    names = read.columns.to_numpy()
    names[[4, 5]] = names[[5, 4]]
    assert result.timeseries["velocity_m_s"].tolist() == [0, 0.5, 1.5]
    assert result.timeseries.index.tolist() == [10, 20, 30]


def test_array_processing_metadata_compares_by_value():
    parts = _parts(_result())
    band = np.array([0.5, 4.0])
    parts["processing_chain"] = [{"band_hz": band}]
    result = KinematicResult(**parts)
    assert result == copy.copy(result)
    band[1] = 5.0
    assert result != KinematicResult(**parts)


@pytest.mark.parametrize("stale", [True, False])
def test_legacy_dictionary_pickle_validates_and_detaches(monkeypatch, stale):
    import copyreg

    result = _result()
    state = _parts(result)
    if stale:
        state["summary"]["pga_m_s2"] = 0.01
    # Reproduce the old default dictionary state and a second reference to its frame.
    with monkeypatch.context() as patch:
        patch.setattr(KinematicResult, "__reduce__",
                      lambda self: (copyreg.__newobj__, (type(self),), state))
        payload = pickle.dumps((result, state["timeseries"]))
    if stale:
        with pytest.raises(ValueError, match="summary"):
            pickle.loads(payload)
    else:
        restored, frame = pickle.loads(payload)
        frame.loc[2, "velocity_m_s"] = 45
        assert restored.timeseries["velocity_m_s"].iloc[-1] == 1.5


@pytest.mark.parametrize("source", ["input", "read", "legacy"])
def test_categorical_labels_stay_with_their_velocity_samples(source):
    parts = _parts(_result())
    frame = parts["timeseries"]
    frame.index = pd.CategoricalIndex(["A", "B", "C"], ordered=True, name="sample")
    if source == "legacy":
        result = object.__new__(KinematicResult)
        result.__setstate__(parts)
    else:
        result = KinematicResult(**parts)
    if source == "read":
        frame = result.timeseries
    labels = frame.index.categories.to_numpy()
    labels[[1, 2]] = labels[[2, 1]]
    saved = result.timeseries
    assert saved.index.ordered and saved.index.name == "sample"
    assert saved.velocity_m_s.to_dict() == {"A": 0.0, "B": 0.5, "C": 1.5}


def test_range_index_does_not_share_cached_values():
    parts = _parts(_result())
    original = parts["timeseries"].index.to_numpy()
    result = KinematicResult(**parts)
    original[0] = 20
    result.timeseries.index.to_numpy()[1] = 30
    assert result.timeseries.index.to_numpy().tolist() == [0, 1, 2]
