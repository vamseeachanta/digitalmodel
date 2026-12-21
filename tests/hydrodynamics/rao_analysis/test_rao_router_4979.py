"""#4979 PS-20: the RAO router does not report work it did not do."""

import pytest


def test_unknown_rao_operation_is_refused():
    from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

    with pytest.raises(ValueError, match="unknown RAO analysis operation 'bogus'"):
        RAOAnalysis().router({"operation": "bogus"})


def test_missing_rao_file_is_refused(tmp_path):
    from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

    cfg = {
        "rao_plot": {"displacement": {"flag": True}},
        "Files": [{"Name": str(tmp_path / "absent.yml"), "Label": "absent"}],
    }
    with pytest.raises(FileNotFoundError, match="absent.yml"):
        RAOAnalysis().read_orcaflex_displacement_raos(cfg)


@pytest.mark.parametrize(
    "name",
    [
        "check_amplitudes",
        "check_phases",
        "check_locations",
        "check_definitions",
        "check_units",
    ],
)
def test_rao_checks_do_not_pass_without_data(name):
    """The checks now run (#36); without RAO data they still refuse instead of passing."""
    from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

    with pytest.raises((TypeError, ValueError)):
        getattr(RAOAnalysis(), name)({})
