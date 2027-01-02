"""Exercise the five former SI table consumers together after export retirement."""

import subprocess
import sys
from pathlib import Path


def test_grade_consumers_in_fresh_interpreter():
    """Import the checkout with installed dependencies and no pytest module cache."""
    subprocess.run([sys.executable, "-I", __file__], check=True, timeout=45)


if __name__ == "__main__":
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

    from digitalmodel.asset_integrity.pipeline_skill import SMYS_TABLE
    from digitalmodel.data_systems.data_procurement.riser.database_clients.pipe_db_client import (
        PipeSpecificationClient,
    )
    from digitalmodel.orcaflex.riser_config import PIPE_GRADES
    from digitalmodel.structural.analysis.wall_thickness_parametric import API_5L_GRADES
    from digitalmodel.subsea.pipeline.pipeline_pressure import MATERIAL_LIBRARY
    from digitalmodel.materials import smts_mpa, smts_pa, smys_mpa, smys_pa

    # Pin the grade sets so an empty or truncated consumer cannot pass.
    pipe_db = PipeSpecificationClient.API_5L_GRADES
    common = {"X52", "X60", "X65", "X70"}
    assert MATERIAL_LIBRARY.keys() == common
    assert PIPE_GRADES.keys() == common | {"X80"}
    assert SMYS_TABLE.keys() == common | {"X80", "X100"}
    assert pipe_db.keys() == API_5L_GRADES.keys() == common | {"X42", "X80"}

    for grade, strength in SMYS_TABLE.items():
        assert strength == smys_mpa(grade), grade
    for grade, spec in pipe_db.items():
        assert spec["yield_strength"] == smys_mpa(grade), grade
        assert spec["tensile_strength"] == smts_mpa(grade), grade
    for grade, wall in API_5L_GRADES.items():
        assert wall["smys"] == smys_pa(grade), grade
        assert wall["smts"] == smts_pa(grade), grade
    for grade, riser in PIPE_GRADES.items():
        assert riser["smys_mpa"] == smys_mpa(grade), grade
        assert riser["smts_mpa"] == smts_mpa(grade), grade
    for grade, material in MATERIAL_LIBRARY.items():
        assert material.SMYS == smys_mpa(grade), grade
        assert material.SMTS == smts_mpa(grade), grade
