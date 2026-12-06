import ast
import warnings
from pathlib import Path


def test_data_compiles_and_preserves_sample_paths():
    path = (
        Path(__file__).resolve().parents[3]
        / "src/digitalmodel/infrastructure/utils/data.py"
    )
    source = path.read_bytes()
    with warnings.catch_warnings():
        warnings.simplefilter("error", SyntaxWarning)
        warnings.filterwarnings(
            "error", message="invalid escape sequence", category=DeprecationWarning
        )
        compile(source, str(path), "exec")

    sample_paths = [
        ast.literal_eval(node.value)["io"]
        for node in ast.walk(ast.parse(source, filename=str(path)))
        if isinstance(node, ast.Assign)
        and isinstance(node.targets[0], ast.Name)
        and node.targets[0].id.startswith("sample_cfg_format_")
    ]
    expected = "\\".join(("data_manager", "data", "orcaflex", "common.mds"))
    assert sample_paths == [expected] * 12
