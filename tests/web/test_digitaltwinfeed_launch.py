"""The digitaltwinfeed script launch has no debugger and binds loopback (#2453)."""

import ast
from pathlib import Path

import digitalmodel.web



def test_digitaltwinfeed_launch_has_no_debugger_and_binds_loopback():
    app_py = Path(digitalmodel.web.__file__).parent / "digitaltwinfeed" / "app.py"
    calls = [
        node
        for node in ast.walk(ast.parse(app_py.read_text()))
        if isinstance(node, ast.Call)
        and isinstance(node.func, ast.Attribute)
        and node.func.attr == "run"
    ]
    assert len(calls) == 1
    kwargs = {k.arg: ast.literal_eval(k.value) for k in calls[0].keywords}
    assert kwargs == {"host": "127.0.0.1", "debug": False}
