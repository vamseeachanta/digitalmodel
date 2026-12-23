"""The re-enabled OrcaWave MCP tests run what they claim (#4980, #5816 review).

Sections 1 to 3 (16 cases) cover the first version of #5816; 11 of those
cases failed against it:

1. two coroutine test methods on a plain ``unittest.TestCase`` were never
   awaited, so they passed without running;
2. the full-system test passed on ``callable(...)`` alone, and the live tests
   turned a malformed reply from a connected service into a skip;
3. startup wrote ``test_config.yml`` beside the tests and class teardown
   deleted any file of that name.

Sections 4 to 7 (15 cases) cover the second version (#5816 review, round 2);
12 of those cases failed against it, and the other 3 are pass controls:

4. progress-tracker tests saved empty history over
   ``orcawave_progress_history.json`` in the working directory;
5. the analysis-workflow test passed when the analysis failed;
6. the live tests passed on a status without the server's identity, an
   empty or failed analysis start, and subscribe replies with no session
   state;
7. the tools test passed for a server with no tools.

Section 8 (14 cases) covers the third version (#5816 review, round 3); 10 of
those cases failed against it, 3 are pass controls, and 1 (a monitor on the
wrong port) was already caught:

8. the workflow test passed when only export ran, the live start test passed
   on an explicit error, the error-handling test passed on any container
   holding "status" and "errors", and the monitor test passed with no monitor.

Section 9 (7 cases) covers the fourth version (#5816 review, round 4); 6 of
those cases failed against it, and 1 is a pass control:

9. the dashboard test reached client/serve_dashboard.py's pip installer
   before skipping, the hybrid test passed when the coordinator's coroutine
   was never awaited, and both local workflow tests accepted an analysis ID
   of 7 or blanks.

Section 10 (3 cases) covers the fifth version (#5816 review, round 5); all 3
failed against it:

10. the dashboard test reached the installer when aiohttp_cors was found but
    failed to load, and both execution tests passed when the coordinator
    received no operation.

Section 11 (5 cases) covers the seventh version (#5816 review, round 7); 4
of those cases failed against it, and 1 is a pass control:

11. the monitor test passed on a session_state reply holding only the
    session ID, or a status of [], "impossible" or NaN.
"""

from __future__ import annotations

import importlib.util
import inspect
import json
import sys
import threading
import unittest
from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from unittest.mock import AsyncMock, MagicMock, Mock, patch

import pytest

HERE = Path(__file__).parent
SERVER = "digitalmodel.workflows.mcp_server.orcawave.core.integrated_server"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(f"_honesty_{name}", HERE / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def end_to_end():
    pytest.importorskip("aiohttp")
    pytest.importorskip("websockets")
    return _load("test_end_to_end")


def _run(case: unittest.TestCase) -> unittest.TestResult:
    result = unittest.TestResult()
    case.run(result)
    return result


# -- 1. coroutine tests are awaited ------------------------------------------

@pytest.mark.parametrize("name", ["test_integration", "test_end_to_end"])
def test_no_test_method_is_an_unawaited_coroutine(name):
    if name == "test_end_to_end":
        pytest.importorskip("aiohttp")
        pytest.importorskip("websockets")
    module = _load(name)
    unawaited = [
        f"{cls.__name__}.{attr}"
        for cls in vars(module).values()
        if inspect.isclass(cls) and issubclass(cls, unittest.TestCase)
        and not issubclass(cls, unittest.IsolatedAsyncioTestCase)
        for attr, member in vars(cls).items()
        if attr.startswith("test") and inspect.iscoroutinefunction(member)
    ]
    assert unawaited == []


@pytest.mark.parametrize("method, body", [
    ("test_hybrid_coordinator_execution", "_hybrid_coordinator_execution"),
    ("test_analysis_workflow", "_analysis_workflow"),
])
def test_async_bodies_execute(method, body):
    # The reviewer's mutation: a body that fails must fail the test.
    module = _load("test_integration")
    cls = module.TestOrcaWaveMCPIntegration

    async def fail(self, *args):
        self.fail("ran")

    with patch.object(cls, body, fail):
        result = _run(cls(method))
    assert len(result.failures) == 1 and "ran" in result.failures[0][1]


# -- 2. the system test and the live tests -----------------------------------

def test_smoke_test_fails_without_a_server_class(end_to_end):
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP", lambda: None):
        result = _run(end_to_end.TestSystemIntegration("test_integrated_server_imports"))
    assert not result.wasSuccessful()


def test_full_system_case_is_skipped_explicitly(end_to_end):
    result = _run(end_to_end.TestSystemIntegration("test_full_system_integration"))
    assert len(result.skipped) == 1 and result.wasSuccessful()


@pytest.mark.parametrize("method", [
    "test_02_client_connection", "test_03_api_endpoints",
    "test_04_analysis_workflow", "test_08_websocket_monitoring",
])
def test_live_tests_skip_when_no_server_is_named(end_to_end, method):
    case = end_to_end.TestEndToEnd(method)
    case.mcp_port = case.ws_port = None
    result = _run(case)
    assert len(result.skipped) == 1 and result.wasSuccessful()


class _Reply(BaseHTTPRequestHandler):
    body = b"{}"

    def _send(self):
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(self.body)))
        self.end_headers()
        self.wfile.write(self.body)

    do_GET = do_POST = _send

    def log_message(self, *args):
        pass


@contextmanager
def _serve_http(body: bytes = b"{}"):
    handler = type("_BodyReply", (_Reply,), {"body": body})
    server = ThreadingHTTPServer(("127.0.0.1", 0), handler)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield server.server_address[1]
    finally:
        server.shutdown()
        server.server_close()


@pytest.fixture
def http_server():
    with _serve_http() as port:
        yield port


@pytest.mark.parametrize("method", ["test_03_api_endpoints", "test_04_analysis_workflow"])
def test_malformed_http_reply_fails(end_to_end, http_server, method):
    # The service answers 200 with an empty object: no "server", no "analysis_id".
    case = end_to_end.TestEndToEnd(method)
    case.live_host, case.mcp_port = "127.0.0.1", http_server
    result = _run(case)
    assert len(result.failures) == 1 and not result.skipped


def test_refused_connection_to_a_named_server_is_not_a_skip(end_to_end, http_server):
    # A port with a listener that speaks HTTP, not WebSocket.
    case = end_to_end.TestEndToEnd("test_02_client_connection")
    case.live_host, case.ws_port = "127.0.0.1", http_server
    result = _run(case)
    assert not result.wasSuccessful() and not result.skipped


def test_malformed_websocket_reply_fails(end_to_end):
    from websockets.sync.server import serve

    def handler(ws):
        ws.recv()
        ws.send(json.dumps({"type": "not-pong"}))

    with serve(handler, "127.0.0.1", 0) as server:
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        case = end_to_end.TestEndToEnd("test_02_client_connection")
        case.live_host, case.ws_port = "127.0.0.1", server.socket.getsockname()[1]
        result = _run(case)
        server.shutdown()
    assert len(result.failures) == 1 and not result.skipped


# -- 3. no file is written or deleted ------------------------------------------

def test_startup_writes_no_file(end_to_end):
    case = end_to_end.TestEndToEnd("test_01_server_startup")
    case.test_dir = MagicMock()
    result = _run(case)
    assert result.wasSuccessful() and not result.skipped
    assert case.test_dir.mock_calls == []


def test_class_teardown_deletes_no_file(end_to_end):
    # The reviewer's reproduction: teardown with no startup must not unlink.
    cls = end_to_end.TestEndToEnd
    test_dir = MagicMock()
    (test_dir / "test_config.yml").exists.return_value = True
    test_dir.reset_mock()
    with patch.object(cls, "server_process", None, create=True), \
            patch.object(cls, "dashboard_process", None, create=True), \
            patch.object(cls, "test_dir", test_dir, create=True):
        cls.tearDownClass()
    assert not (test_dir / "test_config.yml").unlink.called


# -- 4. no test overwrites progress history ------------------------------------

@pytest.mark.parametrize("name", ["test_integration", "test_end_to_end"])
def test_suite_leaves_the_working_directory_alone(name, tmp_path, monkeypatch):
    # A history file that does not parse: a tracker run here before the fix
    # fell back to empty history and saved it over this file.
    if name == "test_end_to_end":
        pytest.importorskip("aiohttp")
        pytest.importorskip("websockets")
    for env in ("ORCAWAVE_MCP_PORT", "ORCAWAVE_WS_PORT"):
        monkeypatch.delenv(env, raising=False)
    history = tmp_path / "orcawave_progress_history.json"
    history.write_text("SENTINEL")
    monkeypatch.chdir(tmp_path)

    module = _load(name)
    suite = unittest.defaultTestLoader.loadTestsFromModule(module)
    result = unittest.TestResult()
    suite.run(result)

    assert result.wasSuccessful(), result.failures + result.errors
    assert history.read_text() == "SENTINEL"
    assert sorted(p.name for p in tmp_path.iterdir()) == [history.name]


# -- 5. a failed analysis fails the workflow test ------------------------------

def test_failed_stage_fails_the_analysis_workflow_test():
    # The reviewer's mutation: the first stage raises, the analysis reports
    # status "failed" with the error, and the test must not pass.
    module = _load("test_integration")
    broken = AsyncMock(side_effect=RuntimeError("stage broke"))
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP._execute_stage", broken):
        result = _run(module.TestOrcaWaveMCPIntegration("test_analysis_workflow"))
    assert broken.await_count == 1
    assert len(result.failures) == 1 and "completed" in result.failures[0][1]


# -- 6. malformed live replies fail; well-formed ones pass ---------------------

@pytest.mark.parametrize("method, body, passes", [
    ("test_03_api_endpoints", b'["server"]', False),
    ("test_03_api_endpoints", b'{"server": "other"}', False),
    ("test_03_api_endpoints", b'{"server": "integrated", "com_api": false}', True),
    ("test_04_analysis_workflow", b'{"analysis_id": "", "status": "failed"}', False),
    ("test_04_analysis_workflow", b'{"analysis_id": "a1", "status": "failed"}', False),
    ("test_04_analysis_workflow", b'{"analysis_id": "a1", "errors": ["broke"]}', False),
    ("test_04_analysis_workflow", b'{"analysis_id": 7}', False),
    ("test_04_analysis_workflow", b'{"analysis_id": "a1", "status": "running"}', True),
])
def test_live_http_reply_is_checked(end_to_end, method, body, passes):
    with _serve_http(body) as port:
        case = end_to_end.TestEndToEnd(method)
        case.live_host, case.mcp_port = "127.0.0.1", port
        result = _run(case)
    assert not result.skipped and not result.errors
    assert result.wasSuccessful() is passes


def _state(session_id):
    return json.dumps({"type": "session_state",
                       "session": {"id": session_id, "status": "running"}})


@pytest.mark.parametrize("frames, passes", [
    (["{}", "{}", "{}"], False),
    ([_state("other_session")], False),
    (['{"type": "progress"}', _state("test_session")], True),
])
def test_live_subscribe_needs_the_session_state(end_to_end, monkeypatch, frames, passes):
    result = _subscribe(end_to_end, monkeypatch, frames)
    assert not result.skipped and not result.errors
    assert result.wasSuccessful() is passes


def _subscribe(end_to_end, monkeypatch, frames):
    # Run test_08 against a local monitor that answers a subscribe with frames.
    from websockets.sync.server import serve

    monkeypatch.setattr(end_to_end, "WS_STATE_TIMEOUT_S", 1, raising=False)

    def handler(ws):
        request = json.loads(ws.recv())
        assert request == {"command": "subscribe", "session_id": "test_session"}
        for frame in frames:
            ws.send(frame)
        try:
            ws.recv(timeout=3)
        except Exception:
            pass

    with serve(handler, "127.0.0.1", 0) as server:
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        case = end_to_end.TestEndToEnd("test_08_websocket_monitoring")
        case.live_host, case.ws_port = "127.0.0.1", server.socket.getsockname()[1]
        case.ws_session = "test_session"
        result = _run(case)
        server.shutdown()
    return result


# -- 7. the tools test checks the registrations --------------------------------

def test_tools_test_fails_for_a_server_without_tools():
    pytest.importorskip("fastmcp")
    module = _load("test_integration")
    with patch(f"{SERVER}.create_mcp_server", lambda *a, **k: object()):
        result = _run(module.TestMCPServerEndpoints("test_mcp_tools_defined"))
    assert not result.wasSuccessful() and not result.skipped


# -- 8. every stage, every error form, a mapping and a real monitor ------------

def _only(*kept):
    # Run the real _execute_stage for the kept stages and skip the others.
    from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import (
        IntegratedOrcaWaveMCP,
    )
    original = IntegratedOrcaWaveMCP._execute_stage

    async def execute(self, analysis_id, stage, *args, **kwargs):
        if stage.name not in kept:
            return None
        return await original(self, analysis_id, stage, *args, **kwargs)

    return execute


@pytest.mark.parametrize("kept, passes", [
    (("EXPORT",), False),
    (("INITIALIZATION", "MESH_GENERATION", "MESH_OPTIMIZATION", "ANALYSIS_SETUP",
      "RESULTS_PROCESSING", "EXPORT"), False),
    (("INITIALIZATION", "MESH_GENERATION", "MESH_OPTIMIZATION", "ANALYSIS_SETUP",
      "DIFFRACTION_ANALYSIS", "RESULTS_PROCESSING", "EXPORT"), True),
])
def test_analysis_workflow_needs_every_stage(kept, passes):
    # The reviewer's mutations: only export runs, or diffraction is dropped.
    module = _load("test_integration")
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP._execute_stage", _only(*kept)):
        result = _run(module.TestOrcaWaveMCPIntegration("test_analysis_workflow"))
    assert not result.errors and result.wasSuccessful() is passes


@pytest.mark.parametrize("body, passes", [
    (b'{"analysis_id": "a1", "status": "error", "error": "analysis rejected"}', False),
    (b'{"analysis_id": "a1", "error": "analysis rejected"}', False),
    (b'{"analysis_id": "a1", "status": "bogus"}', False),
    (b'{"analysis_id": "a1", "status": "initializing"}', True),
])
def test_live_start_rejects_an_explicit_error(end_to_end, body, passes):
    test_live_http_reply_is_checked(end_to_end, "test_04_analysis_workflow", body, passes)


@pytest.mark.parametrize("reply", [
    ["status", "errors"],
    {"analysis_id": "a1", "status": "completed", "errors": []},
    {"analysis_id": "a1", "status": "failed", "errors": []},
])
def test_error_handling_needs_a_reported_failure(end_to_end, reply):
    # The reviewer's reproduction: a list, or a mapping without the failure.
    case = end_to_end.TestEndToEnd("test_09_error_handling")
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP.run_analysis_integrated",
               AsyncMock(return_value=reply)):
        result = _run(case)
    assert len(result.failures) == 1 and not result.errors


def test_error_handling_passes_on_the_injected_failure(end_to_end):
    result = _run(end_to_end.TestEndToEnd("test_09_error_handling"))
    assert result.wasSuccessful() and not result.skipped


@pytest.mark.parametrize("factory, outcome", [
    (Mock(return_value=None), "failed"),
    (Mock(return_value=Mock(port=123)), "failed"),
    (None, "skipped"),
])
def test_monitor_creation_needs_a_monitor(factory, outcome):
    # The reviewer's reproduction: the factory returns no monitor, or one on
    # the wrong port; with no factory the test skips explicitly.
    module = _load("test_integration")
    with patch(f"{SERVER}.WebSocketMonitor", factory):
        result = _run(module.TestOrcaWaveMCPIntegration("test_websocket_monitor_creation"))
    assert not result.errors
    assert {"failed": len(result.failures), "skipped": len(result.skipped)}[outcome] == 1
    if factory is not None:
        assert factory.call_count == 1


# -- 9. no installer, an awaited coordinator and a usable analysis ID ----------

DASHBOARD = "digitalmodel.workflows.mcp_server.orcawave.client.serve_dashboard"


def test_dashboard_test_installs_nothing(end_to_end):
    # The reviewer's reproduction: aiohttp present, aiohttp_cors absent.
    # client/serve_dashboard.py pip-installs both on a failed import, so the
    # test must skip before importing it. The installer is mocked.
    with patch.dict("sys.modules", {"aiohttp_cors": None}):
        sys.modules.pop(DASHBOARD, None)
        with patch("subprocess.run") as run:
            result = _run(end_to_end.TestEndToEnd("test_07_dashboard_server"))
    assert len(result.skipped) == 1 and result.wasSuccessful()
    run.assert_not_called()


def _adaptive_returns_unawaited(dropped):
    # The reviewer's mutation: in adaptive mode the stage returns the
    # coordinator's coroutine without awaiting it. Each dropped coroutine is
    # kept in `dropped` so the test can close it.
    from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import (
        ControlMode,
        IntegratedOrcaWaveMCP,
    )
    original = IntegratedOrcaWaveMCP._execute_stage

    async def execute(self, analysis_id, stage, operation_func,
                      control_mode=ControlMode.ADAPTIVE):
        if control_mode == ControlMode.ADAPTIVE:
            coroutine = self.coordinator.execute_operation(stage.display_name)
            dropped.append(coroutine)
            return coroutine
        return await original(self, analysis_id, stage, operation_func, control_mode)

    return execute


@pytest.mark.parametrize("mutated", [True, False])
def test_hybrid_execution_needs_an_awaited_coordinator(mutated):
    module = _load("test_integration")
    case = module.TestOrcaWaveMCPIntegration("test_hybrid_coordinator_execution")
    if mutated:
        dropped = []
        with patch(f"{SERVER}.IntegratedOrcaWaveMCP._execute_stage",
                   _adaptive_returns_unawaited(dropped)):
            result = _run(case)
        # Close the deliberately dropped coroutine, so no "never awaited"
        # warning follows (#5816 review, round 5, note 1).
        for coroutine in dropped:
            coroutine.close()
        assert len(dropped) == 1
        assert len(result.failures) == 1 and not result.errors
    else:
        result = _run(case)
        assert result.wasSuccessful() and not result.skipped


def _with_analysis_id(value):
    # The reviewer's mutation: the real analysis runs, only its ID changes.
    from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import (
        IntegratedOrcaWaveMCP,
    )
    original = IntegratedOrcaWaveMCP.run_analysis_integrated

    async def run(self, *args, **kwargs):
        results = await original(self, *args, **kwargs)
        results["analysis_id"] = value
        return results

    return run


@pytest.mark.parametrize("value", [7, "   "])
@pytest.mark.parametrize("module_name, cls, method", [
    ("test_integration", "TestOrcaWaveMCPIntegration", "test_analysis_workflow"),
    ("test_end_to_end", "TestEndToEnd", "test_09_error_handling"),
])
def test_workflow_tests_need_a_usable_analysis_id(module_name, cls, method, value):
    if module_name == "test_end_to_end":
        pytest.importorskip("aiohttp")
        pytest.importorskip("websockets")
    case = getattr(_load(module_name), cls)(method)
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP.run_analysis_integrated",
               _with_analysis_id(value)):
        result = _run(case)
    assert len(result.failures) == 1 and not result.errors


# -- 10. a broken optional import and a dropped operation (round 5) -----------

def test_broken_cors_does_not_install(end_to_end, tmp_path, monkeypatch):
    # The reviewer's reproduction: aiohttp_cors is discoverable, so find_spec
    # finds it, but loading it raises ImportError. The installer is mocked.
    (tmp_path / "aiohttp_cors.py").write_text("import missing_cors_dependency\n")
    monkeypatch.syspath_prepend(str(tmp_path))
    with patch.dict(sys.modules), patch("subprocess.run") as run:
        sys.modules.pop(DASHBOARD, None)
        sys.modules.pop("aiohttp_cors", None)
        assert importlib.util.find_spec("aiohttp_cors") is not None
        result = _run(end_to_end.TestEndToEnd("test_07_dashboard_server"))
    assert len(result.skipped) == 1 and result.wasSuccessful()
    run.assert_not_called()


def _without_operation():
    # The reviewer's mutation: the coordinator receives com_func=None.
    from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import (
        ControlMode,
        IntegratedOrcaWaveMCP,
    )
    original = IntegratedOrcaWaveMCP._execute_stage

    async def execute(self, analysis_id, stage, operation_func,
                      control_mode=ControlMode.ADAPTIVE):
        return await original(self, analysis_id, stage, None, control_mode)

    return execute


@pytest.mark.parametrize("method", [
    "test_hybrid_coordinator_execution",
    "test_analysis_workflow",
])
def test_execution_tests_need_the_operation(method):
    module = _load("test_integration")
    case = module.TestOrcaWaveMCPIntegration(method)
    with patch(f"{SERVER}.IntegratedOrcaWaveMCP._execute_stage", _without_operation()):
        result = _run(case)
    assert len(result.failures) == 1 and not result.errors


# -- 11. the subscribe reply must carry a session status -----------------------

def _session(fields):
    return '{"type": "session_state", "session": {"id": "test_session"%s}}' % fields


@pytest.mark.parametrize("frames, passes", [
    ([_session("")], False),
    ([_session(', "status": []')], False),
    ([_session(', "status": "impossible"')], False),
    ([_session(', "status": NaN')], False),
    ([_session(', "status": "failed"')], True),
])
def test_live_subscribe_needs_a_session_status(end_to_end, monkeypatch, frames, passes):
    # The reviewer's frames (#5816 review, round 7): an echoed ID alone, or a
    # status that is not one of AnalysisSession's four, must fail. A failed
    # analysis is a valid state for the monitor to report.
    result = _subscribe(end_to_end, monkeypatch, frames)
    assert not result.skipped and not result.errors
    assert result.wasSuccessful() is passes
