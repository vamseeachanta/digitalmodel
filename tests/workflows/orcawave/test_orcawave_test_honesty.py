"""The re-enabled OrcaWave MCP tests run what they claim (#4980, #5816 review).

Each check below failed against the first version of #5816:

1. two coroutine test methods on a plain ``unittest.TestCase`` were never
   awaited, so they passed without running;
2. the full-system test passed on ``callable(...)`` alone, and the live tests
   turned a malformed reply from a connected service into a skip;
3. startup wrote ``test_config.yml`` beside the tests and class teardown
   deleted any file of that name.
"""

from __future__ import annotations

import importlib.util
import inspect
import json
import threading
import unittest
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from unittest.mock import MagicMock, patch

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


@pytest.fixture
def http_server():
    server = ThreadingHTTPServer(("127.0.0.1", 0), _Reply)
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    yield server.server_address[1]
    server.shutdown()
    server.server_close()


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
