#!/usr/bin/env python3
"""
End-to-End Integration Tests for OrcaWave MCP System
Tests the complete workflow from client to server
"""

import unittest
import asyncio
import json
import time
import sys
import os
from pathlib import Path
from typing import Optional, Dict, Any

# Add parent directory to path
sys.path.insert(0, str(Path(__file__).parent.parent.parent.parent))

# Test dependencies are DECLARED, never installed from inside a test module.
# This file used to run `subprocess.run([sys.executable, "-m", "pip", "install", ...])`
# at import time, i.e. during pytest collection (#1923). `websockets` is a runtime
# dependency of the package; `aiohttp` is declared in the [test] extra, which CI
# installs via `--with-editable '.[test]'`.
import aiohttp
import websockets

#: The live tests (02, 03, 04, 08) talk to a running OrcaWave MCP server that
#: this module does not start. They run only when these variables name its
#: ports; otherwise they skip. Once a port is named, a refused connection, a
#: non-200 status or a malformed reply fails the test (#5816 review).
LIVE_HOST_ENV = "ORCAWAVE_MCP_HOST"
MCP_PORT_ENV = "ORCAWAVE_MCP_PORT"
WS_PORT_ENV = "ORCAWAVE_WS_PORT"
#: Ports written into in-memory configs only; nothing listens on them.
CONFIG_MCP_PORT = 3100
CONFIG_WS_PORT = 8765
CONFIG_DASHBOARD_PORT = 8080


def _env_port(name: str) -> Optional[int]:
    value = os.environ.get(name, "").strip()
    return int(value) if value else None


class TestEndToEnd(unittest.TestCase):
    """End-to-end integration tests"""

    live_host = "localhost"
    mcp_port: Optional[int] = None
    ws_port: Optional[int] = None

    @classmethod
    def setUpClass(cls):
        """Read the live server's address, if one is named."""
        cls.live_host = os.environ.get(LIVE_HOST_ENV, "localhost")
        cls.mcp_port = _env_port(MCP_PORT_ENV)
        cls.ws_port = _env_port(WS_PORT_ENV)

    def _require_live(self, port: Optional[int], env: str) -> int:
        if port is None:
            self.skipTest(
                f"no live OrcaWave MCP server: set {env} to the port of a "
                "running server to run this test"
            )
        return port

    def test_01_server_startup(self):
        """Test that the server can be constructed from a config"""
        # The constructor takes the configuration as a dictionary; no file
        # is written (#5816 review).
        test_config = {
            "server": {
                "port": CONFIG_MCP_PORT,
                "host": "localhost"
            },
            "websocket": {
                "port": CONFIG_WS_PORT
            }
        }

        from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import IntegratedOrcaWaveMCP
        server = IntegratedOrcaWaveMCP(test_config)
        self.assertEqual(server.config, test_config)
        self.assertEqual(server.get_status()["server"], "integrated")
    
    def test_02_client_connection(self):
        """Test client can connect to server"""
        port = self._require_live(self.ws_port, WS_PORT_ENV)

        async def test_websocket():
            uri = f"ws://{self.live_host}:{port}/ws/test_client"
            async with websockets.connect(uri, open_timeout=5) as ws:
                await ws.send(json.dumps({"command": "ping"}))
                response = await asyncio.wait_for(ws.recv(), timeout=5)
            return json.loads(response)

        data = asyncio.run(test_websocket())
        self.assertEqual(data.get("type"), "pong")

    def test_03_api_endpoints(self):
        """Test API endpoints"""
        port = self._require_live(self.mcp_port, MCP_PORT_ENV)

        async def test_api():
            async with aiohttp.ClientSession() as session:
                url = f"http://{self.live_host}:{port}/status"
                async with session.get(url, timeout=aiohttp.ClientTimeout(total=5)) as resp:
                    self.assertEqual(resp.status, 200)
                    return await resp.json()

        data = asyncio.run(test_api())
        self.assertIn("server", data)

    def test_04_analysis_workflow(self):
        """Test complete analysis workflow"""
        port = self._require_live(self.mcp_port, MCP_PORT_ENV)

        async def run_analysis():
            async with aiohttp.ClientSession() as session:
                url = f"http://{self.live_host}:{port}/analysis/start"
                params = {
                    "vessel_name": "Test Vessel",
                    "frequencies": [0.1, 0.5],
                    "directions": [0, 90],
                    "control_mode": "adaptive"
                }
                async with session.post(
                    url, json=params, timeout=aiohttp.ClientTimeout(total=10)
                ) as resp:
                    self.assertEqual(resp.status, 200)
                    return await resp.json()

        data = asyncio.run(run_analysis())
        self.assertIsNotNone(data.get("analysis_id"))
    
    def test_05_progress_tracking(self):
        """Test progress tracking functionality"""
        from digitalmodel.workflows.mcp_server.orcawave.core.progress_tracker import ProgressTracker, AnalysisStage
        
        tracker = ProgressTracker()
        
        # Start tracking
        progress = tracker.start_analysis(
            "test_analysis",
            "Test Vessel",
            [0.1, 0.5],
            [0, 90]
        )
        
        self.assertIsNotNone(progress)
        self.assertEqual(progress.analysis_id, "test_analysis")
        
        # Test stage progression
        tracker.start_stage("test_analysis", AnalysisStage.INITIALIZATION)
        tracker.update_stage_progress("test_analysis", AnalysisStage.INITIALIZATION, 50)
        tracker.complete_stage("test_analysis", AnalysisStage.INITIALIZATION)
        
        # Check progress
        current = tracker.get_progress("test_analysis")
        self.assertGreater(current.overall_progress, 0)
        print(f"✓ Progress tracking: {current.overall_progress:.1f}%")
    
    @unittest.skip(
        "client/cli_client.py is disabled in the source tree "
        "(client/cli_client.py.disabled); there is no client to test (#4980)"
    )
    def test_06_cli_client(self):
        """Test CLI client functionality"""
        try:
            from digitalmodel.workflows.mcp_server.orcawave.client.cli_client import OrcaWaveClient
            
            client = OrcaWaveClient(
                host="localhost",
                mcp_port=self.mcp_port,
                ws_port=self.ws_port
            )
            
            # Test client creation
            self.assertIsNotNone(client)
            print("✓ CLI client instantiated")
            
            # Test status check (mock)
            async def check_status():
                # This would normally connect to server
                return {"status": "mock"}
            
            loop = asyncio.new_event_loop()
            result = loop.run_until_complete(check_status())
            self.assertIsNotNone(result)
            loop.close()
            
        except ImportError as e:
            self.skipTest(f"CLI client dependencies not available: {e}")
    
    def test_07_dashboard_server(self):
        """Test dashboard server"""
        try:
            from digitalmodel.workflows.mcp_server.orcawave.client.serve_dashboard import DashboardServer
            
            server = DashboardServer(
                port=CONFIG_DASHBOARD_PORT,
                mcp_host="localhost",
                mcp_port=CONFIG_MCP_PORT
            )
            
            self.assertIsNotNone(server)
            self.assertIsNotNone(server.app)
            print("✓ Dashboard server created")
            
        except ImportError as e:
            self.skipTest(f"Dashboard server dependencies not available: {e}")
    
    def test_08_websocket_monitoring(self):
        """Test WebSocket monitoring capabilities"""
        port = self._require_live(self.ws_port, WS_PORT_ENV)

        async def monitor_test():
            messages_received = []
            uri = f"ws://{self.live_host}:{port}/ws/monitor_test"
            async with websockets.connect(uri, open_timeout=5) as ws:
                await ws.send(json.dumps({
                    "command": "subscribe",
                    "session_id": "test_session"
                }))
                for _ in range(3):
                    try:
                        msg = await asyncio.wait_for(ws.recv(), timeout=2)
                    except asyncio.TimeoutError:
                        break
                    # A reply that is not a JSON object fails the test.
                    messages_received.append(json.loads(msg))
            return messages_received

        messages = asyncio.run(monitor_test())
        for message in messages:
            self.assertIsInstance(message, dict)
        if not messages:
            self.skipTest("the live server sent no monitoring message within 6 s")
    
    def test_09_error_handling(self):
        """Test error handling and recovery"""
        from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import IntegratedOrcaWaveMCP
        
        server = IntegratedOrcaWaveMCP()
        
        # Test with invalid parameters
        loop = asyncio.new_event_loop()
        asyncio.set_event_loop(loop)
        
        async def test_errors():
            # Test with missing vessel name
            results = await server.run_analysis_integrated(
                vessel_name="",
                frequencies=[],
                directions=[]
            )
            
            # Should handle gracefully
            self.assertIn("status", results)
            self.assertIn("errors", results)
            print("✓ Error handling working")
        
        try:
            loop.run_until_complete(test_errors())
        finally:
            loop.close()
    
    def test_10_performance(self):
        """Test performance metrics"""
        import time
        from digitalmodel.workflows.mcp_server.orcawave.core.progress_tracker import ProgressTracker
        
        tracker = ProgressTracker()
        
        # Measure tracking performance
        start = time.time()
        
        for i in range(100):
            tracker.start_analysis(
                f"perf_test_{i}",
                "Test Vessel",
                [0.1],
                [0]
            )
        
        duration = time.time() - start
        rate = 100 / duration
        
        print(f"✓ Performance: {rate:.1f} analyses/second")
        self.assertGreater(rate, 10)  # Should handle > 10/sec


class TestSystemIntegration(unittest.TestCase):
    """System-level integration tests"""
    
    def test_integrated_server_imports(self):
        """Smoke test: the integrated server class imports and constructs."""
        import inspect

        from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import IntegratedOrcaWaveMCP

        self.assertTrue(inspect.isclass(IntegratedOrcaWaveMCP))
        self.assertEqual(IntegratedOrcaWaveMCP().get_status()["server"], "integrated")

    @unittest.skip(
        "not written: no test yet starts the MCP server, dashboard and client "
        "together and runs an analysis through them (#4980)"
    )
    def test_full_system_integration(self):
        """Test the complete system working together"""
        # This would be a comprehensive test that:
        # 1. Starts the MCP server
        # 2. Starts the dashboard server
        # 3. Connects CLI client
        # 4. Runs an analysis
        # 5. Monitors progress
        # 6. Verifies results
        # 7. Shuts down cleanly
        self.fail("not written")


def run_tests():
    """Run all tests with proper reporting"""
    # Create test suite
    loader = unittest.TestLoader()
    suite = unittest.TestSuite()
    
    # Add tests
    suite.addTests(loader.loadTestsFromTestCase(TestEndToEnd))
    suite.addTests(loader.loadTestsFromTestCase(TestSystemIntegration))
    
    # Run tests
    runner = unittest.TextTestRunner(verbosity=2)
    result = runner.run(suite)
    
    # Print summary
    print("\n" + "=" * 70)
    print("TEST SUMMARY")
    print("=" * 70)
    print(f"Tests run: {result.testsRun}")
    print(f"Failures: {len(result.failures)}")
    print(f"Errors: {len(result.errors)}")
    print(f"Skipped: {len(result.skipped)}")
    
    if result.wasSuccessful():
        print("\n✅ ALL TESTS PASSED!")
    else:
        print("\n❌ SOME TESTS FAILED")
    
    return result.wasSuccessful()


if __name__ == "__main__":
    sys.exit(0 if run_tests() else 1)