#!/usr/bin/env python3
"""
Integration tests for OrcaWave MCP Server
Tests all components working together
"""

import unittest
import asyncio
import json
import os
import tempfile
import time
from pathlib import Path
from unittest.mock import AsyncMock, Mock, MagicMock, patch
import sys

# Add parent directory to path
sys.path.insert(0, str(Path(__file__).parent.parent.parent.parent))

from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import IntegratedOrcaWaveMCP
from digitalmodel.workflows.mcp_server.orcawave.core.progress_tracker import ProgressTracker, AnalysisStage
from digitalmodel.workflows.mcp_server.orcawave.core.hybrid_coordinator import HybridCoordinator, ControlMode

#: The five tools create_mcp_server registers (core/integrated_server.py).
EXPECTED_MCP_TOOLS = {
    "connect_orcawave",
    "run_integrated_analysis",
    "capture_screenshot",
    "analyze_current_view",
    "get_server_status",
}

#: Display names of the stages run_analysis_integrated runs, in order, when no
#: geometry file is given: all of AnalysisStage up to export, less geometry
#: import.
WORKFLOW_STAGES_WITHOUT_GEOMETRY = [
    stage.display_name
    for stage in (
        AnalysisStage.INITIALIZATION,
        AnalysisStage.MESH_GENERATION,
        AnalysisStage.MESH_OPTIMIZATION,
        AnalysisStage.ANALYSIS_SETUP,
        AnalysisStage.DIFFRACTION_ANALYSIS,
        AnalysisStage.RESULTS_PROCESSING,
        AnalysisStage.EXPORT,
    )
]


class _IsolatedCwd(unittest.TestCase):
    """Run each test in its own empty working directory.

    ProgressTracker reads and writes ``orcawave_progress_history.json`` in the
    working directory, and IntegratedOrcaWaveMCP builds one. A tracker whose
    history read fails saves empty history over the file, so a test run in a
    checkout would overwrite local progress history (#5816 review).
    """

    def setUp(self):
        super().setUp()
        workdir = tempfile.TemporaryDirectory(prefix="orcawave-test-")
        self.addCleanup(workdir.cleanup)
        self.addCleanup(os.chdir, os.getcwd())
        os.chdir(workdir.name)


class TestOrcaWaveMCPIntegration(_IsolatedCwd):
    """Test integrated OrcaWave MCP server"""
    
    def setUp(self):
        """Set up test fixtures"""
        super().setUp()
        self.server = None
        self.loop = asyncio.new_event_loop()
        asyncio.set_event_loop(self.loop)
    
    def tearDown(self):
        """Clean up after tests"""
        if self.server:
            self.loop.run_until_complete(self.server.stop())
        self.loop.close()
    
    def test_server_creation(self):
        """Test server can be created"""
        server = IntegratedOrcaWaveMCP()
        self.assertIsNotNone(server)
        
        # Check components are initialized
        self.assertIsNotNone(server.progress_tracker)
        self.assertIsNotNone(server.coordinator)
    
    def test_server_status(self):
        """Test server status reporting"""
        server = IntegratedOrcaWaveMCP()
        status = server.get_status()
        
        self.assertIn('server', status)
        self.assertIn('com_api', status)
        self.assertIn('vision', status)
        self.assertIn('monitoring', status)
        self.assertEqual(status['server'], 'integrated')
    
    @patch('digitalmodel.workflows.mcp_server.orcawave.api.orcawave_com.OrcaWaveAPI')
    def test_com_api_connection(self, mock_api):
        """Test COM API connection handling"""
        # Setup mock
        mock_instance = Mock()
        mock_instance.connect.return_value = True
        mock_api.return_value = mock_instance
        
        # Create server with mocked API
        server = IntegratedOrcaWaveMCP()
        server.api = mock_instance
        
        # Start server
        self.loop.run_until_complete(server.start())
        
        # Check connection: connect() was really called and its boolean kept
        mock_instance.connect.assert_called_once_with()
        self.assertIs(server.is_connected, True)
    
    def test_progress_tracker(self):
        """Test progress tracking functionality"""
        tracker = ProgressTracker()
        
        # Start tracking
        progress = tracker.start_analysis(
            "test_001",
            "Test Vessel",
            [0.1, 0.5, 1.0],
            [0, 90, 180, 270]
        )
        
        self.assertEqual(progress.analysis_id, "test_001")
        self.assertEqual(progress.vessel_name, "Test Vessel")
        self.assertEqual(progress.total_frequencies, 3)
        self.assertEqual(progress.total_directions, 4)
        
        # Test stage progression
        tracker.start_stage("test_001", AnalysisStage.INITIALIZATION)
        tracker.complete_stage("test_001", AnalysisStage.INITIALIZATION)
        
        updated = tracker.get_progress("test_001")
        self.assertEqual(
            updated.stages[AnalysisStage.INITIALIZATION.name].status,
            'completed'
        )
    
    def test_control_modes(self):
        """Test different control modes"""
        # Test control mode enum
        self.assertEqual(ControlMode.ADAPTIVE.value, "adaptive")
        self.assertEqual(ControlMode.COM_ONLY.value, "com_only")
        self.assertEqual(ControlMode.VISION_ONLY.value, "vision_only")
        self.assertEqual(ControlMode.HYBRID.value, "hybrid")
    
    @patch('digitalmodel.workflows.mcp_server.orcawave.core.hybrid_coordinator.HybridCoordinator')
    def test_hybrid_coordinator_execution(self, mock_coordinator):
        """Test hybrid coordinator operation execution"""
        # A coroutine test method on a plain TestCase is never awaited and
        # passes without running (#5816 review), so the body runs on self.loop.
        self.loop.run_until_complete(
            self._hybrid_coordinator_execution(mock_coordinator)
        )

    async def _hybrid_coordinator_execution(self, mock_coordinator):
        mock_instance = Mock()
        mock_result = Mock()
        mock_result.success = True
        mock_result.com_result = {"status": "success"}
        # An AsyncMock, so the test can tell an awaited call from a coroutine
        # that was created and dropped (#5816 review, round 4).
        mock_instance.execute_operation = AsyncMock(return_value=mock_result)
        mock_coordinator.return_value = mock_instance

        server = IntegratedOrcaWaveMCP()
        server.coordinator = mock_instance
        # With an API the server must hand the stage's operation to the
        # coordinator (#5816 review, round 5).
        server.api = Mock()

        def operation():
            return {"initialized": True}

        result = await server._execute_stage(
            "test_001",
            AnalysisStage.INITIALIZATION,
            operation,
            ControlMode.ADAPTIVE
        )

        # The coordinator ran once, and the stage returns its COM result
        # (core/integrated_server.py, _execute_stage).
        mock_instance.execute_operation.assert_awaited_once()
        self.assertEqual(
            mock_instance.execute_operation.await_args.args,
            (AnalysisStage.INITIALIZATION.display_name,),
        )
        self.assertIs(
            mock_instance.execute_operation.await_args.kwargs["com_func"], operation
        )
        self.assertEqual(result, mock_result.com_result)

    def test_analysis_workflow(self):
        """Test complete analysis workflow (mocked)"""
        self.loop.run_until_complete(self._analysis_workflow())

    async def _analysis_workflow(self):
        server = IntegratedOrcaWaveMCP()
        
        # Mock the API
        server.api = Mock()
        server.api.connect.return_value = True
        server.is_connected = True
        
        # Mock coordinator: each stage returns its own result, so the
        # export stage's result can be told apart in results["data"].
        server.coordinator = Mock()
        stages_run = []

        async def mock_execute(stage_name, *args, com_func=None, **kwargs):
            # In COM-only mode the real coordinator fails a stage without an
            # operation ("COM API not available", core/hybrid_coordinator.py),
            # so the double does too (#5816 review, round 5).
            if not callable(com_func):
                mock_result = Mock()
                mock_result.success = False
                mock_result.error = "COM API not available"
                return mock_result
            stages_run.append(stage_name)
            mock_result = Mock()
            mock_result.success = True
            mock_result.com_result = {"stage": stage_name}
            return mock_result
        
        server.coordinator.execute_operation = mock_execute
        
        # Run analysis
        results = await server.run_analysis_integrated(
            vessel_name="Test Vessel",
            frequencies=[0.1, 0.5],
            directions=[0, 90],
            enable_monitoring=False,
            control_mode="com_only"
        )
        
        # Check results: the ID and vessel are set before any stage runs, so
        # a failed analysis carries them too (#5816 review).
        self.assertEqual(results['status'], 'completed', results.get('errors'))
        self.assertEqual(results['errors'], [])
        self.assertEqual(results['vessel'], "Test Vessel")
        # The server names an analysis with a nonblank string.
        self.assertIsInstance(results['analysis_id'], str)
        self.assertTrue(results['analysis_id'].strip(), "blank analysis_id")
        self.assertEqual(
            results['data'], {"stage": AnalysisStage.EXPORT.display_name}
        )
        # Every stage runs, in order. With no geometry file the server skips
        # geometry import (core/integrated_server.py, run_analysis_integrated).
        self.assertEqual(stages_run, WORKFLOW_STAGES_WITHOUT_GEOMETRY)

    def test_websocket_monitor_creation(self):
        """Test WebSocket monitor can be created"""
        from digitalmodel.workflows.mcp_server.orcawave.core import integrated_server

        if integrated_server.WebSocketMonitor is None:
            self.skipTest("WebSocketMonitor is unavailable (optional dependency)")
        server = IntegratedOrcaWaveMCP()

        # The factory is available, so the server must have built a monitor.
        self.assertIsNotNone(server.websocket_monitor)
        self.assertEqual(
            server.websocket_monitor.port,
            server.config.get('websocket_port', 8765)
        )
    
    def test_error_handling(self):
        """Test error handling in server"""
        server = IntegratedOrcaWaveMCP()
        
        # Test with no API connection
        server.api = None
        server.is_connected = False
        
        # Should handle gracefully
        result = server._initialize_analysis()
        self.assertEqual(result['mode'], 'vision')
    
    def test_configuration_loading(self):
        """Test configuration handling"""
        config = {
            'server': {'port': 3100},
            'websocket_port': 8765
        }
        
        server = IntegratedOrcaWaveMCP(config)
        self.assertEqual(server.config['server']['port'], 3100)
        self.assertEqual(server.config['websocket_port'], 8765)


class TestProgressEstimation(_IsolatedCwd):
    """Test progress estimation and learning"""
    
    def test_time_estimation(self):
        """Test time estimation functionality"""
        tracker = ProgressTracker()
        
        # Add historical data
        tracker.historical_data['stage_durations'] = {
            'INITIALIZATION': [1.0, 1.2, 0.9],
            'MESH_GENERATION': [5.0, 6.0, 4.5]
        }
        
        # Estimate duration
        estimate = tracker._estimate_total_duration(
            "Test Vessel",
            3,  # frequencies
            4   # directions
        )
        
        self.assertIsNotNone(estimate)
        self.assertGreater(estimate, 0)
    
    def test_progress_calculation(self):
        """Test overall progress calculation"""
        tracker = ProgressTracker()
        
        progress = tracker.start_analysis(
            "test_002",
            "Test Vessel",
            [0.1],
            [0]
        )
        
        # Complete some stages
        tracker.start_stage("test_002", AnalysisStage.INITIALIZATION)
        tracker.complete_stage("test_002", AnalysisStage.INITIALIZATION)
        
        # Check progress
        current = tracker.get_progress("test_002")
        self.assertGreater(current.overall_progress, 0)
        self.assertLessEqual(current.overall_progress, 100)


class TestMCPServerEndpoints(_IsolatedCwd):
    """Test MCP server endpoints (if FastMCP available)"""
    
    @unittest.skipUnless('fastmcp' in sys.modules, "FastMCP not installed")
    def test_mcp_server_creation(self):
        """Test MCP server can be created"""
        from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import create_mcp_server
        
        server = create_mcp_server()
        self.assertIsNotNone(server)
    
    @unittest.skipUnless('fastmcp' in sys.modules, "FastMCP not installed")
    def test_mcp_tools_defined(self):
        """Test MCP tools are defined"""
        from digitalmodel.workflows.mcp_server.orcawave.core.integrated_server import create_mcp_server
        
        server = create_mcp_server()
        self.assertEqual(_registered_tool_names(server), EXPECTED_MCP_TOOLS)


def _registered_tool_names(server):
    """Names of the tools registered on a FastMCP server.

    FastMCP 2 has ``get_tools()`` (a dict keyed by name); FastMCP 3 has
    ``list_tools()`` (a list of tools). An object with neither fails.
    """
    if hasattr(server, "get_tools"):
        return set(run_async_test(server.get_tools()))
    if hasattr(server, "list_tools"):
        return {tool.name for tool in run_async_test(server.list_tools())}
    raise AssertionError(f"{server!r} is not a FastMCP server: it lists no tools")


def run_async_test(coro):
    """Helper to run async tests"""
    loop = asyncio.new_event_loop()
    try:
        return loop.run_until_complete(coro)
    finally:
        loop.close()


if __name__ == '__main__':
    # Run tests
    unittest.main(verbosity=2)