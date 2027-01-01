"""Rigid-body and frame hand checks with synthetic inputs, no native solver."""
import math
import struct
from unittest.mock import Mock

import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_ef_server import AqwaEFServer
from digitalmodel.hydrodynamics.aqwa.ef_server.AqwaServerMgr import (
    Analysis, AqwaServerMgr, RotationMatrix,
)


@pytest.fixture
def body():
    model = Analysis()
    model.NOfStruct = 2
    model.COGs = [[0., 0., 0.], [10., 0., 0.]]
    model.Pos = [xyz + [0.] * 3 for xyz in model.COGs]
    model.Vel = [[0.] * 6 for _ in model.COGs]
    return model


@pytest.fixture
def server():
    server = AqwaEFServer()
    server.cfg = {"analysis_settings": {"ef_input": {
        "analysis_type": "dynamic", "load_ramp": {"flag": False},
        "def_pos": [{"Struct": 0, "DefPos": [2, 0, 0], "dl_correction": [0, 0, 0]}],
    }}}
    server.result_df_array = [pd.DataFrame(columns=range(7))]
    return server


def test_fender_structure(body, server):
    server.cfg["analysis_settings"]["ef_input"]["def_pos"][0]["Struct"] = 1
    body.Pos[1][1] = 0.1
    force, _, error = server.UFFender(body, 1, 1, 1, 0.1, None, None)
    assert error == 0
    assert [row[1] for row in force] == [0, -(50000 * 0.1 + 3000 * 0.1**2)]


@pytest.mark.parametrize("points", [1, 2])
def test_body_mass_once(body, server, points):
    settings = server.cfg["analysis_settings"]["ef_input"]
    settings["def_pos"] *= points
    mass = np.diag([1000., 0, 0, 0, 0, 0])
    settings["numerical_added_mass"] = {
        "flag": True, "added_mass": mass.tolist() if points == 1 else mass,
        "factor": 1, "time": {"start": 0, "end": 2},
    }
    server.result_df_array = [pd.DataFrame(columns=range(13)) for _ in range(points)]
    _, added, error = server.uf_multibody_fst(body, 1, 1, 1, 0.1, None, None)
    assert error == 0
    assert added.Flat() == mass.ravel().tolist() * 2


def test_attachment_yaw(body, server):
    body.Vel[0][5] = 0.05
    point = server.cfg["analysis_settings"]["ef_input"]["def_pos"][0]
    result = server.wsp_dampener_by_def_pos(body, 1, point)
    assert result["Force"][0][1] == pytest.approx(-7.51e6 * (2 * 0.05)**0.6)
    body.Pos[0][0] = 3
    assert server.wsp_dampener_by_def_pos(body, 1, point)["CurNodeVel"][1] == pytest.approx(0.1)


def test_invalid_correction(body, server):
    server.result_df_array = [pd.DataFrame(columns=range(13))]
    server.cfg["analysis_settings"]["ef_input"]["def_pos"][0]["dl_correction"][0] = math.nan
    force, _, error = server.uf_multibody_fst(body, 1, 1, 1, 0.1, None, None)
    assert error == 1
    assert force.Flat() == [0.] * 12


def test_dotted_case_names(tmp_path, server):
    server.cfg["Analysis"] = {"result_folder": tmp_path}
    for case in ("case.1", "case.2"):
        server.save_result_df(server.cfg, case + ".DAT")
    assert sorted(p.name for p in tmp_path.iterdir()) == [
        "case.1_0_py_inputs.csv", "case.2_0_py_inputs.csv"
    ]


def test_rotated_node_velocity(body):
    body.Vel[0][5] = 0.2
    assert body.GetNodeCurrentVelocity(0, 5, 0, 0) == pytest.approx((0, 1, 0))
    body.Pos[0][5] = math.pi / 2
    body.Vel[0][0] = 3
    assert body.GetNodeCurrentVelocity(0, 5, 0, 0) == pytest.approx((2, 0, 0))


def test_negative_structure(body):
    with pytest.raises(ValueError, match="Struct"):
        body.ApplyForceOnStructureAtPoint(-1, 0, 100, 0, 2, 0, 0)


def test_inverse_rotation():
    inverse = RotationMatrix([0, 0, math.pi / 2]).Inv()
    assert inverse.Apply(0, 1, 0) == pytest.approx((1, 0, 0))


@pytest.fixture
def channel():
    mgr = AqwaServerMgr.__new__(AqwaServerMgr)
    mgr.Connection = Mock()
    mgr.socket = Mock()
    mgr.DataSizes = {"i": 4, "f": 4}
    return mgr


def test_fragmented_receive(channel):
    frame = struct.pack("!iiff", 1, 2, 3., 4.)
    channel.Connection.recv.side_effect = [frame[:8], frame[8:]]
    assert channel.Receive("iiff") == (1, 2, 3., 4.)
    channel.Connection.recv.side_effect = [b"\0", b"\0\0\3", b"ab", b"c "]
    assert channel.Receive("su") == "abc"
    channel.Connection.recv.side_effect = [frame[:8], b""]
    with pytest.raises(EOFError):
        channel.Receive("iiff")


def test_full_force_frame(channel):
    channel.Connection.send.return_value = 8
    channel.Send([1.] * 6)
    channel.Connection.sendall.assert_called_once_with(struct.pack("!6f", *([1.] * 6)))
