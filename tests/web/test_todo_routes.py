# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Exercise the in-memory task APIs through their authenticated HTTP routes."""

import secrets
from copy import deepcopy
from itertools import count

import pytest
from flask import Flask

from digitalmodel.web.digitaltwinfeed.BuoyCALM import BuoyCALM as buoy
from digitalmodel.web.digitaltwinfeed.todobasic import todobasic as basic
from digitalmodel.web.digitaltwinfeed.todorestful import todorestful as restful


@pytest.fixture
def auth(monkeypatch):
    user, password = secrets.token_hex(16), secrets.token_hex(24)
    monkeypatch.setenv("DIGITALTWINFEED_BASIC_AUTH_USER", user)
    monkeypatch.setenv("DIGITALTWINFEED_BASIC_AUTH_PASSWORD", password)
    return user, password


def _client(module, monkeypatch):
    # PUT changes individual dictionaries, so a shallow list copy would leak state.
    monkeypatch.setattr(module, "tasks", deepcopy(module.tasks))
    monkeypatch.setattr(module, "task_ids", count(3))
    app = Flask(__name__)
    app.testing = True
    blueprint = basic.todobasic if module is basic else module.AppBlueprint
    app.register_blueprint(blueprint, url_prefix="/api")
    return app.test_client()


@pytest.fixture(params=[basic, restful], ids=["basic", "restful"])
def api(request):
    return request.param


@pytest.fixture
def client(api, monkeypatch):
    return _client(api, monkeypatch)


def test_list_public_tasks(client, api, auth):
    response = client.get("/api/tasks", auth=auth)
    assert response.status_code == 200
    base = response.request.url if api is basic else "/api/tasks"
    assert response.get_json() == {
        "tasks": [
            {
                "uri": f"{base}/1",
                "title": "Buy groceries",
                "description": "Milk, Cheese, Pizza, Fruit, Tylenol",
                "done": False,
            },
            {
                "uri": f"{base}/2",
                "title": "Learn Python",
                "description": "Need to find a good Python tutorial on the web",
                "done": False,
            },
        ]
    }


def test_read_task_at_public_uri(client, auth):
    tasks = client.get("/api/tasks", auth=auth).get_json()["tasks"]
    response = client.get(tasks[1]["uri"], auth=auth)
    assert response.status_code == 200
    assert response.get_json() == {"task": tasks[1]}


def test_create_task_with_defaults(client, auth):
    response = client.post("/api/tasks", json={"title": "Inspect valve"}, auth=auth)
    assert response.status_code == 201
    task = response.get_json()["task"]
    assert task["uri"].endswith("/api/tasks/3")
    assert task["title"] == "Inspect valve"
    assert task["description"] == ""
    assert task["done"] is False
    assert client.get(task["uri"], auth=auth).get_json() == {"task": task}


def test_create_with_description_and_completion_flag(client, auth, api):
    data = {"title": "Review", "description": "Check résumé", "done": True}
    response = client.post("/api/tasks", json=data, auth=auth)
    assert response.status_code == 201
    task = response.get_json()["task"]
    assert task["title"] == data["title"]
    assert task["description"] == data["description"]
    # Only the RESTful resource accepts a completion flag on creation.
    expected_done = api is restful
    assert task["done"] is expected_done
    assert client.get("/api/tasks", auth=auth).get_json()["tasks"][-1] == task


@pytest.mark.parametrize("data", [{}, {"description": "No title"}])
def test_create_requires_title(client, auth, data):
    before = client.get("/api/tasks", auth=auth).get_json()
    response = client.post("/api/tasks", json=data, auth=auth)
    assert response.status_code == 400
    assert client.get("/api/tasks", auth=auth).get_json() == before


@pytest.mark.parametrize(
    "changes",
    [
        {"title": "Read the manual"},
        {"description": ""},
        {"done": True},
        {"title": "Review", "description": "Check notes", "done": True},
    ],
)
def test_update_persists_only_supplied_fields(client, auth, changes):
    before = client.get("/api/tasks", auth=auth).get_json()["tasks"]
    response = client.put("/api/tasks/1", json=changes, auth=auth)
    assert response.status_code == 200
    expected = {**before[0], **changes}
    assert response.get_json() == {"task": expected}
    assert client.get("/api/tasks", auth=auth).get_json() == {
        "tasks": [expected, before[1]]
    }


@pytest.mark.parametrize(
    "changes", [{}, {"title": 7}, {"description": []}, {"done": 1}, {"done": "true"}]
)
def test_basic_rejects_invalid_update(monkeypatch, auth, changes):
    client = _client(basic, monkeypatch)
    before = client.get("/api/tasks/1", auth=auth).get_json()
    response = client.put("/api/tasks/1", json=changes, auth=auth)
    assert response.status_code == 400
    assert client.get("/api/tasks/1", auth=auth).get_json() == before


def test_delete_removes_only_requested_task(client, auth):
    before = client.get("/api/tasks", auth=auth).get_json()["tasks"]
    response = client.delete("/api/tasks/1", auth=auth)
    assert response.status_code == 200
    assert response.get_json() == {"result": True}
    assert client.get("/api/tasks/1", auth=auth).status_code == 404
    assert client.get("/api/tasks", auth=auth).get_json() == {"tasks": [before[1]]}


@pytest.mark.parametrize("method", ["GET", "PUT", "DELETE"])
def test_missing_task_returns_json_error(client, api, auth, method):
    data = {"done": True} if method == "PUT" else None
    response = client.open("/api/tasks/999", method=method, auth=auth, json=data)
    assert response.status_code == 404
    if api is basic:
        assert response.get_json() == {"error": "Not found"}
    else:
        assert "not found" in response.get_json()["message"].lower()


@pytest.mark.parametrize(
    "method, path",
    [
        ("GET", "/api/tasks"),
        ("GET", "/api/tasks/1"),
        ("POST", "/api/tasks"),
        ("PUT", "/api/tasks/1"),
        ("DELETE", "/api/tasks/1"),
    ],
)
def test_wrong_password_leaves_tasks_unchanged(client, auth, method, path):
    before = client.get("/api/tasks", auth=auth)
    assert before.status_code == 200
    user, password = auth
    data = {"title": "Changed"} if method in ("POST", "PUT") else None
    response = client.open(path, method=method, auth=(user, password + "x"), json=data)
    assert response.status_code == 403
    assert response.get_json() == {"error": "Unauthorized access"}
    assert client.get("/api/tasks", auth=auth).get_json() == before.get_json()


@pytest.fixture(params=[basic, restful, buoy])
def task_client(request, monkeypatch):
    return _client(request.param, monkeypatch)


@pytest.mark.parametrize("empty", [False, True])
def test_deleted_id_stays_deleted(task_client, auth, empty):
    client = task_client
    assert client.delete("/api/tasks/2", auth=auth).status_code == 200
    if empty:
        assert client.delete("/api/tasks/1", auth=auth).status_code == 200
    created = client.post("/api/tasks", json={"title": "Inspect"}, auth=auth)
    assert created.status_code == 201
    assert client.delete("/api/tasks/2", auth=auth).status_code == 404
    assert client.get(created.get_json()["task"]["uri"], auth=auth).status_code == 200


@pytest.mark.parametrize("data", [True, {"title": None}])
def test_invalid_task_creation(task_client, auth, data):
    assert task_client.post("/api/tasks", json=data, auth=auth).status_code == 400
    assert len(task_client.get("/api/tasks", auth=auth).get_json()["tasks"]) == 2


def test_nonobject_task_update(task_client, auth):
    assert task_client.put("/api/tasks/1", json=True, auth=auth).status_code == 400


@pytest.mark.parametrize("module", [restful, buoy])
@pytest.mark.parametrize("method,path", [("POST", "/api/tasks"), ("PUT", "/api/tasks/1")])
def test_text_is_not_completion(module, method, path, auth, monkeypatch):
    client = _client(module, monkeypatch)
    before = client.get("/api/tasks", auth=auth).get_json()
    response = client.open(path, method=method, json={"title": "Inspect", "done": "false"}, auth=auth)
    assert response.status_code == 400
    assert client.get("/api/tasks", auth=auth).get_json() == before
