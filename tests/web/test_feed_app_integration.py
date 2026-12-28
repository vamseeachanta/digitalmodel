"""Serve the changed feed blueprints from one app, registered as the deployment does.

``digitaltwinfeed/app.py`` imports each service from a deployment ``services``
package and needs ``DIGITALTWINFEED_SECRET_KEY`` and the field and stock
databases, none of which the repository holds. This test therefore mirrors its
``register_blueprint`` rule (``dtf`` at the root, every other service under
``/services/<name>``) on one Flask app, with the database services replaced by
the stand-ins of ``test_field_and_stock_results``, and sends real WSGI requests
through the Flask test client with the installed extensions (Flask-RESTful,
Flask-HTTPAuth, Flask-WTF). A gunicorn run against the live databases is not
covered here.
"""
import ast
import json
import secrets
from pathlib import Path

import pytest
from flask import Flask

from .test_field_and_stock_results import FEED, charts, load, lookup  # noqa: F401

SERVICES = ["GoMFields", "StockAnalysis", "bseedata", "todorestful", "BuoyCALM"]


def deployed_blueprints():
    """Return (root, services) lists from the module-level loops of app.py."""
    tree = ast.parse((FEED / "app.py").read_text(encoding="utf-8"))
    lists = [ast.literal_eval(node.value) for node in tree.body
             if isinstance(node, ast.Assign) and getattr(node.targets[0], "id", "") == "blueprint_list"]
    return lists[0], lists[1]


def test_changed_blueprints_are_deployed():
    root, services = deployed_blueprints()
    assert root == ["dtf"]
    assert set(SERVICES) <= set(services)


@pytest.fixture
def feed(lookup, tmp_path, monkeypatch):  # noqa: F811
    user, password = secrets.token_hex(16), secrets.token_hex(24)
    monkeypatch.setenv("DIGITALTWINFEED_BASIC_AUTH_USER", user)
    monkeypatch.setenv("DIGITALTWINFEED_BASIC_AUTH_PASSWORD", password)
    monkeypatch.chdir(tmp_path)
    data = tmp_path / "services/bseedata/static/bseedata/data"
    data.mkdir(parents=True)
    (data / "Alpha.json").write_text(json.dumps({"distance": 1000}))

    from digitalmodel.web.digitaltwinfeed.dtf.dtf import dtf

    app = Flask("digitalmodel.web", template_folder="digitaltwinfeed")
    app.config.update(TESTING=True, SECRET_KEY=secrets.token_bytes(32), WTF_CSRF_ENABLED=False)
    app.register_blueprint(dtf)
    for name in SERVICES:
        module = load(name, monkeypatch)
        if name == "GoMFields":
            monkeypatch.setattr(module.gom_charts, "get_plot_data", lambda cfg: 1200)
        if name == "StockAnalysis":
            monkeypatch.setattr(module.stock_charts, "get_plot_data", lambda cfg: 100)
        if hasattr(module, "render_template"):
            monkeypatch.setattr(module, "render_template",
                                lambda path, form, context: str(context.get("plot_data", context.get("data"))))
        app.register_blueprint(module.AppBlueprint, url_prefix=f"/services/{name}")
    return app.test_client(), (user, password)


def test_one_app_serves_every_changed_blueprint(feed):
    client, auth = feed
    assert "Introduction" in client.get("/").text
    assert client.get("/services/GoMFields/Alpha/summary").text == "1200"
    assert client.get("/services/StockAnalysis/AAA/summary").text == "100"
    assert client.post("/services/bseedata/", data={"dropDownSelection": "Alpha"}).text == "{'distance': 1000}"
    for name in ("todorestful", "BuoyCALM"):
        assert client.get(f"/services/{name}/tasks").status_code == 403  # unauthorized() answers 403
        tasks = client.get(f"/services/{name}/tasks", auth=auth).get_json()["tasks"]
        assert [t["uri"] for t in tasks] == [f"/services/{name}/tasks/1", f"/services/{name}/tasks/2"]
    assert client.get("/services/GoMFields/Alph/summary").status_code in (400, 404)
    assert client.get("/tasks").status_code == 404
