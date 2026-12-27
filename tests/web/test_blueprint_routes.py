# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Render the standalone and Digital Twin Feed blueprints through Flask."""

import secrets

import pytest
from bs4 import BeautifulSoup
from flask import Flask

from digitalmodel.web.digitaltwinfeed.dtf.dtf import dtf as feed_dtf
from digitalmodel.web.digitaltwinfeed.example_blueprint.example_blueprint import (
    example_blueprint as feed_example,
)
from digitalmodel.web.digitaltwinfeed.example_SPA.example_SPA import (
    example_SPA as feed_spa,
)
from digitalmodel.web.dtf.dtf import dtf
from digitalmodel.web.example_blueprint.example_blueprint import example_blueprint
from digitalmodel.web.example_SPA.example_SPA import example_SPA


def _client(blueprint):
    # The shared header and footer live beside the feed app. Register only
    # one blueprint so that each copy has to supply its own page templates.
    app = Flask("digitalmodel.web", template_folder="digitaltwinfeed")
    app.config.update(TESTING=True, SECRET_KEY=secrets.token_bytes(32))
    app.register_blueprint(blueprint)
    return app.test_client()


@pytest.mark.parametrize(
    "blueprint, path, heading",
    [
        (feed_dtf, "/", "Introduction"),
        (feed_dtf, "/index", "Introduction"),
        (feed_dtf, "/insights", "Insights"),
        (feed_dtf, "/services", "Services"),
        (feed_dtf, "/capabilities", "Capabilities"),
        (feed_dtf, "/contact", "General Contact"),
        (dtf, "/", "Introduction"),
        (dtf, "/index", "Introduction"),
        (dtf, "/insights", "Insights"),
        (dtf, "/capabilities", "Capabilities"),
        (dtf, "/services", "Services"),
        (dtf, "/contact", "General Contact"),
    ],
)
def test_dtf_page(blueprint, path, heading):
    response = _client(blueprint).get(path)
    assert response.status_code == 200
    assert response.mimetype == "text/html"
    page = BeautifulSoup(response.text, "html.parser")
    assert page.main.h1.get_text(strip=True) == heading
    assert page.header.find("a", href="/") is not None
    assert page.footer is not None


@pytest.fixture(params=[example_SPA, feed_spa], ids=["standalone", "feed"])
def spa(request):
    return _client(request.param)


@pytest.mark.parametrize(
    "category, items",
    [
        ("fruit", ["apple", "banana", "cherry"]),
        ("vegetables", ["onion", "cucumber"]),
        ("meat", ["sausage", "beef"]),
        ("unknown", []),
    ],
)
def test_food_by_category(spa, category, items):
    response = spa.get(f"/get_food/{category}")
    assert response.status_code == 200
    assert response.get_json() == items


@pytest.mark.parametrize(
    "endpoint, heading",
    [
        ("get_html_content", "Feature 3: Sub Item Page Data"),
        ("get_html_content_menu_based", "Feature 4: Sub Menu Item Page Data"),
    ],
)
def test_spa_fragment_renders_escaped_selection(spa, endpoint, heading):
    response = spa.get(f"/{endpoint}/A%20%26%20%3CB%3E")
    assert response.status_code == 200
    assert response.mimetype == "text/html"
    assert f"<h5>{heading}</h5>" in response.text
    assert "A &amp; &lt;B&gt;" in response.text


@pytest.fixture(params=[example_blueprint, feed_example], ids=["standalone", "feed"])
def example(request):
    return _client(request.param)


def test_example_default_page(example):
    response = example.get("/")
    assert response.status_code == 200
    assert "<h1>Example Blueprint</h1>" in response.text


def test_example_index_redirects_to_default_page(example):
    response = example.get("/index", follow_redirects=True)
    assert [hop.status_code for hop in response.history] == [308]
    assert response.request.path == "/"
    assert response.status_code == 200
    assert "<h1>Example Blueprint</h1>" in response.text


def test_example_missing_template(example):
    response = example.get("/missing-page")
    assert response.status_code == 404
    assert "Example Blueprint" not in response.text
