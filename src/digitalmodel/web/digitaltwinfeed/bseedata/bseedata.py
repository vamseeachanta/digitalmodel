# TODO Parametrize dropdown choice as part of URL
"""BSEE Data blueprint for Bureau of Safety and Environmental Enforcement data.

Provides a Flask blueprint with dropdown-based field selection for
browsing and downloading BSEE offshore field data.
"""

import json
import os
from pathlib import Path

from flask import Blueprint, abort, render_template, request, session
from flask_httpauth import HTTPBasicAuth
from flask_restful import Api
from flask_wtf import FlaskForm
from wtforms import SelectField, SubmitField

auth = HTTPBasicAuth()

AppName = os.path.basename(__file__).split('.')[0]
AppBlueprint = Blueprint(AppName, __name__, template_folder='templates', static_folder='static')
api = Api(AppBlueprint)

menu_items = [
    {
        'id': 'fieldData',
        'href': 'fieldData',
        'alias': 'Field Data',
    },
    {
        'id': 'productionData',
        'href': 'productionData',
        'alias': 'Production',
    },
    {
        'id': 'wellData',
        'href': 'wellData',
        'alias': 'Well Data',
    },
    {
        'id': 'reservesData',
        'href': 'reservesData',
        'alias': 'Reserves',
    },
    {
        'id': 'methodology',
        'href': 'methodology',
        'alias': 'Methodology',
    },
]
default_menu_item_id = menu_items[0]['id']
DATA_DIR = Path("services") / AppName / "static" / AppName / "data"


class dropDownSelectionForm(FlaskForm):
    """Form with a dropdown for selecting BSEE fields and a download button.

    Attributes:
        dropDownSelection: SelectField for choosing from available BSEE fields.
        downloadFieldData: Submit button to download field data as CSV.
    """
    dropDownSelection = SelectField('Select Field:', render_kw={
        'onchange': 'this.form.submit()', 'class': 'browser-default custom-select'
    })
    downloadFieldData = SubmitField(label='Download as CSV', render_kw={"onclick": ""})


@AppBlueprint.route('/', methods=['GET', 'POST'])
def index():
    """Render the BSEE data index page with field selection dropdown.

    Returns:
        Rendered HTML template with dropdown form and context data.
    """
    return _render_field("index")


@AppBlueprint.route('/<selectedMenuID>', methods=['GET', 'POST'])
def app_menuitem(selectedMenuID):
    """Render a specific BSEE data menu item page.

    Args:
        selectedMenuID: The menu item identifier to render.

    Returns:
        Rendered HTML template for the selected menu item.
    """
    return _render_field(selectedMenuID)


def _render_field(page):
    """Keep only the selected field name in the session. Reload the file for each view."""
    files = {path.stem: path for path in DATA_DIR.glob("*.json")}
    form = dropDownSelectionForm()
    form.dropDownSelection.choices = ["", *files]
    if request.method == "POST":
        selected = form.dropDownSelection.data
        if selected not in files:
            abort(400)
        session["bsee_field"] = selected
    selected = session.get("bsee_field")
    if selected not in files:
        if page != "index":
            abort(400)
        selected = None
    form.dropDownSelection.data = selected
    context = {
        "AppName": AppName, "AppNameAlias": "BSEE Data", "title": "BSEE Data",
        "FieldName": selected, "form_submitted_value": selected,
        "data": json.loads(files[selected].read_text(encoding="utf-8")) if selected else None,
        "menu_items": menu_items if selected else None,
    }
    return render_template(f"{AppName}/{page}.html", form=form, context=context)
