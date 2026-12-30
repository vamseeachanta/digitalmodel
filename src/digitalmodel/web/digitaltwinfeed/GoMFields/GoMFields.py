"""Gulf of Mexico Fields blueprint for BSEE field data analysis.

Provides Flask routes for GoM block lookup, production data display,
and interactive chart rendering using BSEE database records.
"""

import json
import os
import traceback

import pandas as pd
from flask import (Blueprint, abort, current_app, flash, jsonify, make_response, redirect, render_template, request,
                   url_for)
from flask_httpauth import HTTPBasicAuth
from flask_restful import (Api, Resource, fields, marshal, marshal_with, reqparse)
from flask_wtf import FlaskForm
from wtforms import StringField, SubmitField, validators

from services.GoMFields.gom_fields_components import GoMFieldsComponents
from services.GoMFields.GoMFieldsCharts import GoMFieldsCharts

gom_fc = GoMFieldsComponents(cfg=None)
gom_charts = GoMFieldsCharts()

auth = HTTPBasicAuth()

AppName = os.path.basename(__file__).split('.')[0]
AppBlueprint = Blueprint(AppName, __name__, template_folder='templates')
api = Api(AppBlueprint)

form_submit_variable = 'textboxInput'

app_choice_list_from_db = gom_fc.get_gom_field_list_from_db()


def set_up_app(choices=app_choice_list_from_db):
    """Initialize the application context with default GoM fields configuration.

    Args:
        choices: List of available GoM block identifiers. Defaults to database list.

    Returns:
        dict: The initialized context dictionary.
    """
    context = {}
    context['AppName'] = AppName
    context['AppNameAlias'] = 'GoM Blocks'
    context['title'] = 'GoM Blocks'
    context['choices'] = choices
    context['data'] = None
    context['menu_items'] = None
    context['form_submitted_value'] = None
    context['cfg'] = {}
    return context



class textBoxSubmitForm(FlaskForm):
    """Form with a text input for GoM block identifier entry.

    Attributes:
        textboxInput: Required string field for GoM block input.
        submit: Submit button to trigger data lookup.
    """
    textboxInput = StringField('GoM Block: ', [validators.DataRequired()])
    submit = SubmitField('Submit')


@AppBlueprint.route('/', methods=['GET', 'POST'])
def index():
    """Render the GoM Fields index page or process block submission.

    Returns:
        Rendered index template on GET, redirect to block analysis on POST.
    """
    current_app.logger.debug("function name: {}; http request :{}".format('index', request.method))

    if request.method in ['GET']:
        context = set_up_app()
        form = textBoxSubmitForm(request.form)
        template_path = AppName + '/' + 'index.html'
        return render_template(template_path, form=form, context=context)

    if request.method in ['POST']:
        user_selected_choice = get_form_submitted_value()
        url_path = url_for(AppName + '.' + 'app_menuitem',
                           user_selected_choice=user_selected_choice,
                           selectedMenuID='summary',
                           _external=True)
        return redirect(url_path, code=302)


@AppBlueprint.route('/<user_selected_choice>', methods=['GET'])
def app_user_selected_choice(user_selected_choice):
    """Redirect a bare GoM block URL to the summary menu item.

    Args:
        user_selected_choice: GoM block identifier string.

    Returns:
        Redirect response to the block's summary page.
    """
    current_app.logger.debug("function name: {}; http request :{}".format('app_ticker', request.method))

    url_path = url_for(AppName + '.' + 'app_menuitem',
                       user_selected_choice=user_selected_choice,
                       selectedMenuID='summary',
                       _external=True)
    return redirect(url_path, code=302)


@AppBlueprint.route('/<user_selected_choice>/<selectedMenuID>', methods=['GET', 'POST'])
def app_menuitem(user_selected_choice, selectedMenuID):
    """Render a specific GoM field analysis menu item page.

    Args:
        user_selected_choice: GoM block identifier string.
        selectedMenuID: The menu item identifier to render.

    Returns:
        Rendered HTML template for the selected analysis view.
    """
    current_app.logger.debug("function name: {}; http request :{}".format('app_menuitem', request.method))

    if request.method in ['POST']:
        user_selected_choice = get_form_submitted_value()
        url_path = url_for(AppName + '.' + 'app_menuitem',
                           user_selected_choice=user_selected_choice,
                           selectedMenuID=selectedMenuID,
                           _external=True)
        return redirect(url_path, code=302)

    context = assign_data_and_update_menu_items(user_selected_choice)

    form = textBoxSubmitForm(request.form)
    template_path = AppName + '/' + selectedMenuID + '.html'
    return render_template(template_path, form=form, context=context)


def get_form_submitted_value():
    """Reject a missing or blank selection before building the redirect."""
    value = request.form.get(form_submit_variable, '').strip()
    if not value:
        abort(400)
    return value


def assign_data_and_update_menu_items(user_selected_choice=None, test_flag=False):
    """Load GoM field data from database and update context with analysis results.

    Args:
        user_selected_choice: GoM block identifier to analyze. Defaults to None.
        test_flag: If True, suppresses logging for test environments.
    """
    if not user_selected_choice or not user_selected_choice.strip() or user_selected_choice not in app_choice_list_from_db:
        abort(404)
    context = set_up_app()
    context['form_submitted_value'] = user_selected_choice
    context['data'] = {}
    context['title'] = user_selected_choice
    context['error'] = True
    try:
        data_df, data_dict = gom_fc.get_data_for_UI(gom_block=user_selected_choice)
        if not data_dict.get('field_summary'):
            return context
        context['cfg'] = data_dict
        context['plot_data'] = gom_charts.get_plot_data(data_df)
    except Exception:
        if not test_flag:
            current_app.logger.exception("Unable to load %s results", AppName)
        return context
    context['error'] = False
    if not test_flag:
        context['menu_items'] = get_menu_items(user_selected_choice)
    return context


def get_menu_items(user_selected_choice):
    """Generate navigation menu items with URLs for the given GoM block.

    Args:
        user_selected_choice: GoM block identifier for URL generation.

    Returns:
        list: List of menu item dictionaries with id, href, and alias.
    """
    current_app.logger.debug("Update menu urls for :{}".format(user_selected_choice))
    menu_items = [
        {
            'id': 'summary',
            'href': "{}/summary",
            'alias': 'Summary',
        },
        {
            'id': 'production',
            'href': '{}/production',
            'alias': 'Production',
        },
        {
            'id': 'well',
            'href': '{}/well',
            'alias': 'Well',
        },
        # {
        #     'id': 'reserves',
        #     'href': '{}/reserves',
        #     'alias': 'Reserves',
        # },
        {
            'id': 'updates',
            'href': '{}/updates',
            'alias': 'Updates',
        },
    ]
    for menu_item in menu_items:
        menu_item['href'] = url_for(AppName + '.' + 'app_menuitem',
                                    user_selected_choice=user_selected_choice,
                                    selectedMenuID=menu_item['id'],
                                    _external=True)
    return menu_items
