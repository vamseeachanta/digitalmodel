import logging
import os
from digitalmodel.web.digitaltwinfeed.basic_auth import warn_if_basic_auth_closed

from flask import Flask, redirect, render_template, request, url_for
from flask_wtf import FlaskForm
from wtforms import SelectField, StringField, SubmitField
from wtforms.validators import DataRequired

def load_signing_key():
    """Return DIGITALTWINFEED_SECRET_KEY without a default or generated fallback."""
    # Keep this import local so tests can compile the function on its own.
    import os

    value = os.environ.get("DIGITALTWINFEED_SECRET_KEY")
    if value is None or not value.strip():
        raise RuntimeError(
            "DIGITALTWINFEED_SECRET_KEY must be set; the application does not start "
            "without it and the repository holds no value for it. For a development "
            "run, generate a fresh random value locally and export it in your shell: "
            "export DIGITALTWINFEED_SECRET_KEY=\"$(python -c 'import secrets; "
            "print(secrets.token_hex(32))')\"."
        )
    return value


# Flask app object
app = Flask(__name__)
app.config['JSONIFY_PRETTYPRINT_REGULAR'] = True
app.secret_key = load_signing_key()
warn_if_basic_auth_closed()


def register_blueprint(mod_name, is_service=True):
    """Register a Flask blueprint by dynamically importing its module.

    Args:
        mod_name: Name of the module to import and register as a blueprint.
        is_service: If True, registers under '/services/<mod_name>' URL prefix.
            If False, registers at the root URL. Defaults to True.
    """
    import sys

    from flask import Blueprint
    if mod_name not in sys.modules:
        EXTENSIONS_DIR = 'services'
        loaded_mod = __import__(EXTENSIONS_DIR + "." + mod_name + "." + mod_name, fromlist=[mod_name])
        for obj in vars(loaded_mod).values():
            if isinstance(obj, Blueprint):
                if is_service:
                    app.register_blueprint(obj, url_prefix='/services/{0}'.format(mod_name))
                else:
                    app.register_blueprint(obj)


blueprint_list = ['dtf']
for blueprint_item in blueprint_list:
    register_blueprint(blueprint_item, is_service=False)

blueprint_list = [
    'example_blueprint', 'todorestful', 'bseedata', 'example_SPA', 'BuoySALM', 'BuoyCALM', 'BuoyCoupled',
    'FixedWindTurbine', 'FloatingWindTurbine', 'OffshorePipeline', 'OffshoreRiser', 'Floaters', 'Metocean',
    'OnshorePipeline', 'FFS', 'Pipings', 'PressureVessels', 'Foundations', 'Fatigue', 'StockAnalysis',
    'PortfolioAnalysis', 'PlotlyPlot', 'AppMenuDropdown', 'AppMenuTextboxSubmit', 'GoMFields'
]
for blueprint_item in blueprint_list:
    print("Registering blue print : {}".format(blueprint_item))
    register_blueprint(blueprint_item, is_service=True)


# Blog resides in main app. Could not transfer to services folder as unable to set configuration properties
class MyForm(FlaskForm):
    """Simple form with a name field for blog-related pages.

    Attributes:
        name: A required string field for user input.
    """
    name = StringField('name', validators=[DataRequired()])


from flask_flatpages import FlatPages

FLATPAGES_AUTO_RELOAD = True
FLATPAGES_EXTENSION = '.md'
FLATPAGES_ROOT = 'blogs'
app.config.from_object(__name__)
blogs = FlatPages(app)


@app.route('/blog/<path:path>.html')
def page(path):
    """Render a single blog article page from flat files.

    Args:
        path: The URL path segment identifying the blog article.

    Returns:
        Rendered HTML template for the requested blog article.
    """
    context = {}
    context['brand'] = 'DigitalTwinFeed Logo'
    context['title'] = 'DTF | Blog'

    print("Page function running")
    blog = blogs.get_or_404(path)
    return render_template('blog_article.html', blog_article=blog, context=context)


@app.route('/blog', methods=['GET', 'POST'])
def blog():
    """Render the blog listing page with all available articles.

    Returns:
        Rendered HTML template displaying the blog index with all posts.
    """
    context = {}
    context['brand'] = 'DigitalTwinFeed Logo'
    context['title'] = 'DTF | Blog'
    form = MyForm()

    return render_template('blog.html', context=context, blogs=blogs, form=form)


if __name__ == '__main__':
    # The Werkzeug debugger runs arbitrary code, so it is opt-in and the
    # development server binds to loopback only (#2453).
    app.run(host="127.0.0.1", debug=os.environ.get("DIGITALTWINFEED_DEBUG") == "1")
else:
    gunicorn_logger = logging.getLogger('gunicorn.error')
    app.logger.handlers = gunicorn_logger.handlers
    app.logger.setLevel(gunicorn_logger.level)
