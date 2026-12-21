"""
Validate command - Validate OrcaFlex files

Neither check is implemented yet. Each command fails with a non-zero exit
status and a message on stderr, so a calling script cannot read the absence
of a check as a pass.
"""

import click


class NotImplementedCheck(click.ClickException):
    """A validation check that does not exist yet; exits with status 2."""

    exit_code = 2


@click.group(name='validate')
def validate():
    """Validate OrcaFlex files"""
    pass


@validate.command(name='rao')
@click.option('--file', type=click.Path(exists=True), required=True, help='RAO file to validate')
@click.pass_context
def validate_rao(ctx, file):
    """Validate RAO file format and data (not yet implemented; exits 2)"""
    raise NotImplementedCheck(
        f"RAO validation is not implemented; {file} was not validated."
    )


@validate.command(name='matrix')
@click.option('--file', type=click.Path(exists=True), required=True, help='YAML file with matrices')
@click.pass_context
def validate_matrix(ctx, file):
    """Validate matrix structures (tensors, AMD) (not yet implemented; exits 2)"""
    raise NotImplementedCheck(
        f"Matrix validation is not implemented; {file} was not validated."
    )
