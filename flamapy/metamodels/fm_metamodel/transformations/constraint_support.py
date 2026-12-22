"""Constraints that the Boolean output formats and encodings cannot represent.

SPLOT, FeatureIDE XML, Clafer, the propositional-logic writer and the JSON serialisation write
only the Boolean (logical) constraints of a model, and the CNF and BDD encodings only reason over
them. Leaving the arithmetic, aggregate or string constraints out silently would describe a
different model, so the writers reject such models and the encodings warn (flamapy/flamapy#5).
A writer called with ``boolean_only=True`` writes the Boolean part of the model instead, with a
warning and, where the format has comments, a note in the file.
"""
import warnings

from flamapy.core.exceptions import FlamaException
from flamapy.metamodels.fm_metamodel.models import Constraint, FeatureModel

MAX_SHOWN = 5  # constraints listed in a message


def non_boolean_constraints(feature_model: FeatureModel) -> list[Constraint]:
    """The constraints of the model that are not Boolean (arithmetic, aggregate, string, or
    on an attribute)."""
    boolean = {id(ctc) for ctc in feature_model.get_logical_constraints()}
    return [ctc for ctc in feature_model.get_constraints() if id(ctc) not in boolean]


def describe_constraints(constraints: list[Constraint]) -> str:
    # Local import: uvl_writer imports from this package.
    from flamapy.metamodels.fm_metamodel.transformations.uvl_writer import (  # noqa: PLC0415  pylint: disable=import-outside-toplevel
        UVLWriter,
    )
    shown = [UVLWriter.serialize_constraint(ctc) for ctc in constraints[:MAX_SHOWN]]
    more = f' and {len(constraints) - MAX_SHOWN} more' if len(constraints) > MAX_SHOWN else ''
    return '; '.join(shown) + more


def reject_non_boolean_constraints(feature_model: FeatureModel, format_name: str,
                                   boolean_only: bool = False) -> str:
    """Raise if the model has constraints that `format_name` cannot represent.

    With `boolean_only`, warn instead, and return a note naming the constraints left out (an
    empty string when there are none) for the writer to put in the file where it can.
    """
    unsupported = non_boolean_constraints(feature_model)
    if not unsupported:
        return ''
    described = describe_constraints(unsupported)
    if not boolean_only:
        raise FlamaException(
            f'{format_name} cannot represent the {len(unsupported)} non-Boolean constraint(s) '
            f'of the model ({described}); writing the model without them would describe a '
            'different model. The UVL writer keeps them; boolean_only=True writes the Boolean '
            'part of the model.')
    warnings.warn(
        f'{format_name} writes only the Boolean part of the model: its {len(unsupported)} '
        f'non-Boolean constraint(s) are left out ({described}).', UserWarning, stacklevel=3)
    return (f'Boolean part of the model only: {len(unsupported)} non-Boolean constraint(s) '
            f'left out ({described}).')


def xml_comment(text: str) -> str:
    """`text` made safe for an XML comment, which cannot contain '--'."""
    while '--' in text:
        text = text.replace('--', '- -')
    return text


def warn_non_boolean_constraints(feature_model: FeatureModel, encoding: str,
                                 stacklevel: int = 3) -> None:
    """Warn that `encoding` leaves out the non-Boolean constraints of the model, if any."""
    unsupported = non_boolean_constraints(feature_model)
    if unsupported:
        warnings.warn(
            f'The {encoding} leaves out the {len(unsupported)} non-Boolean constraint(s) of the '
            f'model ({describe_constraints(unsupported)}), so results computed on it are not '
            'exact for this model. The Z3 backend reasons over them.',
            UserWarning, stacklevel=stacklevel)
    warn_feature_cardinalities(feature_model, encoding, stacklevel + 1)


def warn_feature_cardinalities(feature_model: FeatureModel, encoding: str,
                               stacklevel: int = 3) -> None:
    """Warn that `encoding` ignores the feature cardinalities of the model, if any: no backend
    analyses them, so a `[0..2]` feature counts as an ordinary one."""
    multiple = [feature.name for feature in feature_model.get_features()
                if feature.is_multifeature()]
    if multiple:
        shown = ', '.join(multiple[:MAX_SHOWN])
        more = f' and {len(multiple) - MAX_SHOWN} more' if len(multiple) > MAX_SHOWN else ''
        warnings.warn(
            f'The {encoding} ignores the cardinality of {len(multiple)} feature(s) of the model '
            f'({shown}{more}), so results computed on it are not exact for this model.',
            UserWarning, stacklevel=stacklevel)
