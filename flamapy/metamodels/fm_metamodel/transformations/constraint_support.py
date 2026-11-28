"""Constraints that the Boolean output formats and encodings cannot represent.

SPLOT, FeatureIDE XML, Clafer, the propositional-logic writer and the JSON serialisation write
only the Boolean (logical) constraints of a model, and the CNF and BDD encodings only reason over
them. Leaving the arithmetic, aggregate or string constraints out silently would describe a
different model, so the writers reject such models and the encodings warn (flamapy/flamapy#5).
"""
import warnings

from flamapy.core.exceptions import FlamaException
from flamapy.metamodels.fm_metamodel.models import Constraint, FeatureModel

MAX_SHOWN = 5  # constraints listed in a message


def non_boolean_constraints(feature_model: FeatureModel) -> list[Constraint]:
    """The constraints of the model that are not Boolean (arithmetic, aggregate, string)."""
    return [ctc for ctc in feature_model.get_constraints() if not ctc.is_logical_constraint()]


def describe_constraints(constraints: list[Constraint]) -> str:
    # Local import: uvl_writer imports from this package.
    from flamapy.metamodels.fm_metamodel.transformations.uvl_writer import (  # noqa: PLC0415  pylint: disable=import-outside-toplevel
        UVLWriter,
    )
    shown = [UVLWriter.serialize_constraint(ctc) for ctc in constraints[:MAX_SHOWN]]
    more = f' and {len(constraints) - MAX_SHOWN} more' if len(constraints) > MAX_SHOWN else ''
    return '; '.join(shown) + more


def reject_non_boolean_constraints(feature_model: FeatureModel, format_name: str) -> None:
    """Raise if the model has constraints that `format_name` cannot represent."""
    unsupported = non_boolean_constraints(feature_model)
    if unsupported:
        raise FlamaException(
            f'{format_name} cannot represent the {len(unsupported)} non-Boolean constraint(s) '
            f'of the model ({describe_constraints(unsupported)}); writing the model without '
            'them would describe a different model. The UVL writer keeps them.')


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
