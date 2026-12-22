"""What makes a feature model malformed: readable, but not clear about what its author meant.

A repeated feature name or attribute, or a constraint on something that is not declared, has no
single meaning, so an analysis would have to guess. This is unrelated to satisfiability: a
well-formed model may have no products, and these checks never look at that.

An attribute that a feature uses without declaring it (``Pizza.Price == sum(Price, Pizza)``) is
fine as long as some feature declares an attribute with that name: published models use it to
define computed values.
"""
from collections import Counter, defaultdict
from typing import Iterable, Optional

from flamapy.core.exceptions import MalformedModelError
from flamapy.core.models.ast import ASTOperation, Node
from flamapy.metamodels.fm_metamodel.models.feature_model import Constraint, FeatureModel

MAX_SHOWN = 5  # problems listed in a message


def at_lines(lines: Iterable[int]) -> str:
    """' (lines 4 and 7)', or nothing when the lines are not known."""
    numbers = [str(line) for line in lines]
    if not numbers:
        return ''
    if len(numbers) == 1:
        return f' (line {numbers[0]})'
    return f" (lines {', '.join(numbers[:-1])} and {numbers[-1]})"


def times(count: int) -> str:
    return 'twice' if count == 2 else f'{count} times'  # noqa: PLR2004


class DeclaredNames:
    """The features and attributes that the constraints of a model can refer to."""

    def __init__(self, feature_model: FeatureModel) -> None:
        self.features: set[str] = set()
        self.attributes: set[str] = set()
        for feature in feature_model.get_features():
            self.features.add(feature.name)
            self.attributes.update(attribute.name for attribute in feature.get_attributes())

    def is_attribute_of_feature(self, name: str) -> bool:
        """Whether the name is 'Feature.attribute' (both parts may contain dots)."""
        return name not in self.features and self.feature_of(name) is not None

    def feature_of(self, name: str) -> Optional[str]:
        """The feature that a name of a constraint refers to: 'Feature' or 'Feature.attribute'."""
        if name in self.features:
            return name
        end = name.find('.')
        while end != -1:
            if name[:end] in self.features and name[end + 1:] in self.attributes:
                return name[:end]
            end = name.find('.', end + 1)
        return None

    def undeclared(self, constraint: Constraint) -> list[str]:
        """The names used in a constraint that nothing in the model declares."""
        found: list[str] = []
        stack: list[tuple[Optional[Node], bool]] = [(constraint.ast.root, False)]
        while stack:
            node, aggregated = stack.pop()
            if node is None:
                continue
            if node.is_op():
                # The first operand of sum/avg is the name of an attribute.
                aggregates = node.data in (ASTOperation.SUM, ASTOperation.AVG)
                stack += [(node.right, False), (node.left, aggregates)]
            elif self._is_reference(node) and not (
                    node.data in self.features or self.is_attribute_of_feature(node.data)
                    or (aggregated and node.data in self.attributes)):
                found.append(node.data)
        return list(dict.fromkeys(found))

    @staticmethod
    def _is_reference(node: Node) -> bool:
        return (isinstance(node.data, str) and not node.is_literal()
                and not node.data.startswith("'"))


def find_malformations(feature_model: FeatureModel) -> list[str]:
    """The problems of a model built by any reader, without the line numbers that only the
    reader knows. An empty list means that the model is well formed."""
    features = feature_model.get_features()
    problems = [f"feature '{name}' is declared {times(count)}"
                for name, count in Counter(f.name for f in features).items() if count > 1]
    for feature in features:
        repeated = Counter(attribute.name for attribute in feature.get_attributes())
        problems += [f"attribute '{name}' of feature '{feature.name}' is declared {times(count)}"
                     for name, count in repeated.items() if count > 1]
    declared = DeclaredNames(feature_model)
    users: dict[str, int] = defaultdict(int)
    for constraint in feature_model.get_constraints():
        for name in declared.undeclared(constraint):
            users[name] += 1
    problems += [undeclared_problem(name, count) for name, count in users.items()]
    return problems


def undeclared_problem(name: str, count: int, lines: Iterable[int] = ()) -> str:
    verb = 'a constraint uses' if count == 1 else f'{count} constraints use'
    return f"{verb} '{name}', which is not declared{at_lines(lines)}"


def describe_malformations(problems: list[str]) -> str:
    more = f'; and {len(problems) - MAX_SHOWN} more' if len(problems) > MAX_SHOWN else ''
    return '; '.join(problems[:MAX_SHOWN]) + more


def malformed_model_error(problems: list[str]) -> MalformedModelError:
    return MalformedModelError(
        f'Malformed model: {describe_malformations(problems)}. Correct the model, or pass '
        'allow_malformed_model=True to analyse it anyway, with results that may not be exact.')
