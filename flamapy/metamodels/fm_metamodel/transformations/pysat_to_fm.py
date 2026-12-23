import functools
from importlib.util import find_spec
from typing import TYPE_CHECKING, Optional, Union

from flamapy.core.models.ast import AST, Node, ASTOperation
from flamapy.core.transformations import ModelToModel
from flamapy.core.exceptions import FlamaException, PluginNotFound
from flamapy.metamodels.fm_metamodel.models.feature_model import (
    FeatureModel,
    Constraint,
    Feature,
    Relation,
)

if TYPE_CHECKING:  # the SAT plugin is optional, and the framework imports this module without it
    from flamapy.metamodels.pysat_metamodel.models import PySATModel


class PysatToFM(ModelToModel):
    """Rebuild a flat feature model (every feature optional under the root, every clause a
    cross-tree constraint) from a SAT model.

    The root is a feature that a unit clause selects. A formula without one (any DIMACS file)
    gets an abstract root of its own, which is in every configuration.

    Only SAT models whose variables are all features can be converted: Tseytin auxiliary
    variables (``cnf_method='tseytin'``, or ``'auto'`` on constraints that would blow up when
    expanded) have no feature to map to, so such models are refused with an explanation.
    """

    @staticmethod
    def get_source_extension() -> str:
        return 'pysat'

    @staticmethod
    def get_destination_extension() -> str:
        return 'fm'

    def __init__(self, source_model: 'PySATModel') -> None:
        if find_spec('flamapy.metamodels.pysat_metamodel') is None:
            raise PluginNotFound('PysatToFM needs the SAT plugin: pip install flamapy-sat')
        self.source_model: 'PySATModel' = source_model
        self.counter: int = 1
        self.destination_model: Optional[FeatureModel] = None

    def transform(self) -> FeatureModel:
        auxiliary = getattr(self.source_model, 'auxiliary_variables', None)
        if auxiliary:
            raise FlamaException(
                f'The SAT model has {len(auxiliary)} Tseytin auxiliary variables, which do not '
                f"correspond to features. Build it with FmToPysat(fm, cnf_method='distributive') "
                f'to convert it back to a feature model.')
        # Create the tree with the root and all children as optional features
        root_feature, root_clause = self._identify_root()
        children_features = [Feature(v) 
                             for v in self.source_model.variables.keys()
                             if v != root_feature.name]
        for child in children_features:
            child.parent = root_feature
            optional_relation = Relation(root_feature, [child], 0, 1)
            root_feature.add_relation(optional_relation)

        # Create the constraints from the clauses
        count = 1
        constraints = []
        for clause in self.source_model.get_all_clauses():
            if list(clause) != root_clause:
                node = functools.reduce(lambda left, right: Node(ASTOperation.OR,
                                        self._get_node_from_clause_term(left),
                                        self._get_node_from_clause_term(right)),
                                        clause[1:], self._get_node_from_clause_term(clause[0]))
                constraints.append(Constraint(f'CTC{count}', AST(node)))
                count += 1

        feature_model = FeatureModel(root_feature, constraints)
        self.destination_model = feature_model
        return feature_model

    def _identify_root(self) -> tuple[Feature, Optional[list[int]]]:
        """The root and the unit clause that selects it (None for a root added here)."""
        for clause in self.source_model.get_all_clauses():
            if len(clause) == 1 and clause[0] > 0:
                return Feature(self.source_model.features[clause[0]]), list(clause)
        name = 'Root'
        while name in self.source_model.variables:
            name += '_'
        return Feature(name, is_abstract=True), None

    def _get_node_from_clause_term(self, term: Union[Node, int]) -> Node:
        if isinstance(term, Node):
            return term
        name = self.source_model.features[abs(term)]
        return Node(name) if term >= 0 else Node(ASTOperation.NOT, Node(name))
