"""A solver-agnostic CNF (clause set) of a feature model.

`ClauseSet` is a lightweight data holder — the clauses plus the variable/feature maps — that any
plugin can build from a feature model without depending on a SAT solver. It is deliberately NOT a
``VariabilityModel`` (it is not a discoverable metamodel) and the encoder lives here as a
classmethod builder rather than as a transformation (flamapy transformations are m2m/t2m/m2t).

The SAT plugin (`FmToPysat`) and the compilation/counting plugins (sdd, dnnf, sharpsat) all build
their representation from this single encoding.
"""
import math
from dataclasses import dataclass, field
from typing import Any, Callable, Optional

from flamapy.core.exceptions import FlamaException
from flamapy.core.models.ast import AST, ASTOperation, Node

from flamapy.metamodels.fm_metamodel.models.feature_model import (
    FeatureModel,
    Feature,
    Relation,
    Constraint,
)
from flamapy.metamodels.fm_metamodel.models.group_clauses import (
    MAX_GROUP_CLAUSES,
    at_least_count,
    at_least_sets,
    at_most_count,
    at_most_sets,
    group_bounds,
)


# The encoding every CNF consumer uses unless told otherwise (FmToPysat, FmToDiagPysat, FmToSDD,
# FmToSharpSAT, FmToDDNNF): import it rather than repeating the literal.
DEFAULT_CNF_METHOD = 'auto'


@dataclass
class ClauseSet:
    """CNF encoding of a feature model as signed-integer clauses plus name/id maps."""

    clauses: list[list[int]] = field(default_factory=list)
    variables: dict[str, int] = field(default_factory=dict)   # feature name -> variable id
    features: dict[int, str] = field(default_factory=dict)    # variable id -> feature name
    auxiliary_variables: set[int] = field(default_factory=set)  # aux ids (non-feature)
    original_model: Optional[FeatureModel] = None
    # Provenance: the clauses grouped by their source (root feature / relation / constraint),
    # labelled by ``str(source)``. Needed by diagnosis (clause → constraint mapping); ignored by
    # consumers that only want the flat clause list.
    clause_groups: list[tuple[str, list[list[int]]]] = field(default_factory=list)

    def feature_variables(self) -> list[int]:
        """Variable ids that correspond to features (excludes Tseytin auxiliaries)."""
        return list(self.features.keys())

    @classmethod
    def from_feature_model(
        cls, feature_model: FeatureModel, cnf_method: str = DEFAULT_CNF_METHOD
    ) -> 'ClauseSet':
        """Encode ``feature_model`` into CNF.

        ``cnf_method`` controls how cross-tree constraints are turned into clauses, and whether
        large [min..max] groups may use a counter with auxiliary variables (all but
        ``'distributive'``, see `group_clauses`):
        ``'distributive'`` expands them directly, ``'tseytin'`` introduces auxiliary variables
        for a compact, model-count-preserving encoding, and ``'auto'`` (the default since 2.9)
        decides per constraint: it expands a constraint directly unless the expansion would be
        larger than its Tseytin encoding (see `distributive_clause_count`), so only constraints
        that blow up (e.g. disjunctions of conjunctions, wide equivalences) get auxiliary
        variables. On the SoSyM benchmark corpus ``'auto'`` encodes 1,409 of 1,538 models exactly
        as ``'distributive'`` does; on the other 129 it produces fewer clauses (never more than
        7,000 where the expansion reaches 51,000), encodes 2.5x faster and gives the same
        results for every operation.
        """
        if cnf_method not in CNF_METHODS:
            raise FlamaException(f'Unknown cnf_method {cnf_method!r}; expected one of '
                                 f'{", ".join(CNF_METHODS)}.')
        return _Encoder(cnf_method).encode(feature_model)


CNF_METHODS = ('distributive', 'tseytin', 'auto')
BINARY = 2


# Clause counts of (P op Q) and of its negation, from the counts of P and Q in both polarities,
# following flamapy's rewriting (simplify_formula): P => Q as !P | Q, P excludes Q as !P | !Q,
# P <=> Q as (P => Q) & (Q => P), P xor Q as (P & !Q) | (!P & Q). A conjunction adds the clauses
# of its operands, a disjunction multiplies them.
_COUNT_RULES: dict[ASTOperation, Callable[[int, int, int, int], tuple[int, int]]] = {
    ASTOperation.AND: lambda ap, an, bp, bn: (ap + bp, an * bn),
    ASTOperation.OR: lambda ap, an, bp, bn: (ap * bp, an + bn),
    ASTOperation.IMPLIES: lambda ap, an, bp, bn: (an * bp, ap + bn),
    ASTOperation.REQUIRES: lambda ap, an, bp, bn: (an * bp, ap + bn),
    ASTOperation.EXCLUDES: lambda ap, an, bp, bn: (an * bn, ap + bp),
    ASTOperation.EQUIVALENCE: lambda ap, an, bp, bn: (an * bp + ap * bn, ap * bp + an * bn),
    ASTOperation.XOR: lambda ap, an, bp, bn: ((ap + bn) * (an + bp), an * bp + ap * bn),
}


def distributive_clause_count(ast: AST) -> Optional[int]:
    """Number of clauses the distributive CNF expansion of `ast` produces, computed without
    building it (duplicates and subsumed clauses are not removed, as in the expansion itself).

    Each node is counted for both polarities (see _COUNT_RULES), in one iterative pass, so deep
    constraints do not hit the recursion limit. Returns None for non-propositional operators.
    """
    pos: dict[int, int] = {}
    neg: dict[int, int] = {}
    stack: list[tuple[Node, bool]] = [(ast.root, False)]
    while stack:
        node, expanded = stack.pop()
        if node.is_term():
            pos[id(node)] = neg[id(node)] = 1
            continue
        children = [child for child in (node.left, node.right) if child is not None]
        if not expanded:
            stack.append((node, True))
            stack.extend((child, False) for child in children)
            continue
        if any(id(child) not in pos for child in children):
            return None
        if node.data == ASTOperation.NOT:
            pos[id(node)], neg[id(node)] = neg[id(children[0])], pos[id(children[0])]
        elif node.data in _COUNT_RULES and len(children) == BINARY:
            left, right = children
            pos[id(node)], neg[id(node)] = _COUNT_RULES[node.data](
                pos[id(left)], neg[id(left)], pos[id(right)], neg[id(right)])
        else:
            return None
    return pos[id(ast.root)]


def tseytin_clause_estimate(ast: AST) -> int:
    """Approximate size of the Tseytin encoding: about three clauses per operator, plus one."""
    return 3 * sum(1 for _ in ast.get_operators()) + 1


def use_tseytin(ast: AST) -> bool:
    """The `auto` rule: Tseytin when the distributive expansion would be larger."""
    count = distributive_clause_count(ast)
    return count is not None and count > tseytin_clause_estimate(ast)


class _Encoder:
    """Builds the clauses of a ClauseSet, one source (root, relation, constraint) at a time."""

    def __init__(self, cnf_method: str) -> None:
        self.cnf_method = cnf_method
        self.counter = 1
        self.variables: dict[str, int] = {}
        self.features: dict[int, str] = {}
        self.clauses: list[list[int]] = []
        self.auxiliary_variables: set[int] = set()
        self.clause_groups: list[tuple[str, list[list[int]]]] = []

    def encode(self, feature_model: FeatureModel) -> ClauseSet:
        # Only the logical constraints are encoded; say so when others are left out (#5).
        from flamapy.metamodels.fm_metamodel.transformations.constraint_support import (  # noqa: PLC0415  pylint: disable=import-outside-toplevel,cyclic-import
            warn_non_boolean_constraints,
        )
        warn_non_boolean_constraints(feature_model, 'CNF encoding', stacklevel=5)
        for feature in feature_model.get_features():
            self._add_feature(feature)
        self._add_root(feature_model.root)
        for relation in feature_model.get_relations():
            self._add_relation(relation)
        for constraint in feature_model.get_logical_constraints():
            self._add_constraint(constraint)
        return ClauseSet(
            clauses=self.clauses,
            variables=self.variables,
            features=self.features,
            auxiliary_variables=self.auxiliary_variables,
            original_model=feature_model,
            clause_groups=self.clause_groups,
        )

    def _get_variable(self, name: str) -> int:
        if name not in self.variables:
            raise FlamaException(f'Feature {name} is not in the model')
        return self.variables[name]

    def _add_feature(self, feature: Feature) -> None:
        if feature.name not in self.variables:
            self.variables[feature.name] = self.counter
            self.features[self.counter] = feature.name
            self.counter += 1

    def _add_root(self, feature: Feature) -> None:
        clause = [self._get_variable(feature.name)]
        self.clauses.append(clause)
        self.clause_groups.append((str(feature), [clause]))

    def _add_mandatory_relation(self, relation: Relation) -> list[list[int]]:
        parent = self._get_variable(relation.parent.name)
        child = self._get_variable(relation.children[0].name)
        return [[-parent, child], [-child, parent]]

    def _add_optional_relation(self, relation: Relation) -> list[list[int]]:
        parent = self._get_variable(relation.parent.name)
        child = self._get_variable(relation.children[0].name)
        return [[-child, parent]]

    def _add_or_relation(self, relation: Relation) -> list[list[int]]:
        parent = self._get_variable(relation.parent.name)
        alt = [-parent] + [self._get_variable(c.name) for c in relation.children]
        clauses = [alt]
        for child in relation.children:
            clauses.append([-self._get_variable(child.name), parent])
        return clauses

    def _add_alternative_relation(self, relation: Relation) -> list[list[int]]:
        parent = self._get_variable(relation.parent.name)
        alt = [-parent] + [self._get_variable(c.name) for c in relation.children]
        clauses = [alt]
        for i, _ in enumerate(relation.children):
            for j in range(i + 1, len(relation.children)):
                if i != j:
                    clauses.append([
                        -self._get_variable(relation.children[i].name),
                        -self._get_variable(relation.children[j].name),
                    ])
            clauses.append([-self._get_variable(relation.children[i].name), parent])
        return clauses

    def _add_constraint_relation(self, relation: Relation) -> list[list[int]]:
        """A [min..max] group. A bound that would need too many clauses over the features alone
        is stated on a counter of the selected children instead (never with 'distributive',
        which does not add variables)."""
        parent = self._get_variable(relation.parent.name)
        children = list(dict.fromkeys(self._get_variable(c.name) for c in relation.children))
        card_min, card_max = group_bounds(relation)
        size = len(children)
        # Every selected child implies the parent: one binary clause per child.
        clauses = [[-child, parent] for child in children]
        limit = math.inf if self.cnf_method == 'distributive' else MAX_GROUP_CLAUSES
        count_min = at_least_count(size, card_min) > limit
        count_max = at_most_count(size, card_max) > limit
        if not count_min:
            clauses += [[-parent, *some] for some in at_least_sets(children, card_min)]
        if not count_max:
            clauses += [[-child for child in some] for some in at_most_sets(children, card_max)]
        if count_min or count_max:
            top = max(card_min if count_min else 0, card_max + 1 if count_max else 0)
            gates, at_least = self._add_counter(children, top)
            clauses += gates
            if count_min:
                clauses.append([-parent, at_least[card_min]])
            if count_max:
                clauses.append([-at_least[card_max + 1]])
        return clauses

    def _add_counter(self, literals: list[int], top: int) -> tuple[list[list[int]], dict[int, int]]:
        """A sequential counter: the clauses that define it, and for each j in 1..top the
        variable that says that at least j literals are true.

        Each variable is equivalent to its definition, as Tseytin gates are, so an assignment of
        the features determines the auxiliary variables and the number of models is kept.
        """
        clauses: list[list[int]] = []
        previous: dict[int, int] = {}  # j -> "at least j of the literals seen so far"
        for seen, literal in enumerate(literals, start=1):
            current: dict[int, int] = {}
            for j in range(1, min(seen, top) + 1):
                if seen == 1:
                    current[j] = literal
                    continue
                # current[j] <=> previous[j] | (literal & previous[j - 1]), where previous[0]
                # is true and previous[seen] is false.
                gate = self._new_auxiliary()
                current[j] = gate
                already = [previous[j]] if j in previous else []
                before = [previous[j - 1]] if j > 1 else []
                clauses += [[-variable, gate] for variable in already]
                clauses.append([-literal, *(-variable for variable in before), gate])
                clauses.append([-gate, *already, literal])
                if before:
                    clauses.append([-gate, *already, *before])
            previous = current
        return clauses, previous

    def _add_relation(self, relation: Relation) -> None:
        if relation.is_mandatory():
            clauses = self._add_mandatory_relation(relation)
        elif relation.is_optional():
            clauses = self._add_optional_relation(relation)
        elif relation.is_or():
            clauses = self._add_or_relation(relation)
        elif relation.is_alternative():
            clauses = self._add_alternative_relation(relation)
        else:
            clauses = self._add_constraint_relation(relation)
        self.clauses.extend(clauses)
        self.clause_groups.append((str(relation), clauses))

    def _allocate_auxiliary(self, aux_names: list[str]) -> dict[str, int]:
        aux_map: dict[str, int] = {}
        for name in aux_names:
            aux_map[name] = self._new_auxiliary()
        return aux_map

    def _new_auxiliary(self) -> int:
        variable = self.counter
        self.counter += 1
        self.auxiliary_variables.add(variable)
        return variable

    def _add_constraint(self, ctc: Constraint) -> None:
        method = self.cnf_method
        if method == 'auto':
            method = 'tseytin' if use_tseytin(ctc.ast) else 'distributive'
        if method == 'tseytin':
            clauses, aux_names = ctc.ast.get_clauses_with_aux(method='tseytin')
            aux_map = self._allocate_auxiliary(aux_names)
        else:
            clauses = ctc.ast.get_clauses()
            aux_map = {}

        def term_to_variable(term: Any) -> int:
            negated = term.startswith('-')
            name = term[1:] if negated else term
            var = aux_map[name] if name in aux_map else self._get_variable(name)
            return -var if negated else var

        group = []
        for clause in clauses:
            resolved = [term_to_variable(term) for term in clause]
            self.clauses.append(resolved)
            group.append(resolved)
        self.clause_groups.append((str(ctc), group))
