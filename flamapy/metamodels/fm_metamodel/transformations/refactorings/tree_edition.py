"""Force and remove features in a feature tree, keeping its other products.

The algorithms T(+F) and T(-F) of [Broek2008 @ SPLC: Elimination of constraints from feature
trees], for any group cardinality, and the changes they need in the constraints of the model.
"""
import copy
from typing import Callable, Optional

from flamapy.core.models.ast import AST, ASTOperation, Node
from flamapy.metamodels.fm_metamodel.models import Constraint, Feature, FeatureModel, Relation
from flamapy.metamodels.fm_metamodel.models.malformations import DeclaredNames
from .refactoring_exception import RefactoringException

# The names that a feature has after an edition, one per branch; None where it is not there.
Versions = dict[str, tuple[Optional[str], ...]]


def subtree(feature: Feature) -> list[Feature]:
    """The feature and all the ones below it."""
    features = []
    stack = [feature]
    while stack:
        current = stack.pop()
        features.append(current)
        stack += current.get_children()
    return features


def copy_relations(relations: list[Relation], parent: Feature) -> None:
    """Add to `parent` a copy of the relations and of everything below them."""
    stack = [(parent, relations)]
    while stack:
        new_parent, originals = stack.pop()
        for relation in originals:
            children = []
            for child in relation.children:
                clone = copy.copy(child)
                clone.relations = []
                clone.constraints_attributes = list(child.constraints_attributes)
                clone.attributes = []
                for attribute in child.get_attributes():
                    clone.add_attribute(copy.copy(attribute))
                children.append(clone)
                stack.append((clone, child.get_relations()))
            new_parent.add_relation(
                Relation(new_parent, children, relation.card_min, relation.card_max))


def _relation_of(feature: Feature) -> tuple[Feature, Relation, list[Feature]]:
    """The parent of the feature, the relation it is in and its siblings there."""
    parent = feature.get_parent()
    assert parent is not None  # only asked below the top of the tree
    relation = next(r for r in parent.get_relations() if any(c is feature for c in r.children))
    return parent, relation, [c for c in relation.children if c is not feature]


def commit(feature: Feature, top: Feature) -> bool:
    """Leave only the products with `feature` in the tree of `top`. False if there are none."""
    while feature is not top:
        parent, relation, others = _relation_of(feature)
        size = len(relation.children)
        most = size if relation.card_max < 0 else min(relation.card_max, size)
        if most < max(relation.card_min, 1):
            return False
        least, most = max(relation.card_min - 1, 0), most - 1  # those of the siblings
        new_relations = [Relation(parent, [feature], 1, 1)]
        if least == most == len(others) or (least == 0 and most == len(others)):
            new_relations += [Relation(parent, [other], min(least, 1), 1) for other in others]
        elif most > 0:
            new_relations.append(Relation(parent, others, least, most))
        index = next(i for i, r in enumerate(parent.relations) if r is relation)
        parent.relations[index:index + 1] = new_relations
        feature = parent
    return True


def delete(feature: Feature, top: Feature) -> bool:
    """Leave only the products without `feature` in the tree of `top`. False if there are none,
    and then the tree does not change."""
    while feature is not top:
        parent, relation, others = _relation_of(feature)
        if relation.card_min > len(others):  # the parent cannot be selected without it
            feature = parent
            continue
        if others:
            relation.children = others
            if not 0 <= relation.card_max <= len(others):
                relation.card_max = len(others)
        else:
            parent.relations = [r for r in parent.relations if r is not relation]
        return True
    return False


def edit_feature(feature_model: FeatureModel, name: str,
                 edition: Callable[[Feature, Feature], bool]) -> bool:
    """Apply `commit` or `delete` to a feature of the model, and take the features that are no
    longer in the tree out of the constraints. False if the model would have no products."""
    features = {feature.name: feature for feature in feature_model.get_features()}
    # First on a copy: nothing changes if there are no products or a constraint is not supported.
    trial = Feature(feature_model.root.name)
    copy_relations(feature_model.root.get_relations(), trial)
    trial_features = {feature.name: feature for feature in subtree(trial)}
    if not edition(trial_features[name], trial):
        return False
    left = {feature.name for feature in subtree(trial)}
    constraints = edit_constraints(
        feature_model, {gone: (None,) for gone in features if gone not in left})
    if constraints is None:
        return False
    edition(features[name], feature_model.root)
    set_constraints(feature_model, constraints)
    return True


def set_constraints(feature_model: FeatureModel, constraints: list[Constraint]) -> None:
    """Change the constraints of the model, also where its features declare them."""
    feature_model.ctcs = constraints
    kept = {id(constraint) for constraint in constraints}
    for feature in feature_model.get_features():
        feature.constraints_attributes = [
            constraint for constraint in feature.constraints_attributes if id(constraint) in kept]


def edit_constraints(feature_model: FeatureModel,
                     versions: Versions) -> Optional[list[Constraint]]:
    """The constraints of the model once its features have the given versions, of which a
    product has at most one. None if a constraint cannot be satisfied any more.

    Raises RefactoringException if a constraint uses the value or an attribute of a feature that
    is removed or copied. The model does not change.
    """
    changed = {name for name, names in versions.items()
               if [n for n in names if n is not None] != [name]}
    if not changed:
        return list(feature_model.get_constraints())
    declared = DeclaredNames(feature_model)
    with_attributes = any(feature.name in changed and feature.get_attributes()
                          for feature in feature_model.get_features())
    names_in_use = {constraint.name for constraint in feature_model.get_constraints()}
    result: list[Constraint] = []
    for constraint in feature_model.get_constraints():
        used = constraint.get_features()
        aggregates = with_attributes and any(
            op in (ASTOperation.SUM, ASTOperation.AVG) for op in constraint.ast.get_operators())
        if not aggregates and not any(declared.feature_of(name) in changed for name in used):
            result.append(constraint)
            continue
        if not constraint.is_logical_constraint() or any(
                declared.is_attribute_of_feature(name) for name in used
                if declared.feature_of(name) in changed):
            raise RefactoringException(
                f"The constraint '{constraint.ast.pretty_str()}' uses the value or an attribute "
                'of a feature that this change removes or copies, and that is not supported.')
        asts = _edit_ast(constraint, versions)
        if asts is None:
            return None
        for index, ast in enumerate(asts):
            name, count = constraint.name, 1
            while index > 0 and name in names_in_use:
                name, count = f'{constraint.name}_{count}', count + 1
            names_in_use.add(name)
            result.append(Constraint(name, ast))
    return result


def _edit_ast(constraint: Constraint, versions: Versions) -> Optional[list[AST]]:
    simple = requires_features(constraint)
    if simple is not None:
        return _edit_requires(*simple, versions)
    simple = excludes_features(constraint)
    if simple is not None:
        return _edit_excludes(*simple, versions)
    root = _substitute(constraint.ast.root, versions)
    if isinstance(root, bool):
        return [] if root else None
    return [AST(root)]


def requires_features(constraint: Constraint) -> Optional[tuple[str, str]]:
    """The names in 'left requires right', or None if the constraint is not a requires."""
    if not constraint.is_requires_constraint():
        return None
    root = constraint.ast.root
    if root.data == ASTOperation.OR:
        if root.left.data == ASTOperation.NOT:
            return root.left.left.data, root.right.data
        return root.right.left.data, root.left.data
    return root.left.data, root.right.data


def excludes_features(constraint: Constraint) -> Optional[tuple[str, str]]:
    """The names in 'left excludes right', or None if the constraint is not an excludes. An XOR
    is not: it needs one of the two features."""
    root = constraint.ast.root
    if root.data == ASTOperation.XOR or not constraint.is_excludes_constraint():
        return None
    left, right = (node.left if node.data == ASTOperation.NOT else node
                   for node in (root.left, root.right))
    return left.data, right.data


def _pairs(left: str, right: str, versions: Versions) -> list[tuple[str, list[str]]]:
    """Each version of `left` with the versions of `right` that may be selected with it."""
    rights = versions.get(right, (right,))
    if left not in versions:
        return [(left, [name for name in rights if name is not None])]
    pairs = []
    for branch, name in enumerate(versions[left]):
        if name is not None:
            other = rights[branch] if right in versions else right
            pairs.append((name, [] if other is None else [other]))
    return pairs


def _edit_requires(left: str, right: str, versions: Versions) -> list[AST]:
    asts = []
    for name, others in _pairs(left, right, versions):
        if others:
            asts.append(AST(Node(ASTOperation.IMPLIES, Node(name), _any_of(others))))
        else:
            asts.append(AST(Node(ASTOperation.NOT, Node(name))))
    return asts


def _edit_excludes(left: str, right: str, versions: Versions) -> list[AST]:
    return [AST(Node(ASTOperation.IMPLIES, Node(name), Node(ASTOperation.NOT, Node(other))))
            for name, others in _pairs(left, right, versions) for other in others]


def _any_of(names: list[str]) -> Node:
    node = Node(names[0])
    for name in names[1:]:
        node = Node(ASTOperation.OR, node, Node(name))
    return node


def _substitute(node: Node, versions: Versions) -> Node | bool:
    """The expression with each feature changed by its versions, simplified where one that has
    none, which is false, decides it."""
    if node.is_term():
        if node.data not in versions:
            return node
        names = [name for name in versions[node.data] if name is not None]
        return _any_of(names) if names else False
    left = _substitute(node.left, versions)
    if node.data == ASTOperation.NOT:
        return _negation(left)
    right = _substitute(node.right, versions)
    if not isinstance(left, bool) and not isinstance(right, bool):
        return Node(node.data, left, right)
    if isinstance(left, bool) and isinstance(right, bool):
        return _TRUTH[node.data](left, right)
    return _simplify(node.data, left, right)


_TRUTH: dict[ASTOperation, Callable[[bool, bool], bool]] = {
    ASTOperation.AND: lambda left, right: left and right,
    ASTOperation.OR: lambda left, right: left or right,
    ASTOperation.XOR: lambda left, right: left != right,
    ASTOperation.EQUIVALENCE: lambda left, right: left == right,
    ASTOperation.IMPLIES: lambda left, right: not left or right,
    ASTOperation.REQUIRES: lambda left, right: not left or right,
    ASTOperation.EXCLUDES: lambda left, right: not (left and right),
}


def _negation(value: Node | bool) -> Node | bool:
    return not value if isinstance(value, bool) else Node(ASTOperation.NOT, value)


def _simplify(operation: ASTOperation, left: Node | bool, right: Node | bool) -> Node | bool:
    """An operation with exactly one constant: a constant, the other operand or its negation."""
    def value(unknown: bool) -> bool:
        return _TRUTH[operation](left if isinstance(left, bool) else unknown,
                                 right if isinstance(right, bool) else unknown)

    if value(True) == value(False):
        return value(True)
    other = right if isinstance(left, bool) else left
    return other if value(True) else _negation(other)
