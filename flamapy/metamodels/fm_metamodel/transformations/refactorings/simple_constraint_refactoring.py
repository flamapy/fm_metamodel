from abc import abstractmethod
from typing import Any, Optional

from flamapy.core.models import VariabilityModel
from flamapy.metamodels.fm_metamodel.models import Constraint, Feature, FeatureModel, Relation
from .refactoring_exception import RefactoringException
from .refactoring_interface import FMRefactoring
from .tree_edition import (
    Versions,
    commit,
    copy_relations,
    delete,
    edit_constraints,
    edit_feature,
    excludes_features,
    requires_features,
    set_constraints,
    subtree,
)


class SimpleConstraintRefactoring(FMRefactoring):
    """Moves a requires or an excludes constraint into the feature tree.

    An adaptation of [Broek2008 @ SPLC: Elimination of constraints from feature trees]. The
    products with the left feature of the constraint and those without it go to two branches of
    an alternative group, under the closest common ancestor of the two features. Only what is
    needed is copied, and nothing when one of the branches would have no products.

    The features that are in both branches need two names. `copies` has the original name of
    each new one. No product has a feature and its copy, so the products are the same, one by
    one, when each copy is read as its original.

    The tree can double its size with each constraint. A constraint between a feature that is
    copied and another that is not may become a complex one.
    """

    MAX_FEATURES = 100_000

    def __init__(self, source_model: VariabilityModel) -> None:
        super().__init__(source_model)
        self.copies: dict[str, str] = {}

    @abstractmethod
    def _names(self, constraint: Constraint) -> Optional[tuple[str, str]]:
        """The names of the two features, or None if the constraint is not of this kind."""

    @abstractmethod
    def _keep_right(self) -> bool:
        """Whether the products with the left feature have the right one (or do not)."""

    def get_instances(self) -> list[Constraint]:
        if self.feature_model is None:
            return []
        features = {feature.name for feature in self.feature_model.get_features()}
        return [constraint for constraint in self.feature_model.get_constraints()
                if (names := self._names(constraint)) is not None and features.issuperset(names)]

    def is_applicable(self) -> bool:
        return bool(self.get_instances())

    def apply(self, instance: Any) -> FeatureModel | None:
        """Apply the refactoring to a constraint. None if the model has no products."""
        model = self.feature_model
        if model is None:
            raise RefactoringException('Feature model is None.')
        if not isinstance(instance, Constraint):
            raise RefactoringException(f'Invalid instance for {self.get_name()}. Expected '
                                       f'Constraint, got {type(instance)} for {instance}.')
        names = self._names(instance)
        features = {feature.name: feature for feature in model.get_features()}
        if names is None or not features.keys() >= set(names):
            raise RefactoringException(
                f'{self.get_name()} cannot be applied to the constraint {instance.name}.')
        left, right = (features[name] for name in names)
        self._check_supported(model, left, right)
        constraints = model.ctcs
        model.ctcs = [constraint for constraint in constraints if constraint is not instance]
        try:
            has_products = self._move_to_tree(model, left, right)
        except RefactoringException:
            model.ctcs = constraints
            raise
        return model if has_products else None

    def _check_supported(self, model: FeatureModel, left: Feature, right: Feature) -> None:
        if model.imports:
            raise RefactoringException(
                f'{self.get_name()} does not support models with imports: use the model that '
                'resolve_imports() returns.')
        if any(feature.is_multifeature()
               for feature in (*_path(left), *_path(right), *subtree(_common(left, right)))):
            raise RefactoringException(
                f'{self.get_name()} does not support features with cardinality: apply '
                'FeatureCardinalityRefactoring first.')

    def _move_to_tree(self, model: FeatureModel, left: Feature, right: Feature) -> bool:
        ancestor = _common(left, right)
        keep = self._keep_right()
        if ancestor is right and keep:  # what the tree already says
            return True
        if left is right:
            return edit_feature(model, left.name, delete)
        relations = [relation for relation in ancestor.get_relations()
                     if any(child in (*_path(left), *_path(right))
                            for child in relation.children)]
        if ancestor is left:
            branches = [_branch(relations, '', [right.name], []) if keep
                        else _branch(relations, '', [], [right.name])]
        elif ancestor is right:  # an excludes: the left feature needs the right one
            branches = [_branch(relations, '', [], [left.name])]
        else:
            wanted = ([left.name, right.name], []) if keep else ([left.name], [right.name])
            branches = [_branch(relations, f'without {left.name}', [], [left.name]),
                        _branch(relations, f'with {left.name}', *wanted)]
        possible = [branch for branch in branches if branch is not None]
        if not possible:  # the ancestor cannot be selected
            return edit_feature(model, ancestor.name, delete)
        return self._replace(model, ancestor, relations, possible)

    def _replace(self, model: FeatureModel, ancestor: Feature, relations: list[Relation],
                 branches: list[Feature]) -> bool:
        """Put the branches in the place of the relations. False if there are no products."""
        originals = [feature.name for relation in relations for child in relation.children
                     for feature in subtree(child)]
        in_use = {feature.name for feature in model.get_features()}
        versions, copies = _name_copies(originals, branches, in_use)
        n_features = len(in_use) + len(branches) - sum(
            names.count(None) == len(names) for names in versions.values())
        if n_features > self.MAX_FEATURES:
            raise RefactoringException(
                f'{self.get_name()} would give a model with {n_features} features, and at most '
                f'{self.MAX_FEATURES} are supported.')
        constraints = edit_constraints(model, versions)
        if constraints is None:
            return False
        if len(branches) == 1:
            new_relations = branches[0].get_relations()
        else:
            for branch in branches:
                branch.name = _new_name(branch.name, in_use)
            new_relations = [Relation(ancestor, branches, 1, 1)]
        _replace_relations(ancestor, relations, new_relations)
        self.copies.update({name: self.copies.get(original, original)
                            for name, original in copies.items()})
        set_constraints(model, constraints)
        return True


class RequiresConstraintRefactoring(SimpleConstraintRefactoring):
    __doc__ = (SimpleConstraintRefactoring.__doc__ or '').replace(
        'a requires or an excludes constraint', "the requires constraints ('A => B')")

    def get_name(self) -> str:
        return 'Requires constraint refactoring'

    def _names(self, constraint: Constraint) -> Optional[tuple[str, str]]:
        return requires_features(constraint)

    def _keep_right(self) -> bool:
        return True


class ExcludesConstraintRefactoring(SimpleConstraintRefactoring):
    __doc__ = (SimpleConstraintRefactoring.__doc__ or '').replace(
        'a requires or an excludes constraint', "the excludes constraints ('A => !B')")

    def get_name(self) -> str:
        return 'Excludes constraint refactoring'

    def _names(self, constraint: Constraint) -> Optional[tuple[str, str]]:
        return excludes_features(constraint)

    def _keep_right(self) -> bool:
        return False


def _path(feature: Feature) -> list[Feature]:
    """The feature and its ancestors, up to the root."""
    path = [feature]
    while (parent := path[-1].get_parent()) is not None:
        path.append(parent)
    return path


def _common(left: Feature, right: Feature) -> Feature:
    """The closest common ancestor, which may be one of the two features."""
    above = {id(feature) for feature in _path(right)}
    return next(feature for feature in _path(left) if id(feature) in above)


def _branch(relations: list[Relation], name: str, with_names: list[str],
            without_names: list[str]) -> Optional[Feature]:
    """A new abstract feature over a copy of the relations, with only the products that have the
    first features and not the others. None if there are none."""
    branch = Feature(name, is_abstract=True)
    copy_relations(relations, branch)
    for names, edition in ((with_names, commit), (without_names, delete)):
        for feature_name in names:
            feature = next((f for f in subtree(branch) if f.name == feature_name), None)
            if feature is None:  # an edition before this one took it out
                if edition is commit:
                    return None
            elif not edition(feature, branch):
                return None
    return branch


def _name_copies(originals: list[str], branches: list[Feature],
                 in_use: set[str]) -> tuple[Versions, dict[str, str]]:
    """Give a new name to the features that an earlier branch has too. Returns the names of each
    feature in the branches, and the original of each new name."""
    versions: Versions = dict.fromkeys(originals, ())
    copies: dict[str, str] = {}
    for branch in branches:
        present = {feature.name: feature for feature in subtree(branch)[1:]}
        for name in originals:
            feature = present.get(name)
            if feature is not None and any(versions[name]):
                feature.name = _new_name(name, in_use)
                copies[feature.name] = name
            versions[name] += (None if feature is None else feature.name,)
    return versions, copies


def _replace_relations(parent: Feature, old: list[Relation], new: list[Relation]) -> None:
    for relation in new:
        relation.parent = parent
        for child in relation.children:
            child.parent = parent
    index = next(i for i, relation in enumerate(parent.relations) if relation is old[0])
    kept = [relation for relation in parent.relations if not any(relation is r for r in old)]
    parent.relations = kept[:index] + new + kept[index:]


def _new_name(name: str, in_use: set[str]) -> str:
    new_name, count = name, 1
    while new_name in in_use:
        new_name, count = f'{name}_{count}', count + 1
    in_use.add(new_name)
    return new_name
