import copy
from collections import Counter
from typing import cast

from flamapy.core.exceptions import FlamaException
from flamapy.core.transformations import ModelToModel
from flamapy.core.models import VariabilityModel, AST
from flamapy.core.models.ast import ASTOperation, Node

from flamapy.metamodels.fm_metamodel.models import FeatureModel, Feature
from flamapy.metamodels.fm_metamodel.models.malformations import DeclaredNames


class FlatFM(ModelToModel):
    """Given a feature model with imports information, it returns a flat feature model with
    all references resolved.

    That is, it copies all imported feature models in only one feature model ready to be analyzed.
    """

    @staticmethod
    def get_source_extension() -> str:
        return 'fm'

    @staticmethod
    def get_destination_extension() -> str:
        return 'fm'

    def __init__(self, source_model: VariabilityModel) -> None:
        self.feature_model = cast(FeatureModel, source_model)
        self._maintain_namespaces: bool = True

    def set_maintain_namespaces(self, maintain_namespaces: bool) -> None:
        """Set whether to maintain the namespaces of the imported features."""
        self._maintain_namespaces = maintain_namespaces

    def transform(self) -> FeatureModel:
        new_feature_model = copy.deepcopy(self.feature_model)
        imported_models = get_imported_models_by_root(new_feature_model)
        if not self._maintain_namespaces:
            for ctc in new_feature_model.ctcs:
                remove_namespace_constraint(ctc.ast, new_feature_model)
        # A model imported once but referenced under several parents gives one instance per
        # reference; their names are qualified with the parent's name ('Three.S.Spirits',
        # 'Two.S.Spirits') so that the instances are independent (flamapy/fm_metamodel#110).
        repeated = _repeated_references(new_feature_model.root)
        if self._maintain_namespaces:
            _reject_ambiguous_references(new_feature_model, repeated)
        used_namespaces: set[str] = set()
        features = [new_feature_model.root]
        while features:
            feature = features.pop()
            if feature.reference is not None:
                self._expand_reference(feature, new_feature_model, imported_models,
                                       repeated, used_namespaces)
                # The copy's own references are now namespaced per instance; count them so
                # that one referenced twice inside it is told apart too.
                repeated |= _repeated_references(feature)
            features.extend(feature.get_children())
        new_feature_model.imports = {}  # Clear imports as they are not needed in the flat model
        new_feature_model.alias_namespace = {}  # Clear alias namespace as it is not needed in
        return new_feature_model

    def _expand_reference(self,
                          feature: Feature, new_feature_model: FeatureModel,
                          imported_models: dict[int, FeatureModel], repeated: set[str],
                          used_namespaces: set[str]) -> None:
        """Replace a feature that references an imported model by a copy of that model."""
        # Every reference gets its own copy of the imported model: the same model may
        # be referenced more than once (under one alias or several), and each
        # reference is a separate subtree with its own namespace.
        imported_fm = copy.deepcopy(imported_models[id(feature.reference)])
        imported_models.update(get_imported_models_by_root(imported_fm))
        reference = imported_fm.root
        # Copy the feature's attributes and relations from the referenced feature
        feature.relations = reference.relations
        for relation in feature.relations:
            relation.parent = feature
            for child in relation.children:
                child.parent = feature
        feature.attributes.extend(reference.attributes)
        # Process attribute constraints
        # (they are also in the imported model's ctcs, which are processed below)
        feature.constraints_attributes.extend(reference.constraints_attributes)
        if not self._maintain_namespaces:
            feature.name = reference.name
            for ctc in imported_fm.ctcs:
                remove_namespace_constraint(ctc.ast, imported_fm)
        else:
            namespace = '.'.join(feature.name.split('.')[:-1])
            if feature.name in repeated:
                namespace = _instance_namespace(feature, namespace, used_namespaces)
                feature.name = f'{namespace}.{feature.name.split(".")[-1]}'
            put_namespace_to_features(reference, namespace)
            for ctc in imported_fm.ctcs:
                put_namespace_to_constraint(ctc.ast, namespace)
        # Add the constraints of the imported model (nested imports are reached when
        # their referencing features are visited)
        new_feature_model.ctcs.extend(imported_fm.ctcs)
        feature.reference = None  # Clear reference after copying


def _repeated_references(root: Feature) -> set[str]:
    """Names of the features under `root` that reference an imported model, and that more than
    one feature shares (several references to the same import)."""
    counts = Counter(f.name for f in _all_features(root) if f.reference is not None)
    return {name for name, count in counts.items() if count > 1}


def _all_features(root: Feature) -> list[Feature]:
    features, stack = [], [root]
    while stack:
        feature = stack.pop()
        features.append(feature)
        stack.extend(feature.get_children())
    return features


def _instance_namespace(feature: Feature, namespace: str, used: set[str]) -> str:
    """A namespace for one of several references to the same imported model: the import
    namespace qualified with the name of the referencing feature's parent, and numbered if
    two references share the parent as well."""
    parent = feature.get_parent()
    base = f'{parent.name}.{namespace}' if parent is not None else namespace
    candidate, index = base, 2
    while candidate in used:
        candidate, index = f'{base}{index}', index + 1
    used.add(candidate)
    return candidate


def _reject_ambiguous_references(feature_model: FeatureModel, repeated: set[str]) -> None:
    """A constraint of the importing model that names a feature of a model referenced more
    than once cannot tell which instance it means; say so instead of guessing."""
    namespaces = {'.'.join(name.split('.')[:-1]) for name in repeated}
    for ctc in feature_model.ctcs:
        for node in get_feature_terms(ctc.ast):
            namespace = '.'.join(str(node.data).split('.')[:-1])
            if namespace in namespaces:
                raise FlamaException(
                    f'The constraint {ctc.name} refers to {node.data}, but the model imported '
                    f'as {namespace} is referenced more than once, so it has one instance per '
                    'reference and the constraint does not say which one it means. Import the '
                    'model under a separate alias for each reference to tell them apart.')


def put_namespace_to_features(root: Feature, namespace: str) -> None:
    """Put the namespace to the features in the feature model."""
    features = [root]
    while features:
        feature = features.pop()
        feature.name = f'{namespace}.{feature.name}'
        features.extend(feature.get_children())


def get_imported_models_by_root(feature_model: FeatureModel) -> dict[int, FeatureModel]:
    """Return all the (nested) imported models of the feature model, indexed by the id of their
    root feature, which is the object referenced by the importing feature."""
    imported_models = {}
    models = list(feature_model.imports.values())
    while models:
        imported_fm = models.pop()
        imported_models[id(imported_fm.root)] = imported_fm
        models.extend(imported_fm.imports.values())
    return imported_models


def get_feature_terms(ast: AST) -> list[Node]:
    """Return the terms of the constraint that reference a feature (or a Feature.Attribute).

    Literals are excluded, and so is the attribute name of the sum/avg aggregates
    (e.g., in sum(Price, B) only B is a feature).
    """
    terms = []
    stack = [ast.root]
    while stack:
        node = stack.pop()
        if node is None:
            continue
        if node.data in (ASTOperation.SUM, ASTOperation.AVG):
            stack.append(node.right)
        elif node.is_op():
            stack.extend([node.left, node.right])
        elif (isinstance(node.data, str) and not node.is_literal()
              and not node.data.startswith("'")):
            terms.append(node)
    return terms


def rename_features_in_constraint(ast: AST, new_names: dict[str, str],
                                  declared: DeclaredNames) -> None:
    """Rename the features of a constraint, also in the references to their attributes.

    `declared` has the names of the model before the renaming.
    """
    for node in get_feature_terms(ast):
        feature = declared.feature_of(node.data)
        if feature in new_names:
            node.data = new_names[feature] + node.data[len(feature):]


def put_namespace_to_constraint(ast: AST, namespace: str) -> None:
    """Put the namespace to the features referenced in the constraint."""
    for node in get_feature_terms(ast):
        node.data = f'{namespace}.{node.data}'


def remove_namespace_constraint(ast: AST, feature_model: FeatureModel) -> None:
    """Remove the import aliases of the features referenced in a constraint of the model."""
    for node in get_feature_terms(ast):
        node.data = remove_namespace(node.data, feature_model)


def remove_namespace(reference: str, feature_model: FeatureModel) -> str:
    """Remove the import alias prefixing the reference, following nested imports
    (e.g., 's.l.Y' -> 'Y', and 's.B.Price' -> 'B.Price')."""
    for alias, namespace in feature_model.alias_namespace.items():
        if reference.startswith(f'{alias}.') and namespace in feature_model.imports:
            return remove_namespace(reference[len(alias) + 1:], feature_model.imports[namespace])
    return reference
