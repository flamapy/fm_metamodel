"""The refactorings of requires and excludes constraints, CommitmentFeature and DeletionFeature.

The products are computed here, from the tree and the constraints, and not with a solver.
"""
import copy
import random
from collections import Counter

import pytest

from flamapy.core.models.ast import AST, ASTOperation, Node
from flamapy.metamodels.fm_metamodel.models import Constraint, Feature, FeatureModel, Relation
from flamapy.metamodels.fm_metamodel.models.malformations import find_malformations
from flamapy.metamodels.fm_metamodel.transformations import UVLReader
from flamapy.metamodels.fm_metamodel.transformations.refactorings import (
    CommitmentFeature,
    DeletionFeature,
    ExcludesConstraintRefactoring,
    RefactoringException,
    RequiresConstraintRefactoring,
    StrictComplexConstraintRefactoring,
)

GROUPS = ['optional', 'mandatory', 'or', 'alternative', '[0..1]', '[2..3]', '[1..2]', '[2..*]',
          '[3..3]']


def _holds(node: Node, product: frozenset[str]) -> bool:
    if node.is_term():
        return node.data in product
    left = _holds(node.left, product)
    if node.data == ASTOperation.NOT:
        return not left
    right = _holds(node.right, product)
    return {ASTOperation.AND: left and right,
            ASTOperation.OR: left or right,
            ASTOperation.XOR: left != right,
            ASTOperation.EQUIVALENCE: left == right,
            ASTOperation.IMPLIES: not left or right,
            ASTOperation.REQUIRES: not left or right,
            ASTOperation.EXCLUDES: not (left and right)}[node.data]


def _tree_products(feature: Feature) -> list[frozenset[str]]:
    products = [frozenset([feature.name])]
    for relation in feature.get_relations():
        chosen = [(0, frozenset())]
        for child in relation.children:
            assert child.get_parent() is feature
            chosen += [(n + 1, some | more) for n, some in chosen
                       for more in _tree_products(child)]
        most = len(relation.children) if relation.card_max < 0 else relation.card_max
        products = [product | some for product in products
                    for n, some in chosen if relation.card_min <= n <= most]
    return products


def _products(model: FeatureModel | None, copies: dict[str, str] | None = None) -> Counter:
    """The products, with each copy of a feature read as its original."""
    if model is None:
        return Counter()
    assert not find_malformations(model)
    copies = copies or {}
    products = [product for product in _tree_products(model.root)
                if all(_holds(ctc.ast.root, product) for ctc in model.get_constraints())]
    renamed = [frozenset(copies.get(name, name) for name in product) for product in products]
    # no product has a feature and its copy
    assert [len(product) for product in products] == [len(product) for product in renamed]
    return Counter(renamed)


def _only(products: Counter, names: set[str]) -> Counter:
    return Counter({product & names: n for product, n in products.items()})


def _read(tmp_path, uvl: str) -> FeatureModel:
    path = tmp_path / 'model.uvl'
    path.write_text(uvl)
    return UVLReader(str(path)).transform()


def _edit(edition, model: FeatureModel, name: str) -> FeatureModel | None:
    operation = edition(model)
    operation.set_feature(model.get_feature_by_name(name))
    return operation.transform()


@pytest.mark.parametrize('constraints', ['', 'constraints\n    B => D\n    A | C | D\n'])
@pytest.mark.parametrize('group', GROUPS)
def test_commitment_and_deletion(tmp_path, group: str, constraints: str) -> None:
    model = _read(tmp_path, f'features\n    R\n        optional\n            P\n'
                            f'                {group}\n                    A\n'
                            f'                    B\n                    C\n            D\n'
                            f'{constraints}')
    products = _products(model)
    committed = _edit(CommitmentFeature, copy.deepcopy(model), 'B')
    assert _products(committed) == Counter({p: n for p, n in products.items() if 'B' in p})
    deleted = _edit(DeletionFeature, copy.deepcopy(model), 'B')
    assert _products(deleted) == Counter({p: n for p, n in products.items() if 'B' not in p})


def test_deletion_of_what_every_product_has(tmp_path) -> None:
    model = _read(tmp_path, 'features\n    R\n        mandatory\n            A\n')
    assert _edit(DeletionFeature, model, 'A') is None


def test_deletion_rejects_an_attribute_that_is_still_used(tmp_path) -> None:
    model = _read(tmp_path, 'features\n    R\n        optional\n            A {Price 3}\n'
                            '            B {Price 4}\nconstraints\n    sum(Price) < 5\n')
    with pytest.raises(RefactoringException, match='sum|SUM'):
        _edit(DeletionFeature, model, 'A')
    assert model.get_feature_by_name('A') is not None  # nothing changed


def _requires(tmp_path, constraints: str):
    return _read(tmp_path, 'features\n    R\n        optional\n            A\n                or\n'
                           '                    A1\n                    A2\n            B\n'
                           '            C\n' + f'constraints\n    {constraints}\n')


def test_requires_copies_only_what_it_needs(tmp_path) -> None:
    model = _requires(tmp_path, 'A => B')
    products = _products(model)
    names = {feature.name for feature in model.get_features()}
    refactoring = RequiresConstraintRefactoring(model)
    refactored = refactoring.transform()
    assert refactored.get_constraints() == []
    assert refactoring.copies == {'B_1': 'B'}  # neither C nor A, which is in one branch only
    assert _only(_products(refactored, refactoring.copies), names) == products
    branches = {f.name for f in refactored.get_features() if f.is_abstract}
    assert {'without A', 'with A'} <= branches


@pytest.mark.parametrize('constraint, removed', [('A1 => A', set()), ('A => A1', set()),
                                                 ('A => !A1', {'A1'}), ('A1 => !A', {'A1'}),
                                                 ('B => !B', {'B'}), ('R => B', set())])
def test_nothing_is_copied_when_the_tree_can_say_it(tmp_path, constraint, removed) -> None:
    model = _requires(tmp_path, constraint)
    names = {feature.name for feature in model.get_features()}
    products = _products(model)
    refactoring = (ExcludesConstraintRefactoring if '!' in constraint
                   else RequiresConstraintRefactoring)(model)
    refactored = refactoring.transform()
    assert refactored.get_constraints() == []
    assert refactoring.copies == {}
    assert {feature.name for feature in refactored.get_features()} == names - removed
    assert _products(refactored) == products


def test_an_xor_is_not_an_excludes() -> None:
    root = Feature('R')
    for name in 'AB':
        root.add_relation(Relation(root, [Feature(name)], 0, 1))
    xor = Constraint('c', AST.create_simple_binary_operation(ASTOperation.XOR, 'A', 'B'))
    model = FeatureModel(root, [xor])
    assert model.get_excludes_constraints() == model.get_simple_constraints() == []
    assert model.get_complex_constraints() == model.get_strictcomplex_constraints() == [xor]
    assert ExcludesConstraintRefactoring(model).get_instances() == []
    products = _products(model)
    refactored = StrictComplexConstraintRefactoring(model).transform()
    assert set(_only(_products(refactored), {'R', 'A', 'B'})) == set(products)


def test_a_model_without_products(tmp_path) -> None:
    model = _read(tmp_path, 'features\n    R\n        mandatory\n            A\n            B\n'
                            'constraints\n    A => !B\n')
    assert ExcludesConstraintRefactoring(model).transform() is None


def test_unsupported_models_do_not_change(tmp_path) -> None:
    uvl = ('features\n    R\n        optional\n            A\n            B {Price 3}\n'
           'constraints\n    A => B\n    B.Price > 2\n')
    model = _read(tmp_path, uvl)
    before = str(model)
    with pytest.raises(RefactoringException, match='attribute'):
        RequiresConstraintRefactoring(model).transform()
    assert str(model) == before
    clones = _read(tmp_path, 'features\n    R\n        optional\n            A cardinality [1..3]\n'
                             '            B\nconstraints\n    A => B\n')
    with pytest.raises(RefactoringException, match='FeatureCardinalityRefactoring'):
        RequiresConstraintRefactoring(clones).transform()


def test_the_size_is_limited(tmp_path, monkeypatch) -> None:
    monkeypatch.setattr(RequiresConstraintRefactoring, 'MAX_FEATURES', 7)
    with pytest.raises(RefactoringException, match='at most 7'):
        RequiresConstraintRefactoring(_requires(tmp_path, 'A => B')).transform()


@pytest.mark.parametrize('text', ['A & B', 'A | (B & C)', '(A | B) & (C | R)', 'A <=> (B | C)',
                                  'A | !A | B', '(A | B) & !A', '!(A => B)'])
def test_strict_complex_constraints_of_several_clauses(tmp_path, text: str) -> None:
    model = _read(tmp_path, 'features\n    R\n        optional\n            A\n            B\n'
                            f'            C\nconstraints\n    {text}\n')
    names = {feature.name for feature in model.get_features()}
    products = set(_products(model))
    refactored = StrictComplexConstraintRefactoring(model).transform()
    assert not refactored.get_strictcomplex_constraints()
    assert set(_only(_products(refactored), names)) == products


def _random_model(rng: random.Random) -> FeatureModel:
    features = [Feature('R')]
    pending = [f'F{i}' for i in range(rng.randint(3, 8))]
    while pending:
        size = min(rng.choice([1, 1, 1, 2, 3]), len(pending))
        parent = rng.choice(features)
        children = [Feature(pending.pop()) for _ in range(size)]
        least = rng.randint(0, size)
        parent.add_relation(
            Relation(parent, children, least, rng.randint(max(least, 1), size)))
        features += children
    names = [feature.name for feature in features]

    def expression(depth: int) -> Node:
        if depth == 0:
            return Node(rng.choice(names))
        operation = rng.choice([ASTOperation.AND, ASTOperation.OR, ASTOperation.NOT,
                                ASTOperation.EQUIVALENCE, ASTOperation.XOR])
        if operation == ASTOperation.NOT:
            return Node(operation, expression(depth - 1))
        return Node(operation, expression(depth - 1), expression(depth - 1))

    def simple() -> Node:
        left, right = Node(rng.choice(names)), Node(rng.choice(names))
        return rng.choice([Node(ASTOperation.IMPLIES, left, right),
                           Node(ASTOperation.OR, right, Node(ASTOperation.NOT, left)),
                           Node(ASTOperation.IMPLIES, left, Node(ASTOperation.NOT, right)),
                           Node(ASTOperation.EXCLUDES, left, right)])

    return FeatureModel(features[0], [
        Constraint(f'c{i}', AST(simple() if rng.random() < 0.7 else expression(2)))  # noqa: PLR2004
        for i in range(rng.randint(1, 4))])


@pytest.mark.parametrize('seed', range(200))
def test_random_models_keep_their_products(seed: int) -> None:
    rng = random.Random(seed)
    model = _random_model(rng)
    names = {feature.name for feature in model.get_features()}
    products = _products(model)
    name = rng.choice(sorted(names))
    for edition, wanted in ((CommitmentFeature, True), (DeletionFeature, False)):
        assert _products(_edit(edition, copy.deepcopy(model), name)) == Counter(
            {p: n for p, n in products.items() if (name in p) is wanted})
    for refactoring_class in (RequiresConstraintRefactoring, ExcludesConstraintRefactoring):
        refactoring = refactoring_class(copy.deepcopy(model))
        refactored = refactoring.transform()
        assert not refactoring.get_instances()
        assert _only(_products(refactored, refactoring.copies), names) == products
