"""Group cardinalities [a..b] in the CNF encoder: one clause per child for child-implies-parent,
the fewest clauses over the features for the bounds, and a counter when they are too many. (The
2.6 encoder enumerated every subset of the children, and hung on a 27-child group of the UVLHub
corpus.)"""
import itertools
import time

import pytest

from flamapy.metamodels.fm_metamodel.models import Feature, FeatureModel, Relation
from flamapy.metamodels.fm_metamodel.models import clause_set as clause_set_module
from flamapy.metamodels.fm_metamodel.models.clause_set import ClauseSet
from flamapy.metamodels.fm_metamodel.transformations import UVLReader


def _model(tmp_path, n_children: int, lo: int, hi: int):
    children = ''.join(f'            C{i}\n' for i in range(n_children))
    src = tmp_path / 'model.uvl'
    src.write_text(f'features\n    R\n        [{lo}..{hi}]\n{children}')
    return UVLReader(str(src)).transform()


def _count(clauses, n_vars: int) -> int:
    from itertools import product
    total = 0
    for bits in product((False, True), repeat=n_vars):
        if all(any((lit > 0) == bits[abs(lit) - 1] for lit in clause) for clause in clauses):
            total += 1
    return total


def test_small_group_keeps_its_semantics(tmp_path) -> None:
    fm = _model(tmp_path, 4, 2, 3)
    cs = ClauseSet.from_feature_model(fm)
    # root selected and 2 or 3 of the 4 children: C(4,2) + C(4,3) = 10 configurations
    assert _count(cs.clauses, len(cs.variables)) == 10
    parent = cs.variables['R']
    clauses = {frozenset(clause) for clause in cs.clauses}
    assert all(frozenset((-cs.variables[f'C{i}'], parent)) in clauses for i in range(4))


def test_wide_group_child_implies_parent_is_linear(tmp_path) -> None:
    fm = _model(tmp_path, 27, 4, 27)
    start = time.perf_counter()
    cs = ClauseSet.from_feature_model(fm)
    assert time.perf_counter() - start < 5
    assert len(cs.clauses) < 5000


def _configurations(clause_set: ClauseSet) -> list[frozenset[str]]:
    """The feature selection of every model of the clauses, auxiliary variables included."""
    names = clause_set.features
    n_vars = len(names) + len(clause_set.auxiliary_variables)
    return sorted((frozenset(names[v + 1] for v, on in enumerate(bits) if on and v + 1 in names)
                   for bits in itertools.product((False, True), repeat=n_vars)
                   if all(any((lit > 0) == bits[abs(lit) - 1] for lit in clause)
                          for clause in clause_set.clauses)), key=sorted)


def _expected(n_children: int, lo: int, hi: int) -> list[frozenset[str]]:
    hi = n_children if hi == -1 else hi
    selections = [frozenset(chosen) for size in range(max(lo, 0), min(hi, n_children) + 1)
                  for chosen in itertools.combinations([f'C{i}' for i in range(n_children)], size)]
    return sorted([frozenset({'R'})] + [chosen | {'R', 'P'} for chosen in selections], key=sorted)


def _group(n_children: int, lo: int, hi: int) -> FeatureModel:
    root = Feature('R')
    parent = Feature('P', parent=root)
    root.add_relation(Relation(root, [parent], 0, 1))
    children = [Feature(f'C{i}', parent=parent) for i in range(n_children)]
    parent.add_relation(Relation(parent, children, lo, hi))
    return FeatureModel(root)


@pytest.mark.parametrize('limit', [1, 1000])  # 1: almost every bound on the counter
@pytest.mark.parametrize('n_children', range(5))
def test_every_group_has_one_model_per_configuration(monkeypatch, n_children, limit) -> None:
    monkeypatch.setattr(clause_set_module, 'MAX_GROUP_CLAUSES', limit)
    for lo in range(n_children + 2):
        for hi in (-1, *range(n_children + 2)):
            clause_set = ClauseSet.from_feature_model(_group(n_children, lo, hi))
            if len(clause_set.auxiliary_variables) > 9:
                continue  # too many assignments to enumerate; the SAT plugin tests larger ones
            assert _configurations(clause_set) == _expected(n_children, lo, hi), (lo, hi)


@pytest.mark.parametrize('lo,hi', [(2, 4), (10, 20), (150, 150), (0, 1), (5, -1), (149, -1), (5, 3)])
def test_huge_groups_are_encoded_quickly(lo, hi) -> None:
    start = time.perf_counter()
    clause_set = ClauseSet.from_feature_model(_group(300, lo, hi))
    assert time.perf_counter() - start < 5
    assert len(clause_set.clauses) < 4 * 300 * 152
    assert len(clause_set.features) == 302


def test_only_large_groups_get_auxiliary_variables() -> None:
    assert not ClauseSet.from_feature_model(_group(10, 2, 4)).auxiliary_variables
    assert ClauseSet.from_feature_model(_group(14, 2, 4)).auxiliary_variables
    distributive = ClauseSet.from_feature_model(_group(14, 2, 4), 'distributive')
    assert not distributive.auxiliary_variables
    assert len(distributive.clauses) == 1 + 1 + 14 + 14 + 2002  # root, P, children, min, max
