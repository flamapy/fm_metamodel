"""The feature cardinality refactorings rename the features of each clone inside the aggregates and in
the references to attributes."""
import pytest

from flamapy.metamodels.fm_metamodel.models.malformations import find_malformations
from flamapy.metamodels.fm_metamodel.transformations import UVLReader
from flamapy.metamodels.fm_metamodel.transformations.refactorings import (
    feature_cardinality_refactoring,
    feature_cardinality_refactoring_paper,
)

# The attribute has the name of a feature of the clones, and must keep it.
MODEL = """features
    R
        optional
            M cardinality [1..2]
                optional
                    A {N 1}
                    String S
                    Integer N
constraints
    """


@pytest.mark.parametrize('module', [
    feature_cardinality_refactoring, feature_cardinality_refactoring_paper])
@pytest.mark.parametrize('constraint', [
    'len(S) == 3', 'floor(N) > 2', 'A => ceil(N) > 2', 'sum(N, A) > 0', 'A => A.N > 0'])
def test_the_features_are_renamed(tmp_path, module, constraint: str) -> None:
    path = tmp_path / 'model.uvl'
    path.write_text(MODEL + constraint + '\n')
    fm = module.FeatureCardinalityRefactoring(UVLReader(str(path)).transform()).transform()
    constraints = [str(ctc.ast) for ctc in fm.get_constraints()]
    assert len(set(constraints)) == len(constraints) > 1
    assert find_malformations(fm) == []
    if constraint.startswith('sum'):
        assert all('SUM[N][' in ctc for ctc in constraints)
