"""A model that does not say which model its author meant is rejected, or read with
``allow_malformed_model=True`` and its problems listed. Having no products is not malformed."""
import pytest

from flamapy.core.exceptions import MalformedModelError
from flamapy.metamodels.fm_metamodel.models import (
    Attribute, Feature, FeatureModel, Relation, find_malformations)
from flamapy.metamodels.fm_metamodel.transformations import UVLReader

TREE = 'features\n    R\n        optional\n            A {Price 3}\n            B\n'


def _write(folder, text, name='m.uvl'):
    path = folder / name
    path.write_text(text)
    return str(path)


@pytest.mark.parametrize('text, problem', [
    (TREE + '            A\n', "feature 'A' is declared twice (lines 4 and 6)"),
    (TREE + '            C {p 1, q 2, p 3}\n',
     "attribute 'p' of feature 'C' is declared twice (lines 6 and 6)"),
    (TREE + 'constraints\n    A => Z\n    Z => B\n',
     "2 constraints use 'Z', which is not declared (lines 7 and 8)"),
    (TREE + 'constraints\n    A.Prize > 2\n',
     "a constraint uses 'A.Prize', which is not declared (line 7)"),
    (TREE + 'constraints\n    sum(Price, Z) > 2\n',
     "a constraint uses 'Z', which is not declared (line 7)"),
    ('imports\n    gone as g\n' + TREE + '            g.X\nconstraints\n    g.X => A\n',
     "the imported model 'gone' was not found"),
], ids=['feature', 'attribute', 'constraint', 'attribute_name', 'aggregate', 'import'])
def test_a_malformed_model_is_rejected_unless_allowed(tmp_path, text, problem):
    path = _write(tmp_path, text)
    with pytest.raises(MalformedModelError) as error:
        UVLReader(path).transform()
    assert str(error.value).startswith(f'Malformed model: {problem}. ')
    assert UVLReader(path, allow_malformed_model=True).transform().malformations == [problem]


@pytest.mark.parametrize('constraints', [
    'A & !A',                          # no products: a correct answer, not a malformed model
    'B.Price == sum(Price, R) - 1.0',  # an attribute that B does not declare, computed here
    'sum(Price) > 2',
    "A.Price == 3 => B",
])
def test_these_models_are_well_formed(tmp_path, constraints):
    path = _write(tmp_path, f'{TREE}constraints\n    {constraints}\n')
    assert UVLReader(path).transform().malformations == []


def test_the_problems_of_an_imported_model_name_its_file(tmp_path):
    _write(tmp_path, TREE.replace('R', 'Sub', 1) + '            A\n', 'sub.uvl')
    main = _write(tmp_path, 'imports\n    sub as s\nfeatures\n    M\n        optional\n'
                            '            s.Sub\nconstraints\n    s.A => s.Sub\n')
    with pytest.raises(MalformedModelError, match=r"model: sub.uvl: feature 'A' is declared twice"):
        UVLReader(main).transform()


def test_names_of_imported_features_are_declared_and_typos_in_them_are_not(tmp_path):
    _write(tmp_path, TREE.replace('R', 'Sub', 1), 'sub.uvl')
    text = ('imports\n    sub as s\nfeatures\n    M\n        optional\n            X\n'
            '                mandatory\n                    s.Sub\nconstraints\n')
    good = _write(tmp_path, text + '    s.A => X\n    s.A.Price > 2\n')
    assert UVLReader(good).transform().malformations == []
    with pytest.raises(MalformedModelError, match=r"uses 's.Aa', which is not declared"):
        UVLReader(_write(tmp_path, text + '    s.Aa => X\n')).transform()


def test_models_that_no_reader_checked_can_be_checked():
    root = Feature('R', [])
    child = Feature('R', [])
    for _ in range(3):
        child.add_attribute(Attribute('p', None, 1, None))
    root.add_relation(Relation(root, [child], 0, 1))
    assert find_malformations(FeatureModel(root, [])) == [
        "feature 'R' is declared twice", "attribute 'p' of feature 'R' is declared 3 times"]
