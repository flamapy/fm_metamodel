"""Constraints the Boolean formats and encodings cannot represent are not left out silently
(flamapy/flamapy#5): the writers reject the model, and the CNF encoding warns."""
import pytest

from flamapy.core.exceptions import FlamaException
from flamapy.metamodels.fm_metamodel.models import ClauseSet
from flamapy.metamodels.fm_metamodel.transformations import PLWriter, SPLOTWriter, UVLReader

ARITHMETIC = ('features\n    R\n        mandatory\n            A {Price 5}\n'
              '        optional\n            B {Price 4}\nconstraints\n    A.Price + B.Price < 6\n')
BOOLEAN = 'features\n    R\n        optional\n            A\n            B\nconstraints\n    A => B\n'


def _read(tmp_path, text: str):
    src = tmp_path / 'model.uvl'
    src.write_text(text)
    return UVLReader(str(src)).transform()


@pytest.mark.parametrize('writer', [SPLOTWriter, PLWriter], ids=['splot', 'pl'])
def test_writers_reject_non_boolean_constraints(tmp_path, writer) -> None:
    with pytest.raises(FlamaException, match=r'non-Boolean constraint.*A\.Price \+ B\.Price\)? < 6'):
        writer(str(tmp_path / 'out'), _read(tmp_path, ARITHMETIC)).transform()


@pytest.mark.parametrize('writer', [SPLOTWriter, PLWriter], ids=['splot', 'pl'])
def test_writers_still_write_boolean_models(tmp_path, writer) -> None:
    assert writer(str(tmp_path / 'out'), _read(tmp_path, BOOLEAN)).transform()


def test_cnf_encoding_warns_about_left_out_constraints(tmp_path) -> None:
    with pytest.warns(UserWarning, match=r'CNF encoding leaves out the 1 non-Boolean'):
        ClauseSet.from_feature_model(_read(tmp_path, ARITHMETIC))


def test_cnf_encoding_of_a_boolean_model_does_not_warn(tmp_path, recwarn) -> None:
    ClauseSet.from_feature_model(_read(tmp_path, BOOLEAN))
    assert not [w for w in recwarn if 'non-Boolean' in str(w.message)]
