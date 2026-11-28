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


# --- boolean_only=True: write the Boolean part on request -----------------------------------

MIXED = ('features\n    R\n        optional\n            A {Price 3}\n            B\n'
         'constraints\n    A => B\n    A.Price > 2\n')


def _writers():
    from flamapy.metamodels.fm_metamodel.transformations import (  # noqa: PLC0415
        ClaferWriter, FeatureIDEWriter, JSONWriter,
    )
    # writer, whether the format has comments for the note
    return [(SPLOTWriter, True), (FeatureIDEWriter, True), (ClaferWriter, True),
            (PLWriter, False), (JSONWriter, False)]


@pytest.mark.parametrize('writer, has_comments', _writers(),
                         ids=['splot', 'featureide', 'clafer', 'pl', 'json'])
def test_boolean_only_writes_the_boolean_part_with_a_warning(tmp_path, writer,
                                                             has_comments: bool) -> None:
    with pytest.warns(UserWarning, match=r'only the Boolean part.*A\.Price > 2'):
        text = writer(str(tmp_path / 'out'), _read(tmp_path, MIXED), boolean_only=True).transform()
    assert 'A' in text and 'B' in text
    assert ('Boolean part of the model only' in text) == has_comments
    assert '> 2' not in text.replace('A.Price > 2', '')  # only in the note, never as a constraint


@pytest.mark.parametrize('writer, _', _writers(),
                         ids=['splot', 'featureide', 'clafer', 'pl', 'json'])
def test_default_rejection_points_to_boolean_only(tmp_path, writer, _) -> None:
    with pytest.raises(FlamaException, match='boolean_only=True'):
        writer(str(tmp_path / 'out'), _read(tmp_path, MIXED)).transform()


def test_boolean_only_featureide_file_reads_back(tmp_path) -> None:
    from flamapy.metamodels.fm_metamodel.transformations import (  # noqa: PLC0415
        FeatureIDEReader, FeatureIDEWriter,
    )
    out = tmp_path / 'out.xml'
    with pytest.warns(UserWarning):
        FeatureIDEWriter(str(out), _read(tmp_path, MIXED), boolean_only=True).transform()
    back = FeatureIDEReader(str(out)).transform()
    assert len(back.get_constraints()) == 1  # A => B, the Boolean part


def test_boolean_only_on_a_boolean_model_does_not_warn(tmp_path, recwarn) -> None:
    SPLOTWriter(str(tmp_path / 'out'), _read(tmp_path, BOOLEAN), boolean_only=True).transform()
    assert not [w for w in recwarn if 'Boolean part' in str(w.message)]
