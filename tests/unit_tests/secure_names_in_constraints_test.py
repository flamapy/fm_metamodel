"""FMSecureFeaturesNames renames every reference to a feature in the constraints, and only those."""
import pytest

from flamapy.metamodels.fm_metamodel.models.malformations import find_malformations
from flamapy.metamodels.fm_metamodel.transformations import (
    ClaferWriter, FMSecureFeaturesNames, PLWriter, UVLReader)

MODEL = """features
    R
        optional
            "my A" {"my N" 1, fast true}
            Integer "my N"
            String "my S"
            B
constraints
    """


def _read(tmp_path, constraint: str):
    path = tmp_path / 'model.uvl'
    path.write_text(MODEL + constraint + '\n')
    return UVLReader(str(path)).transform()


@pytest.mark.parametrize('constraint, expected', [
    ('"my N" > 2', 'GREATER[my_N][2]'),
    ('floor("my N") > 2', 'GREATER[FLOOR[my_N][]][2]'),
    ('len("my S") > 2', 'GREATER[LEN[my_S][]][2]'),
    ('"my A".fast => B', 'IMPLIES[my_A.fast][B]'),
    ('sum("my N", "my A") > 0', 'GREATER[SUM[my N][my_A]][0]'),
    ('"my S" == \'my A\'', 'EQUALS[my_S][my A]'),
])
def test_references_are_renamed(tmp_path, constraint: str, expected: str) -> None:
    fm = FMSecureFeaturesNames(_read(tmp_path, constraint)).transform()
    assert str(fm.get_constraints()[0].ast).replace("'", '') == expected
    assert find_malformations(fm) == []


@pytest.mark.parametrize('writer', [ClaferWriter, PLWriter])
def test_an_attribute_used_as_a_condition_is_not_written_as_a_feature(tmp_path, writer) -> None:
    fm = _read(tmp_path, 'B => "my A".fast')
    writer(str(tmp_path / 'out'), fm, boolean_only=True).transform()
    text = (tmp_path / 'out').read_text()
    assert 'my A.fast' not in text and 'my_A.fast' not in text
