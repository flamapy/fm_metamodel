import pytest

from flamapy.core.exceptions import ParsingException
from flamapy.metamodels.fm_metamodel.transformations import AFMReader, AFMWriter, UVLReader


def _write(folder, name, text):
    path = folder / name
    path.write_text(text)
    return str(path)


def test_a_syntax_error_says_where(tmp_path):
    path = _write(tmp_path, 'm.uvl', 'features\n    R\n        optionl\n            A\n')
    with pytest.raises(ParsingException, match='m.uvl could not be read. Syntax error at line 3'):
        UVLReader(path).transform()


def test_a_circular_import_shows_the_chain(tmp_path):
    _write(tmp_path, 'a.uvl', 'imports\n    b\nfeatures\n    A\n        optional\n            b.B\n')
    _write(tmp_path, 'b.uvl', 'imports\n    a\nfeatures\n    B\n        optional\n            a.A\n')
    with pytest.raises(ParsingException, match='Circular import: a.uvl -> b.uvl -> a.uvl'):
        UVLReader(str(tmp_path / 'a.uvl')).transform()


def test_afm_writes_an_open_maximum_as_the_number_of_children(tmp_path):
    path = _write(tmp_path, 'm.uvl',
                  'features\n    R\n        [1..*]\n            A\n            B\n')
    out = str(tmp_path / 'm.afm')
    AFMWriter(out, UVLReader(path).transform()).transform()
    relation, = AFMReader(out).transform().get_relations()
    assert (relation.card_min, relation.card_max) == (1, 2)
