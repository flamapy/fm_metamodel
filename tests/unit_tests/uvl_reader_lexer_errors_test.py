"""A character the UVL lexer cannot tokenize is reported instead of silently skipped (issue #112).

By default the reader warns and reads the model without the character, as it did before, so models
in the wild such as those whose root is `_Root_` keep reading; with `strict=True` it fails, as a
syntax error of the parser does.
"""
import pytest

from flamapy.core.exceptions import FlamaException
from flamapy.metamodels.fm_metamodel.transformations import UVLReader

LEADING_UNDERSCORE = 'features\n    Root\n        optional\n            _A\n            B\n'
DOTTED_QUOTED_NAME = 'features\n    "Fun.Fun"\n'


def _read(tmp_path, text: str, **kwargs):
    src = tmp_path / 'model.uvl'
    src.write_text(text)
    return UVLReader(str(src), **kwargs).transform()


def test_leading_underscore_warns_and_reads_by_default(tmp_path) -> None:
    with pytest.warns(UserWarning, match='skipped characters'):
        fm = _read(tmp_path, LEADING_UNDERSCORE)
    assert sorted(f.name for f in fm.get_features()) == ['A', 'B', 'Root']


@pytest.mark.parametrize('text', [LEADING_UNDERSCORE, DOTTED_QUOTED_NAME],
                         ids=['leading_underscore', 'dot_in_quoted_name'])
def test_strict_raises_flama_exception(tmp_path, text: str) -> None:
    with pytest.raises(FlamaException):
        _read(tmp_path, text, strict=True)


def test_valid_model_reads_without_warning(tmp_path, recwarn) -> None:
    fm = _read(tmp_path, 'features\n    Root\n        optional\n            A\n            B\n',
               strict=True)
    assert sorted(f.name for f in fm.get_features()) == ['A', 'B', 'Root']
    assert not [w for w in recwarn if issubclass(w.category, UserWarning)
                and 'skipped characters' in str(w.message)]
