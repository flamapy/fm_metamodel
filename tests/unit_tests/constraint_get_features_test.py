"""Constraint.get_features() returns the features a constraint names, also inside len, sum, avg,
floor and ceil, and neither the string literals nor the attribute name of sum/avg."""
import pytest

from flamapy.metamodels.fm_metamodel.transformations import UVLReader

MODEL = """features
    R
        optional
            A {c 1}
            String S
            Integer N
constraints
    """


@pytest.mark.parametrize('constraint, features', [
    ('len(S) == 3', ['S']),
    ('A => len(S) > 2', ['A', 'S']),
    ('floor(N) > 2', ['N']),
    ('ceil(N) + 1 > 2', ['N']),
    ('sum(c) > 0', []),
    ('sum(c, A) > 0', ['A']),
    ('avg(c, A) > 0 & !S', ['A', 'S']),
    ("S == 'A'", ['S']),
    ('A.c > 0', ['A.c']),
])
def test_get_features(tmp_path, constraint: str, features: list[str]) -> None:
    path = tmp_path / 'model.uvl'
    path.write_text(MODEL + constraint + '\n')
    ctc = UVLReader(str(path)).transform().get_constraints()[0]
    assert sorted(ctc.get_features()) == features
