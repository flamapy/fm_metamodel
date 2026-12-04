"""UVLWriter must write String literals of constraints between quotes, so that UVLReader reads
them back as Strings and not as references to features (`a == 'x'` was written `a == x`)."""
import glob
import os
from typing import Any, Optional

import pytest

from flamapy.core.exceptions import FlamaException
from flamapy.core.models.ast import AST, ASTOperation, Node, NodeType
from flamapy.metamodels.fm_metamodel.models import Constraint, FeatureModel
from flamapy.metamodels.fm_metamodel.transformations import UVLReader, UVLWriter, XMLReader


REPRO = 'resources/models/uvl/string_literal_roundtrip.uvl'
UVL_MODELS = sorted(set(glob.glob('resources/**/*.uvl', recursive=True)
                        + glob.glob('tests/**/*.uvl', recursive=True)))
XML_MODELS = sorted(glob.glob('resources/models/fama_test_suite/**/*.xml', recursive=True))


def serialize_node(node: Node) -> str:
    return UVLWriter.serialize_constraint(Constraint('c', AST(node)))


def _round_trip(fm: FeatureModel, tmp_path: Any, name: str = 'model.uvl') -> FeatureModel:
    path = str(tmp_path / name)
    UVLWriter(path, fm).transform()
    return UVLReader(path).transform()


def _node_key(node: Optional[Node]) -> Any:
    """Everything that identifies an AST: data (with its Python type), node type, children."""
    if node is None:
        return None
    return (type(node.data).__name__, node.data, node.node_type,
            _node_key(node.left), _node_key(node.right))


def _model_key(fm: FeatureModel) -> Any:
    features = sorted(
        (f.name, f.feature_type, f.is_abstract,
         sorted((a.name, repr(a.default_value)) for a in f.get_attributes()),
         sorted((r.parent.name, tuple(c.name for c in r.children), r.card_min, r.card_max)
                for r in f.get_relations()))
        for f in fm.get_features())
    constraints = [_node_key(c.ast.root) for c in fm.get_constraints()]
    return features, constraints


def _literals(fm: FeatureModel) -> list[Node]:
    result = []
    for ctc in fm.get_constraints():
        stack = [ctc.ast.root]
        while stack:
            node = stack.pop()
            if node is None:
                continue
            if node.node_type == NodeType.LITERAL:
                result.append(node)
            stack.extend((node.left, node.right))
    return result


def test_repro_keeps_string_literals(tmp_path) -> None:
    fm = UVLReader(REPRO).transform()
    text = UVLWriter(None, fm).transform()
    assert "a == 'x'" in text
    assert "a != 'y.z'" in text
    back = _round_trip(fm, tmp_path)
    assert _model_key(back) == _model_key(fm)
    assert sorted(n.data for n in _literals(back)) == ['x', 'y.z']


def test_reader_strips_only_the_delimiters() -> None:
    fm = UVLReader('resources/models/uvl/string_literals.uvl').transform()
    strings = {n.data for n in _literals(fm) if isinstance(n.data, str)}
    assert strings == {'flag', 'or', '42', 'true', 'say "hi" please', 'has.dots and spaces',
                       'C:\\temp', 'a.b'}


@pytest.mark.parametrize('node, expected', [
    (Node('x', node_type=NodeType.LITERAL), "'x'"),
    (Node('y.z', node_type=NodeType.LITERAL), "'y.z'"),
    (Node('or', node_type=NodeType.LITERAL), "'or'"),
    (Node('42', node_type=NodeType.LITERAL), "'42'"),
    (Node('say "hi"', node_type=NodeType.LITERAL), "'say \"hi\"'"),
    (Node(42, node_type=NodeType.LITERAL), '42'),
    (Node(1.5, node_type=NodeType.LITERAL), '1.5'),
    (Node(True, node_type=NodeType.LITERAL), 'true'),
    (Node("'x'"), "'x'"),                         # a constant already written with its quotes
    (Node('x', node_type=NodeType.FEATURE), 'x'),
    (Node('y.z', node_type=NodeType.FEATURE), 'y.z'),
    (Node('or', node_type=NodeType.FEATURE), '"or"'),
    (Node('x'), 'x'),                             # untyped nodes are references, as before
])
def test_serialize_term(node: Node, expected: str) -> None:
    equation = Node(ASTOperation.EQUALS, Node('a', node_type=NodeType.FEATURE), node)
    assert serialize_node(equation) == f'a == {expected}'


@pytest.mark.parametrize('text', ["it's", '', 'two\nlines', 'cr\rhere'])
def test_unrepresentable_string_literal_is_rejected(text: str) -> None:
    equation = Node(ASTOperation.EQUALS, Node('a', node_type=NodeType.FEATURE),
                    Node(text, node_type=NodeType.LITERAL))
    with pytest.raises(FlamaException, match='cannot be written as a UVL String literal'):
        serialize_node(equation)


def _read_or_skip(path: str) -> FeatureModel:
    try:
        return UVLReader(path).transform()
    except Exception as exc:  # pylint: disable=broad-except
        pytest.skip(f'UVLReader cannot read {path}: {type(exc).__name__}: {exc}')


@pytest.mark.parametrize('path', UVL_MODELS)
def test_uvl_round_trip_is_identity(path: str, tmp_path) -> None:
    fm = _read_or_skip(path)
    back = _round_trip(fm, tmp_path)
    assert _model_key(back) == _model_key(fm)


@pytest.mark.parametrize('path', XML_MODELS)
def test_xml_model_uvl_round_trip_is_identity(path: str, tmp_path) -> None:
    once = _round_trip(XMLReader(path).transform(), tmp_path, 'once.uvl')
    twice = _round_trip(once, tmp_path, 'twice.uvl')
    assert _model_key(twice) == _model_key(once)


def test_z3_count_is_kept(tmp_path) -> None:
    z3_operations = pytest.importorskip('flamapy.metamodels.z3_metamodel.operations')
    z3_transformations = pytest.importorskip('flamapy.metamodels.z3_metamodel.transformations')

    def count(fm: FeatureModel) -> int:
        z3_model = z3_transformations.FmToZ3(fm).transform()
        return int(z3_operations.Z3ConfigurationsNumber().execute(z3_model).get_result())

    fm = UVLReader(REPRO).transform()
    assert count(_round_trip(fm, tmp_path)) == count(fm) == 2


def test_z3_dead_features_are_kept(tmp_path) -> None:
    """Z3ConfigurationsNumber enumerates, so it never ends on unbounded Integer/Real features:
    compare satisfiability and dead features instead (`flag` needs name == 'a.b', but the model
    needs name == 'flag')."""
    z3_operations = pytest.importorskip('flamapy.metamodels.z3_metamodel.operations')
    z3_transformations = pytest.importorskip('flamapy.metamodels.z3_metamodel.transformations')

    def analyse(fm: FeatureModel) -> tuple[bool, list[str]]:
        satisfiable = z3_operations.Z3Satisfiable().execute(
            z3_transformations.FmToZ3(fm).transform()).get_result()
        dead = z3_operations.Z3DeadFeatures().execute(
            z3_transformations.FmToZ3(fm).transform()).get_result()
        return satisfiable, sorted(str(f) for f in dead)

    fm = UVLReader('resources/models/uvl/string_literals.uvl').transform()
    assert analyse(_round_trip(fm, tmp_path)) == analyse(fm) == (True, ['flag'])


def test_z3_count_depends_on_the_string_values(tmp_path) -> None:
    """`b` excludes the only value `a` may take, so `b` is dead: one configuration, not two."""
    z3_operations = pytest.importorskip('flamapy.metamodels.z3_metamodel.operations')
    z3_transformations = pytest.importorskip('flamapy.metamodels.z3_metamodel.transformations')
    path = tmp_path / 'dead.uvl'
    path.write_text("features\n\tr\n\t\tmandatory\n\t\t\tString a\n\t\toptional\n\t\t\tb\n"
                    "constraints\n\ta == 'x.y'\n\tb => a != 'x.y'\n")
    fm = _round_trip(UVLReader(str(path)).transform(), tmp_path, 'back.uvl')
    z3_model = z3_transformations.FmToZ3(fm).transform()
    assert z3_operations.Z3ConfigurationsNumber().execute(z3_model).get_result() == 1


def test_files_exist() -> None:
    assert os.path.exists(REPRO)
    assert UVL_MODELS and XML_MODELS
