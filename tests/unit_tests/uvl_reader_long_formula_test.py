"""UVLReader reads long flat `a | b | c | ...` and `&` chains without a RecursionError.

The chain was read with one Python call per operand, so it failed beyond ~500 operands. It is
now read iteratively into a balanced tree (depth ~log2 n) with the same semantics.
"""
import itertools
import math
import random
import sys
from typing import Callable, Optional

import pytest

from flamapy.core.models.ast import ASTOperation, Node, NodeType
from flamapy.metamodels.fm_metamodel.models import FeatureModel
from flamapy.metamodels.fm_metamodel.transformations import UVLReader, UVLWriter


OPERATORS = {'|': ASTOperation.OR, '&': ASTOperation.AND}


def _write_model(path: str, names: list[str], constraints: list[str]) -> None:
    with open(path, 'w', encoding='utf-8') as file:
        file.write('features\n\tr\n\t\toptional\n')
        file.writelines(f'\t\t\t{name}\n' for name in names)
        file.write('constraints\n')
        file.writelines(f'\t{constraint}\n' for constraint in constraints)


def _chain_model(tmp_path, size: int, operator: str) -> tuple[FeatureModel, list[str]]:
    names = [f'f{i}' for i in range(size)]
    path = str(tmp_path / f'chain_{size}.uvl')
    _write_model(path, names, [f' {operator} '.join(names)])
    return UVLReader(path).transform(), names


def _depth(root: Node) -> int:
    depth = 0
    stack: list[tuple[Optional[Node], int]] = [(root, 1)]
    while stack:
        node, level = stack.pop()
        if node is None:
            continue
        depth = max(depth, level)
        stack.extend(((node.left, level + 1), (node.right, level + 1)))
    return depth


def _leaves_and_operators(root: Node) -> tuple[list[object], set[object]]:
    """The leaves from left to right and the set of operators, without recursion."""
    leaves, operators = [], set()
    stack: list[Optional[Node]] = [root]
    while stack:
        node = stack.pop()
        if node is None:
            continue
        if node.is_op():
            operators.add(node.data)
            stack.extend((node.right, node.left))
        else:
            leaves.append(node.data)
    return leaves, operators


def _same_ast(first: Node, second: Node) -> bool:
    stack: list[tuple[Optional[Node], Optional[Node]]] = [(first, second)]
    while stack:
        one, other = stack.pop()
        if one is None or other is None:
            if one is not other:
                return False
            continue
        if (one.data, one.node_type) != (other.data, other.node_type):
            return False
        stack.extend(((one.left, other.left), (one.right, other.right)))
    return True


def _evaluate(node: Node, values: dict[str, bool]) -> bool:
    """Truth value of a Boolean AST (its depth is small: the trees here are balanced)."""
    if node.data == ASTOperation.NOT:
        return not _evaluate(node.left, values)
    if node.data == ASTOperation.AND:
        return _evaluate(node.left, values) and _evaluate(node.right, values)
    if node.data == ASTOperation.OR:
        return _evaluate(node.left, values) or _evaluate(node.right, values)
    if node.data == ASTOperation.IMPLIES:
        return not _evaluate(node.left, values) or _evaluate(node.right, values)
    if node.data == ASTOperation.EQUIVALENCE:
        return _evaluate(node.left, values) == _evaluate(node.right, values)
    return values[node.data]


SIZES = [600, 2000, 10000]


@pytest.mark.parametrize('operator', ['|', '&'])
@pytest.mark.parametrize('size', SIZES)
def test_long_chain_is_read_as_a_balanced_tree(tmp_path, size: int, operator: str) -> None:
    limit = sys.getrecursionlimit()
    fm, names = _chain_model(tmp_path, size, operator)
    assert sys.getrecursionlimit() == limit
    root = fm.get_constraints()[0].ast.root
    leaves, operators = _leaves_and_operators(root)
    assert leaves == names
    assert operators == {OPERATORS[operator]}
    assert _depth(root) == math.ceil(math.log2(size)) + 1


@pytest.mark.parametrize('operator', ['|', '&'])
@pytest.mark.parametrize('size', SIZES)
def test_long_chain_writer_round_trip(tmp_path, size: int, operator: str) -> None:
    fm, _ = _chain_model(tmp_path, size, operator)
    path = str(tmp_path / 'written.uvl')
    UVLWriter(path, fm).transform()
    back = UVLReader(path).transform()
    assert _same_ast(back.get_constraints()[0].ast.root, fm.get_constraints()[0].ast.root)


@pytest.mark.parametrize('operator', ['|', '&'])
@pytest.mark.parametrize('size', SIZES)
def test_long_chain_pysat_semantics(tmp_path, size: int, operator: str) -> None:
    transformations = pytest.importorskip('flamapy.metamodels.pysat_metamodel.transformations')
    solvers = pytest.importorskip('pysat.solvers')
    fm, names = _chain_model(tmp_path, size, operator)
    sat_model = transformations.FmToPysat(fm).transform()
    variables = [sat_model.variables[name] for name in names]
    with solvers.Solver(bootstrap_with=sat_model.get_all_clauses()) as solver:
        assert solver.solve()
        last_only = [-v for v in variables[:-1]] + [variables[-1]]
        if operator == '|':
            # At least one operand: none is UNSAT, any single one (even the last) is SAT.
            assert not solver.solve(assumptions=[-v for v in variables])
            assert solver.solve(assumptions=last_only)
        else:
            # Every operand: dropping any one (even the last) is UNSAT.
            assert solver.solve(assumptions=variables)
            assert not solver.solve(assumptions=[-variables[-1]])
            assert not solver.solve(assumptions=[-variables[size // 2]])


@pytest.mark.parametrize('operator', ['|', '&'])
@pytest.mark.parametrize('size', [600, 2000])
def test_long_chain_bdd_count(tmp_path, size: int, operator: str) -> None:
    operations = pytest.importorskip('flamapy.metamodels.bdd_metamodel.operations')
    transformations = pytest.importorskip('flamapy.metamodels.bdd_metamodel.transformations')
    fm, _ = _chain_model(tmp_path, size, operator)
    bdd_model = transformations.FmToBDD(fm).transform()
    count = operations.BDDConfigurationsNumber().execute(bdd_model).get_result()
    # n optional features: every non-empty selection for an OR, only the full one for an AND.
    assert count == (2 ** size - 1 if operator == '|' else 1)


@pytest.mark.parametrize('operator', ['|', '&'])
@pytest.mark.parametrize('size', SIZES)
def test_long_chain_z3_satisfiable(tmp_path, size: int, operator: str) -> None:
    operations = pytest.importorskip('flamapy.metamodels.z3_metamodel.operations')
    transformations = pytest.importorskip('flamapy.metamodels.z3_metamodel.transformations')
    fm, _ = _chain_model(tmp_path, size, operator)
    z3_model = transformations.FmToZ3(fm).transform()
    assert operations.Z3Satisfiable().execute(z3_model).get_result()


VARIABLES = ['a', 'b', 'c', 'd', 'e']


def _implies(left: bool, right: bool) -> bool:
    return not left or right


# The meaning of each formula as the reader read it before (one binary node per operator,
# left-nested chains; UVL precedence ! > & > | > => > <=>).
MIXED: list[tuple[str, Callable[..., bool]]] = [
    ('(a | b | c) & !d => e',
     lambda a, b, c, d, e: _implies((a or b or c) and not d, e)),
    ('a | b & c | d', lambda a, b, c, d, e: a or (b and c) or d),
    ('a & b | c & d & e', lambda a, b, c, d, e: (a and b) or (c and d and e)),
    ('!(a | b | c | d) <=> e & a & b',
     lambda a, b, c, d, e: (not (a or b or c or d)) == (e and a and b)),
    ('a => b => c', lambda a, b, c, d, e: _implies(_implies(a, b), c)),
    ('a <=> b <=> c', lambda a, b, c, d, e: (a == b) == c),
    ('a | b | c => d & e & a | !b', lambda a, b, c, d, e: _implies(a or b or c,
                                                                   (d and e and a) or not b)),
    ('(a | (b | (c | d))) & ((a & b) & c)',
     lambda a, b, c, d, e: (a or b or c or d) and a and b and c),
]


@pytest.mark.parametrize('formula, meaning', MIXED, ids=[f for f, _ in MIXED])
def test_mixed_formula_truth_table(tmp_path, formula: str,
                                   meaning: Callable[..., bool]) -> None:
    path = str(tmp_path / 'mixed.uvl')
    _write_model(path, VARIABLES, [formula])
    root = UVLReader(path).transform().get_constraints()[0].ast.root
    for bits in itertools.product([False, True], repeat=len(VARIABLES)):
        values = dict(zip(VARIABLES, bits))
        assert _evaluate(root, values) == meaning(*bits), values


def _random_formula(rng: random.Random, depth: int, top: bool = False) -> str:
    if depth == 0 or (not top and rng.random() < 0.2):
        return ('!' if rng.random() < 0.3 else '') + rng.choice(VARIABLES)
    operator = rng.choice(['|', '&'])
    operands = [_random_formula(rng, depth - 1) for _ in range(rng.randint(2, 12))]
    return f'({f" {operator} ".join(operands)})'


def test_random_and_or_formulas_truth_table(tmp_path) -> None:
    """With only !, & and | (and parentheses) UVL and Python have the same precedence, so
    Python evaluates the reference meaning of each formula; most have hundreds of operands."""
    rng = random.Random(2026)
    formulas = [_random_formula(rng, 3, top=True)[1:-1] for _ in range(40)]
    path = str(tmp_path / 'random.uvl')
    _write_model(path, VARIABLES, formulas)
    constraints = UVLReader(path).transform().get_constraints()
    assert len(constraints) == len(formulas)
    python = [formula.replace('!', ' not ').replace('&', ' and ').replace('|', ' or ')
              for formula in formulas]
    for bits in itertools.product([False, True], repeat=len(VARIABLES)):
        values = dict(zip(VARIABLES, bits))
        for formula, constraint in zip(python, constraints):
            assert (_evaluate(constraint.ast.root, values)
                    == eval(formula, {}, values)), (formula, values)  # noqa: S307


@pytest.mark.parametrize('formula, expected', [
    ('a | b', '(OR a b)'),
    ('a | b | c', '(OR (OR a b) c)'),
    ('a & b & c', '(AND (AND a b) c)'),
    ('a | b | c | d', '(OR (OR a b) (OR c d))'),
    ('a | (b | c) | d', '(OR (OR a (OR b c)) d)'),  # a parenthesized chain is one operand
    ('a | b & c & d | e', '(OR (OR a (AND (AND b c) d)) e)'),
])
def test_short_chains_shape(tmp_path, formula: str, expected: str) -> None:
    """Up to three operands the tree is the left-nested one the parse tree has."""
    def text(node: Node) -> str:
        if node.is_op():
            return f'({node.data.value} {text(node.left)} {text(node.right)})'
        assert node.node_type == NodeType.FEATURE
        return str(node.data)

    path = str(tmp_path / 'short.uvl')
    _write_model(path, VARIABLES, [formula])
    assert text(UVLReader(path).transform().get_constraints()[0].ast.root) == expected
