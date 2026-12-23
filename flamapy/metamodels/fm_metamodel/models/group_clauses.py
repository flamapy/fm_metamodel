"""The clauses of a group cardinality [min..max], shared by the CNF and BDD encodings.

Under a selected parent, "at least min of the n children" means that every set of n-min+1
children has a selected one, and "at most max" that every set of max+1 children has an
unselected one. These are the fewest clauses that say it over the features alone. Their number
is still combinatorial for bounds far from 0 and n, so the encodings count the children instead
when a group needs more than MAX_GROUP_CLAUSES.
"""
import itertools
import math
from typing import Iterator, TypeVar

from flamapy.metamodels.fm_metamodel.models.feature_model import Relation

T = TypeVar('T')

MAX_GROUP_CLAUSES = 1000


def group_bounds(relation: Relation) -> tuple[int, int]:
    """The bounds of a group, with an unbounded maximum (-1) as its number of children."""
    n_children = len(relation.children)
    return relation.card_min, n_children if relation.card_max == -1 else relation.card_max


def at_least_count(n_children: int, card_min: int) -> int:
    """How many sets `at_least_sets` yields, computed without building them."""
    if card_min <= 0:
        return 0
    return math.comb(n_children, n_children - card_min + 1) if card_min <= n_children else 1


def at_most_count(n_children: int, card_max: int) -> int:
    """How many sets `at_most_sets` yields, computed without building them."""
    return math.comb(n_children, card_max + 1) if card_max < n_children else 0


def at_least_sets(children: list[T], card_min: int) -> Iterator[tuple[T, ...]]:
    """The sets of children that need a selected one. The empty set, which cannot have it,
    says that the group has fewer than `card_min` children."""
    if card_min > 0:
        yield from itertools.combinations(children, max(len(children) - card_min + 1, 0))


def at_most_sets(children: list[T], card_max: int) -> Iterator[tuple[T, ...]]:
    """The sets of children that need an unselected one."""
    if card_max < len(children):
        yield from itertools.combinations(children, card_max + 1)


def is_large_group(n_children: int, card_min: int, card_max: int) -> bool:
    """Whether the bounds of a group need too many clauses to be written over the features."""
    return (at_least_count(n_children, card_min)
            + at_most_count(n_children, card_max)) > MAX_GROUP_CLAUSES
