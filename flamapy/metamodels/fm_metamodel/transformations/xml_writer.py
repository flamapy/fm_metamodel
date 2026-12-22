import warnings
from xml.dom import minidom
import xml.etree.ElementTree as ET

from flamapy.core.exceptions import FlamaException
from flamapy.core.models.ast import ASTOperation, Node
from flamapy.core.transformations import ModelToText

from flamapy.metamodels.fm_metamodel.models import Constraint, Feature, FeatureModel, Relation
from flamapy.metamodels.fm_metamodel.transformations.constraint_support import (
    describe_constraints,
    reject_non_boolean_constraints,
)

_Relation = tuple[str, str, str]  # ('requires' | 'excludes', feature, feature)


class XMLWriter(ModelToText):
    """Serialize a FeatureModel to FAMA XML format.

    This is the counterpart of XMLReader. The output is readable by XMLReader
    and compatible with the FaMA analysis tool.

    The format only has requires/excludes cross-tree constraints. A constraint that is
    equivalent to several of them (``A => B & C``) is written as such. A model
    with any other constraint is rejected, because the file would describe a different model:
    ``boolean_only=True`` leaves out the arithmetic, aggregate and string constraints, and
    ``skip_unsupported_constraints=True`` the Boolean ones that the format cannot express, both
    with a warning. The latter are in ``skipped_constraints`` after ``transform()``.
    """

    @staticmethod
    def get_destination_extension() -> str:
        return 'xml'

    def __init__(self, path: str, source_model: FeatureModel, *,
                 boolean_only: bool = False,
                 skip_unsupported_constraints: bool = False) -> None:
        self._path = path
        self._source_model = source_model
        self._boolean_only = boolean_only
        self._skip_unsupported = skip_unsupported_constraints
        self.skipped_constraints: list[str] = []

    def transform(self) -> str:
        reject_non_boolean_constraints(self._source_model, 'FaMa XML', self._boolean_only)
        self.skipped_constraints = []

        fm_el = ET.Element('feature-model')
        fm_el.set('xmlns:xsi', 'http://www.w3.org/2001/XMLSchema-instance')
        fm_el.set('xsi:noNamespaceSchemaLocation', 'feature-model-schema.xsd')

        root_feature = self._source_model.root
        feat_el = ET.SubElement(fm_el, 'feature')
        feat_el.set('name', root_feature.name)

        counters = [0, 0]  # [br_count, sr_count]
        _write_feature(root_feature, feat_el, counters)

        requires_list, excludes_list = self._extract_binary_constraints()

        re_count = 0
        for feat_a, feat_b in requires_list:
            re_count += 1
            req_el = ET.SubElement(fm_el, 'requires')
            req_el.set('name', f'Re-{re_count}')
            req_el.set('feature', feat_a)
            req_el.set('requires', feat_b)

        ex_count = 0
        for feat_a, feat_b in excludes_list:
            ex_count += 1
            exc_el = ET.SubElement(fm_el, 'excludes')
            exc_el.set('name', f'Ex-{ex_count}')
            exc_el.set('feature', feat_a)
            exc_el.set('excludes', feat_b)

        rough_str = ET.tostring(fm_el, encoding='unicode')
        dom = minidom.parseString(rough_str)
        lines = dom.toprettyxml(indent='\t').splitlines()
        if lines and lines[0].startswith('<?xml'):
            lines[0] = '<?xml version="1.0" encoding="UTF-8"?>'
        xml_str = '\n'.join(lines)

        if self._path is not None:
            with open(self._path, 'w', encoding='utf-8') as fh:
                fh.write(xml_str)

        return xml_str

    def _extract_binary_constraints(
        self,
    ) -> tuple[list[tuple[str, str]], list[tuple[str, str]]]:
        """requires/excludes pairs for every constraint FaMa XML can express.

        Besides `A requires B` / `A => B` and `A excludes B`, the equivalent forms
        `A => !B` and `!(A & B)` are written as excludes, `A <=> B` as two requires, and the
        conjunctions of these as all their relations.
        """
        requires_list: list[tuple[str, str]] = []
        excludes_list: list[tuple[str, str]] = []
        unsupported: list[Constraint] = []
        for constraint in self._source_model.get_logical_constraints():
            relations = _binary_relations(constraint.ast.root)
            if relations is None:
                unsupported.append(constraint)
                continue
            for kind, origin, destination in relations:
                target = requires_list if kind == 'requires' else excludes_list
                target.append((origin, destination))
        self._handle_unsupported(unsupported)
        return requires_list, excludes_list

    def _handle_unsupported(self, constraints: list[Constraint]) -> None:
        if not constraints:
            return
        described = (f'{len(constraints)} constraint(s) of the model that are not requires or '
                     f'excludes relations ({describe_constraints(constraints)})')
        if not self._skip_unsupported:
            raise FlamaException(
                f'FaMa XML cannot represent {described}; writing the model without them would '
                'describe a different model. The UVL writer keeps them; '
                'skip_unsupported_constraints=True leaves them out.')
        self.skipped_constraints = [str(constraint) for constraint in constraints]
        warnings.warn(f'FaMa XML leaves out {described}.', UserWarning, stacklevel=4)


def _binary_relations(node: Node) -> list[_Relation] | None:
    """The requires/excludes relations that together mean the same as the constraint, or None
    when FaMa XML cannot express it."""
    op, left, right = node.data, node.left, node.right
    if op == ASTOperation.AND:
        return _all_of([_binary_relations(left), _binary_relations(right)])
    if op == ASTOperation.EQUIVALENCE:
        return _all_of([_implication(left, right), _implication(right, left)])
    if op in (ASTOperation.REQUIRES, ASTOperation.IMPLIES):
        return _implication(left, right)
    if op == ASTOperation.EXCLUDES and left.is_term() and right.is_term():
        return [('excludes', str(left.data), str(right.data))]
    if op == ASTOperation.NOT and left.data == ASTOperation.AND \
            and left.left.is_term() and left.right.is_term():
        return [('excludes', str(left.left.data), str(left.right.data))]
    return None


def _implication(condition: Node, consequence: Node) -> list[_Relation] | None:
    """``condition => consequence``: A | B => C is A => C and B => C, and A => B & C is A => B
    and A => C."""
    if condition.data == ASTOperation.OR:
        return _all_of([_implication(condition.left, consequence),
                        _implication(condition.right, consequence)])
    if consequence.data == ASTOperation.AND:
        return _all_of([_implication(condition, consequence.left),
                        _implication(condition, consequence.right)])
    if not condition.is_term():
        return None
    if consequence.is_term():
        return [('requires', str(condition.data), str(consequence.data))]
    if consequence.data == ASTOperation.NOT and consequence.left.is_term():
        return [('excludes', str(condition.data), str(consequence.left.data))]
    return None


def _all_of(parts: list[list[_Relation] | None]) -> list[_Relation] | None:
    relations: list[_Relation] = []
    for part in parts:
        if part is None:
            return None
        relations += part
    return relations


def _write_feature(feature: Feature, parent_el: ET.Element, counters: list[int]) -> None:
    """Recursively append FAMA XML child elements to *parent_el*."""
    for relation in feature.get_relations():
        _write_relation(relation, parent_el, counters)


def _write_relation(relation: Relation, parent_el: ET.Element, counters: list[int]) -> None:
    children = list(relation.children)
    if len(children) == 1:
        counters[0] += 1
        br_el = ET.SubElement(parent_el, 'binaryRelation')
        br_el.set('name', f'BR-{counters[0]}')

        card_el = ET.SubElement(br_el, 'cardinality')
        card_el.set('min', str(relation.card_min))
        card_el.set('max', str(relation.card_max))

        child = children[0]
        sol_el = ET.SubElement(br_el, 'solitaryFeature')
        sol_el.set('name', child.name)
        _write_feature(child, sol_el, counters)

    elif len(children) > 1:
        counters[1] += 1
        sr_el = ET.SubElement(parent_el, 'setRelation')
        sr_el.set('name', f'SR-{counters[1]}')

        card_el = ET.SubElement(sr_el, 'cardinality')
        card_el.set('min', str(relation.card_min))
        card_el.set('max', str(relation.card_max))

        for child in children:
            gf_el = ET.SubElement(sr_el, 'groupedFeature')
            gf_el.set('name', child.name)
            _write_feature(child, gf_el, counters)
