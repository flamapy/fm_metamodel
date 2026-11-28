import string

from flamapy.core.transformations import ModelToText
from flamapy.metamodels.fm_metamodel.models import (
    FeatureModel,
    Feature,
    Constraint
)
from flamapy.metamodels.fm_metamodel.transformations.constraint_support import (
    reject_non_boolean_constraints,
    xml_comment,
)

TAB = '\t'


class SPLOTWriter(ModelToText):

    @staticmethod
    def get_destination_extension() -> str:
        return 'sxfm'

    def __init__(self, path: str, source_model: FeatureModel, *,
                 boolean_only: bool = False) -> None:
        """With ``boolean_only=True`` a model with arithmetic, aggregate or string constraints is
        written without them, with a warning and a note in the file; by default it is rejected
        (flamapy/flamapy#5)."""
        self.path = path
        self.source_model = source_model
        self.boolean_only = boolean_only

    def transform(self) -> str:
        note = reject_non_boolean_constraints(self.source_model, 'SPLOT', self.boolean_only)
        splot_str = fm_to_splot(self.source_model)
        if note:
            header, rest = splot_str.split('\n', 1)
            splot_str = f'{header}\n<!-- {xml_comment(note)} -->\n{rest}'
        if self.path is not None:
            with open(self.path, 'w', encoding='utf8') as file:
                file.write(splot_str)
        return splot_str


def fm_to_splot(model: FeatureModel) -> str:
    lines = []
    lines.append('<?xml version="1.0" encoding="UTF-8" standalone="no"?>')
    model_name = model.root.name.replace(' ', '')
    lines.append(f'<feature_model name="{model_name}">')
    lines.append('<feature_tree>')
    lines.append(f':r {safename(model.root.name)} ({safename(model.root.name)})')
    lines.extend(add_features(model.root, 1))
    lines.append('</feature_tree>')
    lines.append('<constraints>')
    lines.extend(add_constraints(model.ctcs))
    lines.append('</constraints>')
    lines.append('</feature_model>')
    return '\n'.join(lines)


def add_features(feature: Feature, n_tabs: int) -> list[str]:
    lines = []
    indentation = TAB * n_tabs
    for relation in feature.get_relations():
        if relation.is_optional():
            child = relation.children[0]
            lines.append(indentation + f':o {safename(child.name)} ({safename(child.name)})')
            lines.extend(add_features(child, n_tabs + 1))
        elif relation.is_mandatory():
            child = relation.children[0]
            lines.append(indentation + f':m {safename(child.name)} ({safename(child.name)})')
            lines.extend(add_features(child, n_tabs + 1))
        elif relation.is_group():  # or, alternative, mutex and any other [m,n]
            card_max = '*' if relation.card_max == -1 else relation.card_max
            lines.append(indentation + f':g [{relation.card_min},{card_max}]')
            for child in relation.children:
                lines.append(
                    indentation + TAB + f': {safename(child.name)} ({safename(child.name)})'
                )
                lines.extend(add_features(child, n_tabs + 2))
    return lines


def add_constraints(constraints: list[Constraint]) -> list[str]:
    lines = []
    index = 1
    indentation = TAB
    for ctc in constraints:
        cnf_clauses = ctc.ast.get_clauses()
        for clause in cnf_clauses:
            clause_list_str = [
                '~' + safename(t[1:]) if t.startswith('-')
                else safename(t)
                for t in clause
            ]
            clause_str = ' or '.join(clause_list_str)
            lines.append(indentation + f'C{index}: {clause_str}')
            index += 1
    return lines


def safename(name: str) -> str:
    return f'"{name}"' if any(char not in safecharacters() for char in name) else name


def safecharacters() -> str:
    return string.ascii_letters + string.digits + '_'
