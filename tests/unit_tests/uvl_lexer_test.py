import pytest
from antlr4 import CommonTokenStream, InputStream
from uvl.UVLCustomLexer import UVLCustomLexer
from antlr4.error.ErrorListener import ErrorListener
from uvl.UVLPythonLexer import UVLPythonLexer
from uvl.UVLPythonParser import UVLPythonParser

from flamapy.core.exceptions import FlamaException
from flamapy.metamodels.fm_metamodel.transformations import UVLReader
from flamapy.metamodels.fm_metamodel.transformations._uvl_lexer import _DECISIONS_TO_DFA, uvl_lexer
from flamapy.metamodels.fm_metamodel.transformations._uvl_parser import uvl_parser

MODELS = {
    "groups_and_constraints": """namespace Shop

features
    Shop {abstract}
        mandatory
            Catalog
            Payment
                or
                    PayPal
                    "Credit Card"
        optional
            Search
                alternative
                    Basic
                    Advanced
constraints
    "Credit Card" => Advanced
    !(Basic & PayPal) | Search
""",
    "attributes_and_types": """include
    Arithmetic.*
    Type.*
features
    Root {Price 1.5, Name 'root', Vegan, Tags [1, 2, 3], Nested {A 1}}
        optional
            Integer Scoops {Cost 0.10}
            String Label
            Leaf cardinality [1..3]
constraints
    Scoops > 1 & Scoops < 5
    sum(Cost) < 10
    len(Label) > 2
""",
    "comments_and_blank_lines": """// leading comment

features
    /* block
       comment */
    A
        optional   // trailing comment
            B

            C
""",
    "crlf": "features\r\n    A\r\n        optional\r\n            B\r\n",
    "tabs": "features\n\tA\n\t\toptional\n\t\t\tB\n",
    "indented_first_line": "  features\n      A\n",
    "indented_first_line_tab": "\tfeatures\n\tA\n",
    "leading_spaces_then_comment": "  // c\nfeatures\n    A\n",
    "leading_blank_line_with_spaces": "   \nfeatures\n    A\n",
    "empty": "",
    "only_spaces": "    ",
}


def _tokens(lexer: UVLCustomLexer) -> list[tuple]:
    stream = CommonTokenStream(lexer)
    stream.fill()
    return [(t.type, t.text, t.line, t.column, t.start, t.stop) for t in stream.tokens]


@pytest.mark.parametrize("name", sorted(MODELS))
def test_patched_lexer_produces_the_same_tokens(name):
    text = MODELS[name]
    # Twice: on the second pass the patched lexer's cached start state is already filled
    # when the model's first token is lexed.
    for _ in range(2):
        assert _tokens(uvl_lexer(InputStream(text))) == _tokens(UVLCustomLexer(InputStream(text)))


@pytest.mark.skipif(not hasattr(UVLPythonLexer, "NEWLINE_sempred"),
                    reason="installed uvlparser has no NEWLINE predicate")
def test_patched_lexer_caches_its_start_state_privately():
    _tokens(uvl_lexer(InputStream(MODELS["groups_and_constraints"])))
    assert _DECISIONS_TO_DFA[UVLPythonLexer.DEFAULT_MODE].s0 is not None
    # The DFA cache shared by stock UVL lexers is left alone.
    assert UVLPythonLexer.decisionsToDFA[UVLPythonLexer.DEFAULT_MODE].s0 is None


def test_reader_still_rejects_an_indented_first_line(tmp_path):
    path = tmp_path / "indented.uvl"
    path.write_text(MODELS["indented_first_line"])
    with pytest.raises(FlamaException):
        UVLReader(str(path)).transform()


def test_reader_reads_models_with_the_patched_lexer(tmp_path):
    path = tmp_path / "shop.uvl"
    path.write_text(MODELS["groups_and_constraints"])
    feature_model = UVLReader(str(path)).transform()
    assert [f.name for f in feature_model.get_features()] == [
        "Shop", "Catalog", "Payment", "PayPal", "Credit Card", "Search", "Basic", "Advanced"]
    assert len(feature_model.get_constraints()) == 2


BROKEN = {
    "unclosed_attributes": "features\n    A {Price 1\n        optional\n            B\n",
    "two_names": "features\n    A B\n        optional\n            C\n",
    "missing_group": "features\n    A\n        B\n",
    "missing_operand": "features\n    A\n        optional\n            B\nconstraints\n    A &\n",
    "unbalanced": "features\n    A\n        optional\n            B\nconstraints\n    ((A | B)\n",
    "unknown_characters": "features\n    _A_\n        optional\n            B\n            ñ\n",
    "unclosed_string": "features\n    \"A\n        optional\n            B\n",
    "odd_indentation": "features\n    A\n        optional\n            B\n          C\n",
}


class _Errors(ErrorListener):
    def __init__(self) -> None:
        super().__init__()
        self.errors: list[tuple] = []

    def syntaxError(self, recognizer, offendingSymbol, line, column, msg, e) -> None:  # noqa: PLR0913, PLR0917
        self.errors.append((line, column, msg))


def _tree_and_errors(lexer: UVLCustomLexer, make_parser) -> tuple[str, list[tuple], list[tuple]]:
    lexer_errors, parser_errors = _Errors(), _Errors()
    lexer.removeErrorListeners()
    lexer.addErrorListener(lexer_errors)
    parser = make_parser(lexer)
    parser.removeErrorListeners()
    parser.addErrorListener(parser_errors)
    tree = parser.featureModel()
    return tree.toStringTree(recog=parser), lexer_errors.errors, parser_errors.errors


@pytest.mark.parametrize("name", sorted(MODELS) + sorted(BROKEN))
def test_the_faster_parser_gives_the_same_tree_and_errors(name):
    text = {**MODELS, **BROKEN}[name]
    # Twice: when ANTLR recovers from an error it adds tokens to its cached sets, so the
    # "expecting" part of a message can change the first time that a process sees an error.
    for _ in range(2):
        expected = _tree_and_errors(UVLCustomLexer(InputStream(text)),
                                    lambda lexer: UVLPythonParser(CommonTokenStream(lexer)))
    assert bool(expected[1] or expected[2]) or name not in BROKEN
    for _ in range(2):  # the second time from the caches
        assert _tree_and_errors(uvl_lexer(InputStream(text)), uvl_parser) == expected
