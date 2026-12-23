"""A faster UVL parser: the one of uvlparser, with shortcuts for what ANTLR has already cached.

ANTLR's Python runtime spends most of the parsing time in small calls that look up things it
knows: which alternative follows from the next tokens (its DFA), whether the next token can
come at this point of the grammar, and the current token. The classes below look them up
directly, and hand over to ANTLR's own code whenever the answer is not there (a prediction not
seen before, a predicate, an error), so the parse trees and the errors are the same.
"""
from typing import Any, Optional

from antlr4 import CommonTokenStream
from antlr4.Lexer import Lexer
from antlr4.Token import Token
from antlr4.atn.ParserATNSimulator import ParserATNSimulator
from antlr4.error.ErrorStrategy import DefaultErrorStrategy
from uvl.UVLPythonParser import UVLPythonParser


class _FilledTokenStream(CommonTokenStream):
    """A token stream that reads every token at once, so the current one is just an index."""

    def __init__(self, lexer: Lexer) -> None:
        super().__init__(lexer)
        self.fill()

    def LT(self, k: int) -> Optional[Token]:
        if k == 1:
            return self.tokens[self.index]
        if k == -1 and self.index > 0:
            previous = self.tokens[self.index - 1]
            if previous.channel == self.channel:
                return previous
        return super().LT(k)

    def LA(self, k: int) -> int:
        return int(self.tokens[self.index].type if k == 1 else super().LA(k))


class _CachedPredictions(ParserATNSimulator):

    # Parameter names follow ParserATNSimulator (pylint: arguments-renamed otherwise).
    # pylint: disable=redefined-builtin
    def adaptivePredict(self, input: _FilledTokenStream, decision: int, outerContext: Any) -> int:
        prediction = self._cached_prediction(input, decision)
        if prediction is None:
            prediction = super().adaptivePredict(input, decision, outerContext)
        return int(prediction)

    def _cached_prediction(self, input: _FilledTokenStream, decision: int) -> Optional[int]:
        """The alternative that the DFA of the decision gives for the next tokens, if it has all
        the states on the way and the last one depends on nothing else."""
        dfa = self.decisionToDFA[decision]
        state = dfa.s0
        if state is not None and dfa.precedenceDfa:
            precedence = self.parser.getPrecedence()
            state = state.edges[precedence] if 0 <= precedence < len(state.edges) else None
        tokens = input.tokens
        position = input.index
        while state is not None and state is not self.ERROR and not state.requiresFullContext:
            if state.isAcceptState:
                return None if state.predicates is not None else state.prediction
            edge = tokens[position].type + 1  # the end of the file is token -1
            state = state.edges[edge] if state.edges and edge < len(state.edges) else None
            if edge:
                position += 1
                while tokens[position].channel != input.channel:
                    position += 1
        return None


class _CachedErrorStrategy(DefaultErrorStrategy):
    """The default strategy; `sync` first looks the next token up in a set."""

    _expected: dict[int, frozenset[int]] = {}  # parser state -> tokens that can come there

    def sync(self, recognizer: UVLPythonParser) -> None:
        if not self.errorRecoveryMode:
            state = recognizer.state
            expected = self._expected.get(state)
            if expected is None:
                atn = recognizer.atn
                expected = frozenset(atn.nextTokens(atn.states[state]))
                self._expected[state] = expected
            if recognizer.getTokenStream().LA(1) in expected:
                self.nextTokensContext = None
                return
        super().sync(recognizer)


def uvl_parser(lexer: Lexer) -> UVLPythonParser:
    """A UVL parser of the tokens of `lexer`, which are all read here."""
    parser = UVLPythonParser(_FilledTokenStream(lexer))
    # pylint: disable=protected-access
    default = parser._interp
    parser._interp = _CachedPredictions(
        parser, default.atn, default.decisionToDFA, default.sharedContextCache)
    parser._errHandler = _CachedErrorStrategy()
    return parser
