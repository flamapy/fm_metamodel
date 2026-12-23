"""A faster UVL lexer: the one of uvlparser, with a simulator that caches more than ANTLR's.

ANTLR's Python lexer walks its cache of states (the DFA) with several calls per character, and
does not remember the dead ends, so it computes one again at the end of every token. The
simulator below walks a compact copy of the DFA that has them. Whatever that walk cannot decide
(errors, the end of the file, the first token) goes to ANTLR's own code from the start of the
token, so the tokens and the errors are the same.

It also works around a slowdown of uvlparser <= 2.5.0. The generated UVL lexer's NEWLINE rule
starts with the semantic predicate ``{self.atStartOfInput()}?``. ANTLR never caches the lexer's
DFA start state when a predicate is reachable from it, so every token recomputes the full ATN
closure (~6x slower parsing).

The predicate is ``line == 1 and column == 0``, so it can only hold on the very first token.
The simulator below bypasses the start-state cache on that token and caches it everywhere
else, where the predicate is false and the closure does not depend on the position. Lexing
results are identical, including the rejection of an indented first line.

Once uvlparser ships a lexer without the predicate, that part does nothing and can be removed.
"""
from typing import Any, Optional

from antlr4 import InputStream
from antlr4.PredictionContext import PredictionContextCache
from antlr4.atn.ATNConfigSet import OrderedATNConfigSet
from antlr4.atn.LexerATNSimulator import LexerATNSimulator
from antlr4.dfa.DFA import DFA
from uvl.UVLCustomLexer import UVLCustomLexer
from uvl.UVLPythonLexer import UVLPythonLexer

# A private DFA cache for the patched lexers. ANTLR shares UVLPythonLexer.decisionsToDFA across
# all lexer instances; filling its start state there would leak into unpatched UVL lexers,
# which would then use it on the first token and skip the predicate.
_DECISIONS_TO_DFA = [DFA(state, index)
                     for index, state in enumerate(UVLPythonLexer.atn.decisionToState)]


class _Node:
    """A state of the lexer's DFA and its known targets by character (None: a dead end)."""
    __slots__ = ('state', 'targets')

    def __init__(self, state: Any) -> None:
        self.state = state
        self.targets: dict[int, Optional['_Node']] = {}


_NODES: dict[int, _Node] = {}  # by id of the state, which its node keeps alive


def _node(state: Any) -> _Node:
    return _NODES.get(id(state)) or _NODES.setdefault(id(state), _Node(state))


class _CachingSimulator(LexerATNSimulator):

    # Parameter names follow LexerATNSimulator (pylint: arguments-renamed otherwise).
    # pylint: disable=redefined-builtin
    def match(self, input: InputStream, mode: int) -> int:
        if self.line == 1 and self.column == 0:
            # The only position where atStartOfInput() holds: neither read nor fill the cache.
            self.mode = mode
            mark = input.mark()
            try:
                self.startIndex = input.index
                self.prevAccept.reset()
                return int(self.execATN(input, self._start_state(input)))
            finally:
                input.release(mark)
        start_state = self.decisionToDFA[mode].s0
        accepted, stop = (None, 0) if start_state is None else self._walk(input, start_state)
        if accepted is None:
            return int(super().match(input, mode))
        start = self.startIndex = input.index
        self.mode = mode
        text = input.strdata[start:stop]
        lines = text.count('\n')
        column = len(text) - text.rindex('\n') - 1 if lines else self.column + len(text)
        self.accept(input, accepted.lexerActionExecutor, start, stop, self.line + lines, column)
        return int(accepted.prediction)

    def _walk(self, input: InputStream, start_state: Any) -> tuple[Any, int]:
        """The accepting state of the longest token at the current position, and where the token
        stops; (None, 0) when there is none or the walk reaches the end of the file."""
        node = _node(start_state)
        accepted, stop = None, 0
        data = input.data
        start = input.index
        for position in range(start, input.size):
            char = data[position]
            if char in node.targets:
                target = node.targets[char]
            else:
                self.startIndex = start
                input.seek(position)
                target = self._compute_target(input, node, char)
                input.seek(start)
            if target is None:
                return accepted, stop
            node = target
            if node.state.isAcceptState:
                accepted, stop = node.state, position + 1
        return None, 0

    def _compute_target(self, input: InputStream, node: _Node, char: int) -> Optional[_Node]:
        """computeTargetState, remembering the dead ends and the non-ASCII characters too."""
        reach = OrderedATNConfigSet()
        self.getReachableConfigSet(input, node.state.configs, reach, char)
        # A target that depends on a semantic predicate only holds at this position.
        cacheable = not reach.hasSemanticContext
        target = _node(self.addDFAEdge(node.state, char, cfgs=reach)) if len(reach) else None
        if cacheable:
            node.targets[char] = target
        return target

    def matchATN(self, input: InputStream) -> int:
        # Past the first token the predicate is false, so the start state is safe to cache.
        start = self._start_state(input)
        self.decisionToDFA[self.mode].s0 = start
        return int(self.execATN(input, start))

    def _start_state(self, input: InputStream) -> Any:
        closure = self.computeStartState(input, self.atn.modeToStartState[self.mode])
        closure.hasSemanticContext = False
        return self.addDFAState(closure)


def uvl_lexer(input_stream: InputStream) -> UVLCustomLexer:
    """A UVL lexer with the simulator above."""
    lexer = UVLCustomLexer(input_stream)
    lexer._interp = _CachingSimulator(  # pylint: disable=protected-access
        lexer, lexer.atn, _DECISIONS_TO_DFA, PredictionContextCache())
    return lexer
