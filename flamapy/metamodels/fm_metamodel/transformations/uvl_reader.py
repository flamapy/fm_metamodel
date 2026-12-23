import os
import logging
import warnings
from collections import defaultdict
from typing import Any, Optional, Union

from antlr4 import FileStream
from antlr4.error.ErrorListener import ErrorListener
from uvl.UVLPythonParser import UVLPythonParser

from flamapy.core.exceptions import FlamaException, ParsingException
from flamapy.core.transformations import TextToModel
from flamapy.core.models.ast import AST, ASTOperation, Node, NodeType
from flamapy.metamodels.fm_metamodel.transformations._uvl_lexer import uvl_lexer
from flamapy.metamodels.fm_metamodel.transformations._uvl_parser import uvl_parser
from flamapy.metamodels.fm_metamodel.models import (
    Constraint,
    Feature,
    FeatureModel,
    Relation,
    Attribute,
    Cardinality,
    FeatureType,
    DeclaredNames,
    malformed_model_error,
)
from flamapy.metamodels.fm_metamodel.models.malformations import (
    at_lines,
    times,
    undeclared_problem,
)
from flamapy.metamodels.fm_metamodel.transformations.flat_fm import FlatFM


MAX_SHOWN_ERRORS = 5  # syntax errors included in the exception; all of them are logged


class CustomErrorListener(ErrorListener):
    def __init__(self) -> None:
        super().__init__()
        self.errors: list[str] = []

    def syntaxError(  # noqa: PLR0913, PLR0917
        self,
        recognizer: Any,
        offendingSymbol: Any,
        line: Any,
        column: Any,
        msg: Any,
        e: Any,
    ) -> None:
        error_msg = f"Syntax error at line {line}, column {column}: {msg}"
        self.errors.append(error_msg)


class UVLReader(TextToModel):
    @staticmethod
    def get_source_extension() -> str:
        return "uvl"

    def __init__(self, path: str, strict: Optional[bool] = None, *,
                 allow_malformed_model: bool = False,
                 _importing: tuple[str, ...] = ()) -> None:
        """Read the UVL model at `path`.

        A malformed model raises a MalformedModelError: one that repeats a feature, or an
        attribute in a feature, has a constraint on something that is not declared, or imports
        a model that is not there. With `allow_malformed_model=True` it is read anyway and the
        problems are listed in the `malformations` of the feature model. A syntax error always
        makes the reader fail.

        A character the UVL lexer cannot tokenize (e.g. the leading `_` of `_Root_`) is skipped
        with a warning. `strict=True`, which turns that warning into an error, is deprecated.
        """
        if strict is not None:
            warnings.warn(
                "UVLReader(strict=...) is deprecated: turn the warning about skipped "
                "characters into an error with the warnings module instead.",
                DeprecationWarning, stacklevel=2)
        self.strict: bool = bool(strict)
        self.allow_malformed_model = allow_malformed_model
        self.malformations: list[str] = []  # complete once the model is read
        self._problems: list[str] = []  # those of this file, not of its imports
        self._missing_imports: list[str] = []  # the prefixes of the names they would declare
        self._feature_lines: dict[str, list[int]] = defaultdict(list)
        self._constraint_lines: dict[int, int] = {}  # id of the constraint -> line
        # The files being read that led to this one through their imports.
        self._importing = (*_importing, os.path.abspath(path))
        self.path: str = os.sep.join(path.split(os.sep)[:-1])
        self.file: str = path.rsplit(os.sep, maxsplit=1)[-1]
        self.namespace: str = ""
        self.parse_tree: Any = None
        self.model: Optional[FeatureModel] = None
        self.imports: dict[str, FeatureModel] = {}  # namespace -> FeatureModel
        self.import_root: dict[str, str] = {}  # alias -> namespace
        self.constraints_attributes: dict[Feature, list[Constraint]] = {}
        self.constraint_counter: int = 0

    def set_parse_tree(self) -> None:
        absolute_path = os.path.abspath(os.path.join(self.path, self.file))
        input_stream = FileStream(absolute_path, encoding="utf-8")
        lexer = uvl_lexer(input_stream)

        # A character the lexer cannot tokenize is reported, not silently skipped: as a
        # warning by default (the model is read without it, as before) and as an error with
        # strict=True. Syntax errors of the parser always make the reader fail.
        lexer_listener = CustomErrorListener()
        lexer.removeErrorListeners()
        lexer.addErrorListener(lexer_listener)
        parser = uvl_parser(lexer)
        error_listener = CustomErrorListener()
        parser.removeErrorListeners()
        parser.addErrorListener(error_listener)

        self.parse_tree = parser.featureModel()

        if lexer_listener.errors and self.strict:
            error_listener.errors[:0] = lexer_listener.errors
        elif lexer_listener.errors:
            warnings.warn(
                f"{self.file}: the UVL lexer skipped characters it cannot read, so the model "
                f"is read without them ({'; '.join(lexer_listener.errors)}). "
                "Rename them to keep their names.",
                UserWarning, stacklevel=3)

        if error_listener.errors:
            for error in error_listener.errors:
                logging.error(error)
            shown = "; ".join(error_listener.errors[:MAX_SHOWN_ERRORS])
            more = len(error_listener.errors) - MAX_SHOWN_ERRORS
            raise ParsingException(
                f"{self.file} could not be read. {shown}"
                + (f"; and {more} more error(s)" if more > 0 else ""))

    def process_attributes(
        self, feature: Feature, attributes_node: UVLPythonParser.AttributeContext
    ) -> dict[Optional[Any], Optional[Any]]:
        attributes_list = attributes_node.attribute()
        attributes_dict = {}
        lines: dict[str, list[int]] = defaultdict(list)

        for attribute_context in attributes_list:
            # First, check which kind of attribute we're dealing with
            value_attribute = attribute_context.valueAttribute()
            constraint_attribute = attribute_context.constraintAttribute()

            key = None  # Ensure key is initialized
            value = None  # Ensure value is initialized

            if value_attribute:
                key = value_attribute.key().getText().replace('"', '')
                lines[key].append(value_attribute.start.line)
                if value_attribute.value():
                    value = self.process_value(feature, value_attribute.value())
                else:
                    value = None  # or some default value
                attributes_dict[key] = value

            elif constraint_attribute:
                self.process_constraints_attributes(feature, constraint_attribute)
            else:
                # Handle unexpected case
                cleaned_text = attribute_context.getText().replace('"', '')

                # Raise the ValueError with the cleaned text
                raise ParsingException(f"Unknown attribute type for: {cleaned_text}")
        self._problems += [
            f"attribute '{key}' of feature '{feature.name}' is declared "
            f"{times(len(where))}{at_lines(where)}"
            for key, where in lines.items() if len(where) > 1]
        return attributes_dict

    def process_value(self, feature: Feature, value_context: UVLPythonParser.ValueContext) -> Any:
        value = None
        if value_context.BOOLEAN():
            value = value_context.BOOLEAN().getText() == "true"
        elif value_context.FLOAT():
            value = float(value_context.FLOAT().getText())
        elif value_context.INTEGER():
            value = int(value_context.INTEGER().getText())
        elif value_context.STRING():
            value = value_context.STRING().getText()[1:-1]  # Removing quotes
        elif value_context.attributes():
            value = self.process_attributes(feature, value_context.attributes())
        elif value_context.vector():
            value = [self.process_value(feature, val) for val in value_context.vector().value()]
        return value

    def process_constraints_attributes(self,
                                       feature: Feature,
                                       cac: UVLPythonParser.ConstraintAttributeContext) -> None:
        """Process a constraint attribute."""
        if isinstance(cac, UVLPythonParser.SingleConstraintAttributeContext):
            node = self.process_constraints(cac.constraint())
            ctc = Constraint(name=f'Constraint {self.constraint_counter}',
                             ast=AST(node))
            self._constraint_lines[id(ctc)] = cac.start.line
            self.constraints_attributes[feature].append(ctc)
            self.constraint_counter += 1
        elif isinstance(cac, UVLPythonParser.ListConstraintAttributeContext):
            for constraint_attribute in cac.constraintList().constraint():
                node = self.process_constraints(constraint_attribute)
                ctc = Constraint(name=f'Constraint {self.constraint_counter}',
                                 ast=AST(node))
                self._constraint_lines[id(ctc)] = constraint_attribute.start.line
                self.constraints_attributes[feature].append(ctc)
                self.constraint_counter += 1
        else:
            raise ParsingException(
                f"Constraint attribute of type {type(cac)} not handled."
            )

    def _check_feature_cardinality(
        self, feature: Feature, feature_node: UVLPythonParser.FeatureContext
    ) -> None:
        # See if there is a feature cardinality and attributes (TODO)
        if feature_node.featureCardinality():
            cardinality_text = feature_node.featureCardinality().CARDINALITY().getText()
            min_val, max_val = self.parse_cardinality(cardinality_text)
            feature.feature_cardinality = Cardinality(card_min=min_val, card_max=max_val)

    def _check_feature_type(
        self, feature: Feature, feature_node: UVLPythonParser.FeatureContext
    ) -> None:
        if feature_node.featureType():
            typed_text = feature_node.featureType().getText()
            if typed_text == 'Boolean':
                feature_type = FeatureType.BOOLEAN
            elif typed_text == 'String':
                feature_type = FeatureType.STRING
            elif typed_text == 'Integer':
                feature_type = FeatureType.INTEGER
            elif typed_text == 'Real':
                feature_type = FeatureType.REAL
            else:
                raise FlamaException('Error: unknow feature type for '
                                     f'{typed_text} of feature "{feature.name}".')
            feature.feature_type = feature_type

    def _check_attributes(
        self, feature: Feature, feature_node: UVLPythonParser.FeatureContext
    ) -> None:
        self.constraints_attributes[feature] = []
        if feature_node.attributes():
            attributes = self.process_attributes(feature, feature_node.attributes())
            for key, value in attributes.items():
                if key == "abstract" and (value is None or value):
                    feature.is_abstract = True
                else:
                    # Handle attributes
                    if value is None:  # for boolean values the value may be not provided
                        default_value = True
                    elif isinstance(value, dict):  # it represents nested attributes
                        attributes_list = self._process_nested_attribute(feature, str(key), value)
                        for attr in attributes_list:
                            feature.add_attribute(attr)
                        default_value = None
                    else:
                        default_value = value
                    feature.add_attribute(Attribute(name=str(key), default_value=default_value))
        feature.constraints_attributes = self.constraints_attributes[feature]

    def _process_nested_attribute(self,
                                  parent: Feature,
                                  parent_attribute_name: str,
                                  nested_values: dict[Any, Any]) -> list[Attribute]:
        attributes = []
        for key, value in nested_values.items():
            if value is None:  # for boolean values the value may be not provided
                default_value = True
            elif isinstance(value, dict):
                attributes_list = self._process_nested_attribute(parent,
                                                                 f'{parent_attribute_name}.{key}',
                                                                 value)
                for attr in attributes_list:
                    attributes.append(attr)
                default_value = None  # also when the block is empty
            else:
                default_value = value
            attribute = Attribute(name=f'{parent_attribute_name}.{key}',
                                  default_value=default_value)
            attribute.parent = parent
            attributes.append(attribute)
        return attributes

    def _process_imported_feature(self, feature: Feature) -> None:
        feature_reference = feature.name.split('.')
        alias_namespace = '.'.join(feature_reference[:-1])
        feature_reference_name = feature_reference[-1]
        if alias_namespace in self.import_root:
            namespace = self.import_root[alias_namespace]
            imported_fm = self.imports.get(namespace)
            if imported_fm is None:
                raise FlamaException(f'Imported model {namespace} not found.')
            if feature_reference_name == imported_fm.root.name:
                feature.reference = imported_fm.root
            else:
                raise FlamaException(f'Feature {feature_reference_name} not found in '
                                     f'imported model {namespace}.')

    def process_relationship_type(self,  # noqa: C901 - flat dispatch over UVL group types
                                  feature: Feature,
                                  feature_node: UVLPythonParser.FeatureContext) -> None:
        for relationship in feature_node.group():
            childs = self.process_group(relationship.groupSpec())
            if isinstance(relationship, UVLPythonParser.AlternativeGroupContext):
                feature.add_relation(Relation(feature, childs, 1, 1))
            elif isinstance(relationship, UVLPythonParser.OptionalGroupContext):
                for child in childs:
                    feature.add_relation(Relation(feature, [child], 0, 1))
            elif isinstance(relationship, UVLPythonParser.OrGroupContext):
                feature.add_relation(Relation(feature, childs, 1, len(childs)))
            elif isinstance(relationship, UVLPythonParser.MandatoryGroupContext):
                for child in childs:
                    feature.add_relation(Relation(feature, [child], 1, 1))
            elif isinstance(relationship, UVLPythonParser.CardinalityGroupContext):
                # Access the CARDINALITY token text.
                cardinality_text = relationship.CARDINALITY().getText()
                min_value, max_value = self.parse_cardinality(cardinality_text)
                feature.add_relation(Relation(feature, childs, min_value, max_value))
                if max_value > len(childs):
                    logging.warning(
                        f'Cardinality error in feature "{feature.name}": '
                        'max value is greater than the number of childs'
                    )
                if min_value < 0:
                    logging.warning(
                        f'Cardinality error in feature "{feature.name}": '
                        'min value cannot be negative'
                    )

    def process_feature(
        self, feature: Feature, feature_node: UVLPythonParser.FeatureContext
    ) -> Feature:
        self._process_imported_feature(feature)
        self._feature_lines[feature.name].append(feature_node.start.line)

        self._check_feature_cardinality(feature, feature_node)
        self._check_feature_type(feature, feature_node)
        self._check_attributes(feature, feature_node)

        # Get the relationship type
        self.process_relationship_type(feature, feature_node)
        return feature

    def parse_cardinality(self, cardinality_text: str) -> tuple[int, int]:
        # Extract the minimum and maximum values.
        # This assumes a format like "[min..max]" or "[min]" or "[min..*]"
        min_value: Union[int,str] = ""
        max_value: Union[int,str] = ""
        # Remove brackets.
        cardinality_text = cardinality_text[1:-1]

        if ".." in cardinality_text:
            parts = cardinality_text.split("..")
            min_value = parts[0]
            max_value = parts[1]
        else:
            min_value = cardinality_text
            max_value = min_value  # Assuming max is the same as min if not specified.
        if max_value == "*":
            max_value = -1
        try:
            return int(min_value), int(max_value)
        except Exception as exc:
            raise exc

    def process_group(
        self, group_spec_node: UVLPythonParser.GroupSpecContext
    ) -> list[Feature]:
        list_features = []
        for feature_context in group_spec_node.feature():
            feature_name = feature_context.reference().getText().replace('"', '')
            feature = Feature(feature_name, [])
            self.process_feature(feature, feature_context)
            list_features.append(feature)
        return list_features

    def process_constraints(self, ctx: UVLPythonParser.ConstraintContext) -> Node:
        # Logical operators (binary)
        # Map for binary logical operators
        binary_ops = {
            UVLPythonParser.AndConstraintContext: ASTOperation.AND,
            UVLPythonParser.OrConstraintContext: ASTOperation.OR,
            UVLPythonParser.ImplicationConstraintContext: ASTOperation.IMPLIES,
            UVLPythonParser.EquivalenceConstraintContext: ASTOperation.EQUIVALENCE,
        }

        ctx_type = type(ctx)
        if ctx_type in (UVLPythonParser.AndConstraintContext,
                        UVLPythonParser.OrConstraintContext):
            return self._associative_ctc(ctx, binary_ops[ctx_type])
        if ctx_type in binary_ops:
            return self._binary_ctc(ctx, binary_ops[ctx_type])

        # Logical operators (unary) and parenthesis
        if isinstance(ctx, UVLPythonParser.NotConstraintContext):
            return Node(ASTOperation.NOT, self.process_constraints(ctx.constraint()))
        if isinstance(ctx, UVLPythonParser.ParenthesisConstraintContext):
            return self.process_constraints(ctx.constraint())

        # Leafs: Equations or simple referencesEcuaciones o Referencias simples
        if isinstance(ctx, UVLPythonParser.EquationConstraintContext):
            return self.process_equation(ctx.equation())
        if isinstance(ctx, UVLPythonParser.LiteralConstraintContext):
            return Node(ctx.reference().getText().replace('"', ''), node_type=NodeType.FEATURE)

        raise ParsingException(f"Unknown type of constraint: {type(ctx)}")

    def _binary_ctc(self, ctx: Any, op: ASTOperation) -> Node:
        """Helper for binary operators"""
        return Node(op, self.process_constraints(ctx.constraint(0)),
                        self.process_constraints(ctx.constraint(1)))

    def _associative_ctc(self, ctx: Any, op: ASTOperation) -> Node:
        """A chain `a | b | c | ...` (or `&`) as a balanced tree of binary `op` nodes.

        The parse tree of a chain of n operands is n levels deep, so walking it with one call
        per operand fails with a RecursionError for long formulas. The operands are collected
        with an explicit stack (a parenthesized operand stays one operand) and combined in
        pairs, so the AST is about log2(n) levels deep. Up to three operands this is the
        left-nested tree that the parse tree has.
        """
        chain_type = type(ctx)
        operands: list[Node] = []
        stack = [ctx]
        while stack:
            current = stack.pop()
            if isinstance(current, chain_type):
                stack.append(current.constraint(1))
                stack.append(current.constraint(0))
            else:
                operands.append(self.process_constraints(current))
        while len(operands) > 1:
            paired = [Node(op, operands[i], operands[i + 1])
                      for i in range(0, len(operands) - 1, 2)]
            if len(operands) % 2 == 1:
                paired.append(operands[-1])
            operands = paired
        return operands[0]

    def process_equation(self, ctx: UVLPythonParser.EquationContext) -> Node:
        # Operators map
        ops = {
            UVLPythonParser.EqualEquationContext: ASTOperation.EQUALS,
            UVLPythonParser.LowerEquationContext: ASTOperation.LOWER,
            UVLPythonParser.GreaterEquationContext: ASTOperation.GREATER,
            UVLPythonParser.LowerEqualsEquationContext: ASTOperation.LOWER_EQUALS,
            UVLPythonParser.GreaterEqualsEquationContext: ASTOperation.GREATER_EQUALS,
            UVLPythonParser.NotEqualsEquationContext: ASTOperation.NOT_EQUALS,
        }
        operator = ops.get(type(ctx))
        return Node(operator, self.process_expression(ctx.expression(0)),
                            self.process_expression(ctx.expression(1)))

    def process_expression(self, ctx: Any) -> Node:
        """Handle Additive, Multiplicative and Primary Expressions"""
        # Top-level expression rule (expression: additiveExpression)
        if isinstance(ctx, UVLPythonParser.ExpressionContext):
            return self.process_expression(ctx.additiveExpression())
        # Binary arithmetic operations (Add, Sub, Mul, Div)
        if isinstance(ctx, (UVLPythonParser.AddExpressionContext,
                            UVLPythonParser.SubExpressionContext,
                            UVLPythonParser.MulExpressionContext,
                            UVLPythonParser.DivExpressionContext)):
            return self._process_binary_expression(ctx)
        # Pass-through: additiveExpression -> multiplicativeExpression
        if isinstance(ctx, UVLPythonParser.MultiplicativeExprContext):
            return self.process_expression(ctx.multiplicativeExpression())
        # Pass-through: multiplicativeExpression -> primaryExpression
        if isinstance(ctx, UVLPythonParser.PrimaryExpressionExpressionContext):
            return self.process_expression(ctx.primaryExpression())
        return self._process_expression_leaves(ctx)

    def _process_binary_expression(self, ctx: Any) -> Node:
        """Handle binary arithmetic operations: Add, Sub, Mul, Div."""
        if isinstance(ctx, UVLPythonParser.AddExpressionContext):
            return Node(ASTOperation.ADD,
                        self.process_expression(ctx.additiveExpression()),
                        self.process_expression(ctx.multiplicativeExpression()))
        if isinstance(ctx, UVLPythonParser.SubExpressionContext):
            return Node(ASTOperation.SUB,
                        self.process_expression(ctx.additiveExpression()),
                        self.process_expression(ctx.multiplicativeExpression()))
        if isinstance(ctx, UVLPythonParser.MulExpressionContext):
            return Node(ASTOperation.MUL,
                        self.process_expression(ctx.multiplicativeExpression()),
                        self.process_expression(ctx.primaryExpression()))
        return Node(ASTOperation.DIV,
                    self.process_expression(ctx.multiplicativeExpression()),
                    self.process_expression(ctx.primaryExpression()))

    def _process_expression_leaves(self, ctx: Any) -> Node:  # noqa: PLR0911 - one return per UVL leaf type
        """Helper to process literal leaves and primary expressions."""
        if isinstance(ctx, UVLPythonParser.FloatLiteralExpressionContext):
            return Node(float(ctx.getText()), node_type=NodeType.LITERAL)
        if isinstance(ctx, UVLPythonParser.IntegerLiteralExpressionContext):
            return Node(int(ctx.getText()), node_type=NodeType.LITERAL)
        if isinstance(ctx, UVLPythonParser.StringLiteralExpressionContext):
            # The STRING token is the content between single quotes, which it cannot contain:
            # strip the delimiters only, so quote characters inside the content are kept.
            return Node(ctx.getText()[1:-1], node_type=NodeType.LITERAL)
        if isinstance(ctx, UVLPythonParser.LiteralExpressionContext):
            return Node(ctx.getText().replace('"', '').replace("'", ''), node_type=NodeType.FEATURE)
        if isinstance(ctx, UVLPythonParser.BracketExpressionContext):
            return self.process_expression(ctx.expression())
        if isinstance(ctx, UVLPythonParser.AggregateFunctionExpressionContext):
            return self.process_aggregate(ctx.aggregateFunction())

        # Default fallback: treat as feature reference
        return Node(ctx.getText().replace('"', '').replace("'", ''), node_type=NodeType.FEATURE)

    def process_aggregate(self, ctx: UVLPythonParser.AggregateFunctionContext) -> Node:
        # 1. SUM: aggregateFunction -> sumAggregateFunction
        if isinstance(ctx, UVLPythonParser.SumAggregateFunctionExpressionContext):
            sub_ctx = ctx.sumAggregateFunction()
            return self._build_aggregate_node(ASTOperation.SUM, sub_ctx.reference())

        # 2. AVG: aggregateFunction -> avgAggregateFunction
        if isinstance(ctx, UVLPythonParser.AvgAggregateFunctionExpressionContext):
            sub_ctx = ctx.avgAggregateFunction()
            return self._build_aggregate_node(ASTOperation.AVG, sub_ctx.reference())

        # 3. STRING: aggregateFunction -> stringAggregateFunction
        if isinstance(ctx, UVLPythonParser.StringAggregateFunctionExpressionContext):
            string_func = ctx.stringAggregateFunction()
            ref_node = Node(string_func.reference().getText().replace('"', ''),
                            node_type=NodeType.FEATURE)
            # Here we handle the tag # LengthAggregateFunction
            if isinstance(string_func, UVLPythonParser.LengthAggregateFunctionContext):
                return Node(ASTOperation.LEN, ref_node)

        # 4. NUMERIC: aggregateFunction -> numericAggregateFunction
        if isinstance(ctx, UVLPythonParser.NumericAggregateFunctionExpressionContext):
            num_func = ctx.numericAggregateFunction()
            ref_node = Node(num_func.reference().getText().replace('"', ''),
                            node_type=NodeType.FEATURE)
            # Handle tags # FloorAggregateFunction and # CeilAggregateFunction
            if isinstance(num_func, UVLPythonParser.FloorAggregateFunctionContext):
                return Node(ASTOperation.FLOOR, ref_node)
            if isinstance(num_func, UVLPythonParser.CeilAggregateFunctionContext):
                return Node(ASTOperation.CEIL, ref_node)

        raise ParsingException(f"Aggregate function not supported: {type(ctx)}")

    def _build_aggregate_node(self, operation: ASTOperation, references: list[Any]) -> Node:
        """Helper for Sum y Avg that can take 1 or 2 references"""
        nodes: list[Any] = [Node(r.getText().replace('"', ''), node_type=NodeType.FEATURE)
                            for r in references]
        return Node(operation, *nodes)

    def process_includes(
        self, includes_node: UVLPythonParser.IncludesContext
    ) -> list[str]:
        include_lines = includes_node.includeLine()

        # This will hold the processed includes
        includes_list = []

        for include_line in include_lines:
            language_level_node = include_line.languageLevel()
            includes_list.append(self.process_language_level(language_level_node))

        return includes_list

    def process_language_level(
        self, language_level_node: UVLPythonParser.LanguageLevelContext
    ) -> str:
        major_level = language_level_node.majorLevel().getText()

        # Check if there's a minor level or a wildcard
        if language_level_node.minorLevel():
            minor_level = language_level_node.minorLevel().getText()
            return f"{major_level}.{minor_level}"

        if (
            language_level_node.getChildCount() > 1
            and language_level_node.getChild(1).getText() == "*"
        ):
            return f"{major_level}.*"

        return major_level

    def process_namespace(
        self, namespace_node: UVLPythonParser.NamespaceContext
    ) -> str:
        return namespace_node.reference().getText()

    def process_imports(
        self, imports_node: UVLPythonParser.ImportsContext
    ) -> list[tuple[str, Optional[str]]]:
        import_lines = imports_node.importLine()

        # This will hold the processed imports
        imports_list = []

        for import_line in import_lines:
            namespace = import_line.ns.getText()

            # Check if there's an alias
            alias = import_line.alias.getText() if import_line.alias else None

            imports_list.append((namespace, alias))

        return imports_list

    def read_submodels(self, imports_list: list[tuple[str, Optional[str]]]) -> None:
        for import_model in imports_list:
            namespace, alias = import_model
            if namespace not in self.imports:
                # If the import is not already processed, we can process it
                relative_path = namespace.replace('.', '/')
                import_path = os.path.join(self.path, f'{relative_path}.uvl')
                if not os.path.exists(import_path):
                    self._problems.append(
                        f"the imported model '{namespace}' was not found")
                    self._missing_imports.append(f'{alias or namespace}.')
                    continue
                if os.path.abspath(import_path) in self._importing:
                    chain = [os.path.basename(file) for file in
                             (*self._importing, os.path.abspath(import_path))]
                    raise ParsingException(f"Circular import: {' -> '.join(chain)}")
                reader = UVLReader(import_path, _importing=self._importing,
                                   allow_malformed_model=self.allow_malformed_model)
                reader.strict = self.strict
                self.imports[namespace] = reader.transform()
                self.malformations += reader.malformations
            # The same model may be imported under several aliases: each one resolves to it.
            self.import_root[alias or namespace] = namespace

    def transform(self) -> FeatureModel:
        self.set_parse_tree()

        # Processing the namespace
        namespace_node = self.parse_tree.namespace()
        if namespace_node:
            namespace_value = self.process_namespace(namespace_node)
            logging.warning(
                "Namespaces are not meningful for Flama."
                "This model has the following namespaces: %s ",
                namespace_value,
            )

        # Processing the imports
        imports_node = self.parse_tree.imports()
        if imports_node:
            imports_list = self.process_imports(imports_node)
            self.read_submodels(imports_list)
            # logging.warning(
            #     "Imports are not yet supported in flama."
            #     "This model has the following imports: %s",
            #     imports_list,
            # )
        includes_node = self.parse_tree.includes()
        if includes_node:
            includes_list = self.process_includes(includes_node)
            logging.warning(
                "Includes are not yet supported in flama."
                "This model has the following imports: %s",
                includes_list,
            )

        # Find ParseTree node of root feature
        features_node = self.parse_tree.features()
        if features_node is None or features_node.feature() is None:
            raise FlamaException(
                "The UVL model has no 'features' section: a feature model needs a root feature."
            )
        root_feature_ast = features_node.feature()
        # Get the root and process it
        feature_text = root_feature_ast.reference().getText().replace('"', '')
        feature = Feature(feature_text, [])
        root = self.process_feature(feature, root_feature_ast)

        feature_model = FeatureModel(root, [])
        feature_model.imports = self.imports
        feature_model.alias_namespace = self.import_root
        for ctcs in self.constraints_attributes.values():
            for ctc in ctcs:
                feature_model.ctcs.append(ctc)

        if self.parse_tree.constraints():  # Check if constraints exist
            contraint_counter = len(feature_model.ctcs)
            for constraint_line in self.parse_tree.constraints().constraintLine():
                node = self.process_constraints(constraint_line.constraint())
                ctc = Constraint(name="Constraint " + str(contraint_counter), ast=AST(node))
                self._constraint_lines[id(ctc)] = constraint_line.start.line
                feature_model.ctcs.append(ctc)
                contraint_counter = contraint_counter + 1
        self._check_well_formed(feature_model)
        self.model = feature_model
        return self.model

    def _check_well_formed(self, feature_model: FeatureModel) -> None:
        """Complete the list of malformations; raise unless they are allowed."""
        # An imported model may be referenced several times: FlatFM tells the instances apart.
        repeated = [f"feature '{name}' is declared {times(len(lines))}{at_lines(lines)}"
                    for name, lines in self._feature_lines.items()
                    if len(lines) > 1 and not self._is_imported(name)]
        undeclared = self._undeclared_names(feature_model)
        # With imports, say which file each problem is in.
        prefix = f'{self.file}: ' if len(self._importing) > 1 else ''
        self.malformations += [prefix + problem for problem in [
            *self._problems, *repeated, *(undeclared_problem(name, len(lines), sorted(set(lines)))
                         for name, lines in undeclared.items())]]
        feature_model.malformations = self.malformations
        if self.malformations and not self.allow_malformed_model:
            raise malformed_model_error(self.malformations)

    def _is_imported(self, name: str) -> bool:
        return name.rpartition('.')[0] in self.import_root

    def _undeclared_names(self, feature_model: FeatureModel) -> dict[str, list[int]]:
        """The names that constraints use and nothing declares, with the lines using them."""
        declared = DeclaredNames(feature_model)
        if feature_model.imports:
            try:
                declared = DeclaredNames(FlatFM(feature_model).transform())
            except FlamaException:
                return {}  # it says why when the model is flattened to be analysed
        undeclared: dict[str, list[int]] = defaultdict(list)
        for ctc in feature_model.ctcs:
            for name in declared.undeclared(ctc):
                if not name.startswith(tuple(self._missing_imports)):
                    undeclared[name].append(self._constraint_lines[id(ctc)])
        return undeclared
