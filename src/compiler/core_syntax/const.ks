use (import "./_common.ks").*;

const compile_const = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { pattern, value_ast } = root
        |> AstHelpers.expect_two_children(:Some { "pattern", "value" });
    -- TODO maybe need a separate scope while compiling/evaluating value?
    let pattern = compile[Pattern](pattern, .expected_ty = :None);
    let value = compile[Expr](value_ast, .expected_ty = :Some pattern^.ty);
    let value = Interpreter.eval(&value);
    let value = Place.init(value);
    with Interpreter.PatternMatchContext = {
        .failed_to_match = () => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = pattern^.span,
                .message = () => (
                    locked_output.write_str("Failed to match const pattern against ");
                    Place.print(&value);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .matched_binding = (binding, value) => (
            Scope.inject_const(
                binding,
                Interpreter.claim(value, .span = binding^^.span),
            );
        ),
    };
    if not (@current Scope.Context)^.recursive then (
        @current Scope.Context = Scope.new(
            .parent = :Some (@current Scope.Context),
            .recursive = false,
        );
    );
    Interpreter.pattern_match(&pattern, value);
    let expr_shape = if (@current Scope.Context)^.recursive then (
        :Assign {
            .assignee = Rc.new({
                .shape = :Let pattern,
                .span = pattern^.span,
                .ty = pattern^.ty,
            }),
            .value = Rc.new({
                .shape = :Const Lazy.new_forced(value),
                .ty = pattern^.ty,
                .span = value_ast^.span,
            }),
        }
    ) else (
        :Unit
    );
    {
        .shape = :Expr expr_shape,
        .ty = check_expected(Ty.UNIT, .expected_ty, .span = ast^.span),
    }
);

include_ast impl_any_expr_syntax(
    "const",
    compile_const,
)
