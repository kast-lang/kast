use (import "./_common.ks").*;

const compile_assign = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => (
    let { assignee, value } = root
        |> AstHelpers.expect_two_children(:Some { "assignee", "value" });
    let assignee = compile[Assignee](assignee, .expected_ty = :None);
    let value = compile[PlaceExpr](value, .expected_ty = :Some assignee^.ty);
    if (@current Scope.Context)^.recursive then (
        (@current FnsContext).inject_assignee_bindings(&assignee);
    ) else (
        -- create new scope, but only if there are new bindings
        let new_scope = (
            with Scope.Context = Scope.new(
                .parent = :Some (@current Scope.Context),
                .recursive = false,
            );
            (@current FnsContext).inject_assignee_bindings(&assignee);
            @current Scope.Context
        );
        if &new_scope^.locals |> OrdMap.length != 0 then (
            @current Scope.Context = new_scope;
        );
    );
    {
        .shape = :Expr :Assign {
            .assignee,
            .value,
        },
        .ty = check_expected(Ty.UNIT, .expected_ty, .span = ast^.span),
    }
);

include_ast impl_any_expr_syntax(
    "assign",
    compile_assign,
)
