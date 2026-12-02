use (import "./_common.ks").*;
use (import "../scope.ks").*;

const expected_referenced_ty = (
    .expected_ty :: Option.t[Ty],
    .mutable :: Bool,
    .span :: Span,
) -> Option.t[Ty] => with_return (
    expected_ty |> Option.map(expected_ty => (
        let expected_wrong_ty = () => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message = () => (
                    locked_output.write_str("Expected ");
                    Ty.print(&expected_ty);
                    locked_output.write_str(", got ");
                    if mutable then (
                        locked_output.write_str("mutable");
                    ) else (
                        locked_output.write_str("immutable");
                    );
                    locked_output.write_str(" reference");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        let shape = &expected_ty
            |> Ty.ensure_inferred_or(() => return :None);
        match shape^ with (
            | :Ref {
                .mutable = expected_mutable,
                .referenced = referenced_ty,
            } => (
                if mutable != expected_mutable then (
                    expected_wrong_ty();
                );
                referenced_ty
            )
            | _ => expected_wrong_ty()
        )
    ))
);

const CompileTrait = [Self] newtype {
    .compile :: (
        &Ast.t,
        .mutable :: Bool,
        .referenced :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) -> Self,
};

impl AnyExpr as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .mutable :: Bool,
        .referenced :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let expected_referenced_ty = expected_referenced_ty(
            .expected_ty,
            .mutable,
            .span = ast^.span,
        );
        let place = compile[PlaceExpr](
            referenced,
            .expected_ty = expected_referenced_ty,
        );
        let ty = check_expected(
            Ty.new_inferred(:Ref {
                .mutable,
                .referenced = place^.ty,
            }),
            .expected_ty,
            .span = ast^.span,
        );
        {
            .shape = :Expr :Ref {
                .mutable,
                .place,
            },
            .ty,
        }
    ),
};

impl Expr as CompileTrait = {
    .compile = (...args) => any_expr_to_expr(
        (AnyExpr as CompileTrait).compile(...args),
        .span = args.0^.span,
    ),
};
impl PlaceExpr as CompileTrait = {
    .compile = (...args) => any_expr_to_place_expr(
        (AnyExpr as CompileTrait).compile(...args),
        .span = args.0^.span,
    ),
};
impl TyExpr as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .mutable :: Bool,
        .referenced :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let referenced = compile_ty_expr(referenced);
        Rc.new({
            .shape = :Ref { .mutable, .referenced },
            .span = ast^.span,
        })
    ),
};

impl Assignee as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .mutable :: Bool,
        .referenced :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Can't assign to a reference");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ),
};

impl Pattern as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .mutable :: Bool,
        .referenced :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let expected_referenced_ty = expected_referenced_ty(
            .expected_ty,
            .mutable,
            .span = ast^.span,
        );
        let referenced_pattern = compile[Pattern](
            referenced,
            .expected_ty = expected_referenced_ty,
        );
        let ty = check_expected(
            Ty.new_inferred(:Ref {
                .mutable,
                .referenced = referenced_pattern^.ty,
            }),
            .expected_ty,
            .span = ast^.span,
        );
        Rc.new({
            .shape = :Ref {
                .mutable,
                .referenced = referenced_pattern,
            },
            .ty,
            .span = ast^.span,
        })
    ),
};

const impl_for = (K :: Type, .mutable :: Bool) -> std.Ast => `(
    (
        ast :: &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> K => (
        let referenced = root
            |> AstHelpers.expect_single_child(:None);
        (K as CompileTrait).compile(
            ast,
            .mutable,
            .referenced,
            .expected_ty,
        )
    )
);

const @"impl" = (name :: &str, .mutable :: Bool) -> std.Ast => `(
    (:: CoreSyntax) {
        .name,
        .compile = {
            .any_expr = include_ast impl_for(AnyExpr, .mutable),
            .expr = include_ast impl_for(Expr, .mutable),
            .place_expr = include_ast impl_for(PlaceExpr, .mutable),
            .ty_expr = include_ast impl_for(TyExpr, .mutable),
            .pattern = include_ast impl_for(Pattern, .mutable),
            .assignee = include_ast impl_for(Assignee, .mutable),
        },
    }
);

{
    .immutable = include_ast @"impl"("ref", .mutable = false),
    .mutable = include_ast @"impl"("ref_mut", .mutable = true),
}
