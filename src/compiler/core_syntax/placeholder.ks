use (import "./_common.ks").*;
use (import "../scope.ks").*;

const CompileTrait = [Self] newtype {
    .compile :: (
        &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) -> Self,
};

impl AnyExpr as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred);
        let value = Value.new_not_inferred(ty);
        {
            .shape = :Place :Const Lazy.new_forced(Place.init(value)),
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
        .expected_ty :: Option.t[Ty],
    ) => (
        Rc.new({
            .shape = :Const Ty.new_not_inferred(),
            .span = ast^.span,
        })
    ),
};

impl Assignee as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        Rc.new({
            .shape = :Placeholder,
            .span = ast^.span,
            .ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred),
        })
    ),
};

impl Pattern as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        Rc.new({
            .shape = :Placeholder,
            .span = ast^.span,
            .ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred),
        })
    ),
};

const impl_for = (K :: Type) -> std.Ast => `(
    (
        ast :: &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> K => (
        (K as CompileTrait).compile(ast, .expected_ty)
    )
);

(:: CoreSyntax) {
    .name = "placeholder",
    .compile = {
        .any_expr = include_ast impl_for(AnyExpr),
        .expr = include_ast impl_for(Expr),
        .place_expr = include_ast impl_for(PlaceExpr),
        .ty_expr = include_ast impl_for(TyExpr),
        .pattern = include_ast impl_for(Pattern),
        .assignee = include_ast impl_for(Assignee),
    },
}
