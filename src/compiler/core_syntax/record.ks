use (import "./_common.ks").*;
use (import "../scope.ks").*;

const CompileTrait = [Self] newtype {
    .compile :: (
        &Ast.t,
        .body :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) -> Self,
};

impl AnyExpr as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .body :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let { :Some { ty, _tuple_ty }, fields } = parse_tuple[Expr](
            body,
            .expected_ty,
            .auto_type = true,
            .get_ty = expr => expr^^.ty,
        );
        {
            .ty,
            .shape = :Expr :Tuple {
                .fields,
            },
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
        .body :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let { :None, fields } = parse_tuple[TyExpr](
            body,
            .expected_ty = :Some Ty.TYPE,
            .auto_type = true,
            .get_ty = _ => Ty.TYPE,
        );
        Rc.new({
            .shape = :Tuple {
                .fields,
            },
            .span = ast^.span,
        })
    ),
};

impl Assignee as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .body :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let { :Some { ty, _tuple_ty }, fields } = parse_tuple[Assignee](
            body,
            .expected_ty,
            .auto_type = true,
            .get_ty = assignee => assignee^^.ty,
        );
        Rc.new({
            .span = ast^.span,
            .ty,
            .shape = :Tuple {
                .fields,
            },
        })
    ),
};

impl Pattern as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .body :: &Ast.t,
        .expected_ty :: Option.t[Ty],
    ) => (
        let { :Some { ty, _tuple_ty }, fields } = parse_tuple[Pattern](
            body,
            .expected_ty,
            .auto_type = false,
            .get_ty = pattern => pattern^^.ty,
        );
        Rc.new({
            .span = ast^.span,
            .ty,
            .shape = :Tuple {
                .fields,
            },
        })
    ),
};

const impl_for = (K :: Type) -> std.Ast => `(
    (
        ast :: &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> K => (
        let body = root
            |> AstHelpers.expect_single_child(:None);
        (K as CompileTrait).compile(ast, .body, .expected_ty)
    )
);

(:: CoreSyntax) {
    .name = "record",
    .compile = {
        .any_expr = include_ast impl_for(AnyExpr),
        .expr = include_ast impl_for(Expr),
        .place_expr = include_ast impl_for(PlaceExpr),
        .ty_expr = include_ast impl_for(TyExpr),
        .pattern = include_ast impl_for(Pattern),
        .assignee = include_ast impl_for(Assignee),
    },
}
