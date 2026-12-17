module:

use (import "../id.ks").*;
use (import "../tuple.ks").*;
use (import "../token.ks").*;
use (import "../ast.ks").*;
use (import "../span.ks").*;
use (import "../log.ks").*;
use (import "../util.ks").*;
use (import "../rc_str.ks").*;
use (import "../source_path.ks").*;
use (import "../source.ks").*;
use (import "../lexer/_lib.ks").*;
use (import "../token_stream.ks").*;
use (import "../syntax_rule.ks").*;
use (import "../syntax_ruleset.ks").*;
use (import "../parser.ks").*;
use (import "../diagnostic.ks").*;
use (import "../output.ks").*;
const hir = import "../hir/_lib.ks";
use hir.*;
use (import "../interpreter/_lib.ks").*;
use (import "../mini/ast_helpers.ks").*;
use (import "../lazy.ks").*;
use (import "../inference_completion.ks").*;
use std.collections.OrdMap;
use std.rc.Rc;

const SyntaxRulesetContext = @context type (&SyntaxRuleset.t);

const AnyExprShape = newtype (
    | :Expr ExprShape
    | :Place PlaceExprShape
);

const AnyExpr = newtype {
    .shape :: AnyExprShape,
    .ty :: Ty,
};

const any_expr_to_place_expr = (expr :: AnyExpr, .span :: Span) -> PlaceExpr => (
    let ty = expr.ty;
    match expr.shape with (
        | :Place shape => Rc.new({ .shape, .ty, .span })
        | :Expr shape => Rc.new({ .shape = :Temp Rc.new({ .shape, .ty, .span }), .ty, .span })
    )
);

const any_expr_to_expr = (expr :: AnyExpr, .span :: Span) -> Expr => (
    let ty = expr.ty;
    match expr.shape with (
        | :Expr shape => Rc.new({ .shape, .ty, .span })
        | :Place shape => Rc.new({ .shape = :Read Rc.new({ .shape, .ty, .span }), .ty, .span })
    )
);

const any_expr_to_type_expr = (expr :: AnyExpr, .span :: Span) -> TyExpr => (
    Rc.new({
        .shape = :Expr any_expr_to_expr(expr, .span),
        .span,
    })
);

const type_expr_to_expr = (expr :: TyExpr) -> Expr => (
    Rc.new({
        .shape = :Type expr,
        .ty = Ty.TYPE,
        .span = expr^.span,
    })
);

const CompileSpecific = [K] type ((&Ast.t, .expected_ty :: Option.t[Ty]) -> K);

const Fns = newtype {
    .inject_assignee_bindings :: &Assignee -> (),
    .compile :: {
        .any_expr :: CompileSpecific[AnyExpr],
        .expr :: CompileSpecific[Expr],
        .place_expr :: CompileSpecific[PlaceExpr],
        .ty_expr :: CompileSpecific[TyExpr],
        .assignee :: CompileSpecific[Assignee],
        .pattern :: CompileSpecific[Pattern],
    },
    .impl_syntax :: (
        .rule :: &Rc.t[SyntaxRule.t],
        .pattern_root :: &Ast.Group,
        .bindings :: OrdMap.t[RcStr, Binding],
        .@"impl" :: Expr,
    ) -> (),
    .scope_lookup :: (&RcStr, .span :: Span) -> &Compiler.Scope.Local,
};

const FnsContext = @context Fns;

const InMut = @context Bool;

const CompileImpl = (
    module:

    const Compilable = [Self] CompileSpecific[Self];

    impl AnyExpr as Compilable = ((...args) => (
        (@current FnsContext).compile.any_expr(...args)
    ));
    impl Expr as Compilable = ((...args) => (
        (@current FnsContext).compile.expr(...args)
    ));
    impl PlaceExpr as Compilable = ((...args) => (
        (@current FnsContext).compile.place_expr(...args)
    ));
    impl TyExpr as Compilable = ((...args) => (
        (@current FnsContext).compile.ty_expr(...args)
    ));
    impl Assignee as Compilable = ((...args) => (
        (@current FnsContext).compile.assignee(...args)
    ));
    impl Pattern as Compilable = ((...args) => (
        (@current FnsContext).compile.pattern(...args)
    ));
);

const compile = [K] (ast :: &Ast.t, .expected_ty :: Option.t[Ty]) -> K => (
    (K as CompileImpl.Compilable)(ast, .expected_ty)
);

const compile_ty_expr = (ast :: &Ast.t) -> TyExpr => (
    compile[TyExpr](ast, .expected_ty = :Some Ty.TYPE)
);

const eval_ast = (ast :: &Ast.t, .expected_ty :: Option.t[Ty]) -> Value => (
    let expr = compile[Expr](ast, .expected_ty);
    Interpreter.eval(&expr)
);

const eval_ast_as_ty = (ast :: &Ast.t) -> Ty => (
    let expr = compile_ty_expr(ast);
    Interpreter.eval_ty(&expr)
);
