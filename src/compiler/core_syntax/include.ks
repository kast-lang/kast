use (import "./_common.ks").*;
use (import "../scope.ks").*;

const impl_for = (K :: Type) -> std.Ast => `(
    (
        ast :: &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> K => (
        let path = root
            |> AstHelpers.expect_single_child(:Some "path")
            |> AstHelpers.expect_string_literal;
        let path = SourcePath.parse_and_resolve(
            &path |> RcStr.as_str,
            .base = &ast^.span.path,
        );
        let source = Source.read(&path);
        let mut lexer = Lexer.new(source);
        let mut token_stream = TokenStream.from_fn(() => Lexer.next(&mut lexer));
        let parsed = Parser.parse(
            .ruleset = @current SyntaxRulesetContext,
            .entire_source_span = Source.entire_span(&source),
            .path = source.path,
            .token_stream = &mut token_stream,
        );
        compile[K](&parsed.ast, .expected_ty)
    )
);

(:: CoreSyntax) {
    .name = "include",
    .compile = {
        .any_expr = include_ast impl_for(AnyExpr),
        .expr = include_ast impl_for(Expr),
        .place_expr = include_ast impl_for(PlaceExpr),
        .ty_expr = include_ast impl_for(TyExpr),
        .pattern = include_ast impl_for(Pattern),
        .assignee = include_ast impl_for(Assignee),
    },
}
