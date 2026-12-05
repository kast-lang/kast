use (import "./_common.ks").*;
use (import "../scope.ks").*;

const CompileTrait = [Self] newtype {
    .compile :: (
        &Ast.t,
        .label :: RcStr,
        .data :: Option.t[type (&Ast.t)],
        .ty :: Ty,
        .oneof_ty :: OneOfTy,
    ) -> Self,
};

const compile_impl = [K] (
    ast :: &Ast.t,
    .label :: RcStr,
    .data :: Option.t[type (&Ast.t)],
    .ty :: Ty,
    .oneof_ty :: OneOfTy,
) -> { .label :: RcStr, .data :: Option.t[K] } => (
    let data_ty :: Option.t[type (&Ty)] = &oneof_ty^.variants
        |> OrdMap.get(&label)
        |> Option.unwrap_or_else(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str("There is not variant :");
                    locked_output.write(&label);
                    locked_output.write_str(" in type ");
                    Ty.print(&ty);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ))
        |> Option.as_ref;
    let data_mismatch = () => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Variant ");
                let K_name = if @native "\(K) == \(Pattern)" then (
                    "pattern"
                ) else (
                    "expr"
                );
                locked_output.write_str(K_name);
                locked_output.write_str(" has ");
                match data with (
                    | :None => locked_output.write_str("no data")
                    | :Some _ => locked_output.write_str("data")
                );
                locked_output.write_str(", but type ");
                Ty.print(&ty);
                locked_output.write_str(" defined variant :");
                locked_output.write(&label);
                locked_output.write_str(" having ");
                match data_ty with (
                    | :None => locked_output.write_str("no data")
                    | :Some data_ty => (
                        locked_output.write_str("data of type ");
                        Ty.print(data_ty);
                    )
                );
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    let data = match data with (
        | :None => (
            if data_ty is :Some _ then (
                data_mismatch();
            );
            :None
        )
        | :Some data => (
            let data_ty = data_ty
                |> Option.unwrap_or_else(data_mismatch);
            :Some compile[K](data, .expected_ty = :Some data_ty^)
        )
    );
    { .label, .data }
);

impl AnyExpr as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .label :: RcStr,
        .data :: Option.t[type (&Ast.t)],
        .ty :: Ty,
        .oneof_ty :: OneOfTy,
    ) => (
        let { .label, .data } = compile_impl[Expr](ast, .label, .data, .ty, .oneof_ty);
        {
            .ty,
            .shape = :Expr :Variant {
                .label,
                .data,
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
    .compile = (ast :: &Ast.t, ...) => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Can't use variant as type expr");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ),
};

impl Assignee as CompileTrait = {
    .compile = (ast, ...args) => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = ast^.span,
            .message = () => (
                locked_output.write_str("Can't use variant as assignee");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ),
};

impl Pattern as CompileTrait = {
    .compile = (
        ast :: &Ast.t,
        .label :: RcStr,
        .data :: Option.t[type (&Ast.t)],
        .ty :: Ty,
        .oneof_ty :: OneOfTy,
    ) => (
        let { .label, .data } = compile_impl[Pattern](
            ast, .label, .data, .ty, .oneof_ty
        );
        Rc.new({
            .span = ast^.span,
            .ty,
            .shape = :Variant {
                .label,
                .data,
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
        let label = &root^.children
            |> Tuple.get_named(&RcStr.allocate("label"))
            |> Ast.unwrap_child_value
            |> AstHelpers.expect_ident;
        let data = &root^.children
            |> Tuple.get_named_opt(&RcStr.allocate("data"))
            |> Option.map(Ast.unwrap_child_value);
        let ty = expected_ty |> Option.unwrap_or_else(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str("Failed to infer the type");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        let oneof_ty = ty |> Interpreter.expect_ty.into_oneof(.span = ast^.span);
        (K as CompileTrait).compile(ast, .label, .data, .ty, .oneof_ty)
    )
);

const compile = {
    .any_expr = include_ast impl_for(AnyExpr),
    .expr = include_ast impl_for(Expr),
    .place_expr = include_ast impl_for(PlaceExpr),
    .ty_expr = include_ast impl_for(TyExpr),
    .pattern = include_ast impl_for(Pattern),
    .assignee = include_ast impl_for(Assignee),
};

{
    .with_data = (:: CoreSyntax) {
        .name = "variant",
        .compile = compile,
    },
    .without_data = (:: CoreSyntax) {
        .name = "variant_without_data",
        .compile,
    },
}
