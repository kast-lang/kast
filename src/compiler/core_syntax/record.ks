use (import "./_common.ks").*;
use (import "../scope.ks").*;

const error = [T] (.span :: Span, message :: () -> ()) -> T => (
    let diagnostic = {
        .severity = :Error,
        .source = :Compiler,
        .span,
        .message,
        .related = ArrayList.new(),
    };
    Diagnostic.report_and_unwind(diagnostic)
);

const todo = (s :: &str, .span :: Span) -> Never => (
    error(.span, () => (
        locked_output.write_str("TODO record as ");
        locked_output.write_str(s);
    ))
);

const parse_body = [T] (
    body :: &Ast.t,
    .expected_ty :: Option.t[Ty],
) -> { Ty, Tuple.t[T] } => (
    let span = body^.span;
    # TODO kindof a hack
    let doing_ty_expr = @native "\(T) == \(TyExpr)";
    let expected_ty = expected_ty |> Option.unwrap_or_else(() => (
        error(.span, () => (
            locked_output.write_str("Could not infer type of tuple expr");
        ))
    ));
    let tuple_ty :: TupleTy = if doing_ty_expr then (
        Rc.new({ .fields = Tuple.new() })
    ) else match (
        &expected_ty |> Ty.ensure_inferred_or(
            () => error(.span, () => (
                locked_output.write_str("Could not infer type of tuple expr");
            ))
        )
    )^ with (
        | :Tuple ty => ty
        | _ => error(.span, () => (
            locked_output.write_str("Tuple can not be ");
            Ty.print(&expected_ty);
        ))
    );
    let mut fields = Tuple.new();
    let mut unnamed_idx = 0;
    for field_ast in iter_comma_separated_list(body) do (
        if field_ast^.shape^ is :Rule { .rule = ref rule, .root = ref root } then (
            if &rule^^.name |> RcStr.as_str == "core:field init" then (
                let label_ast = &root^.children
                    |> Tuple.get_named(&RcStr.allocate("label"))
                    |> Ast.unwrap_child_value;
                let label = label_ast
                    |> AstHelpers.expect_ident;
                let ty = &root^.children
                    |> Tuple.get_named_opt(&RcStr.allocate("type"))
                    |> Option.map(ast => ast
                        |> Ast.unwrap_child_group
                        |> AstHelpers.expect_single_child(:None));
                let value = &root^.children
                    |> Tuple.get_named_opt(&RcStr.allocate("value"))
                    |> Option.map(ast => ast
                        |> Ast.unwrap_child_group
                        |> AstHelpers.expect_single_child(:None));
                if doing_ty_expr then (
                    let syntax_error = () => (
                        error(.span = field_ast^.span, () => (
                            locked_output.write_str(
                                "Must use .field :: type syntax for type expressions"
                            );
                        ));
                    );
                    if value is :Some _ then (
                        syntax_error();
                    );
                    match ty with (
                        | :None => syntax_error()
                        | :Some ty => (
                            let ty = compile[T](ty, .expected_ty = :None);
                            &mut fields |> Tuple.add_named(
                                label,
                                ty,
                            );
                        )
                    );
                ) else (
                    let expected_ty = match (
                        &tuple_ty^.fields |> Tuple.get_named_opt(&label)
                    ) with (
                        | :None => error(.span = label_ast^.span, () => (
                            locked_output.write_str("No field ");
                            locked_output.write_escaped(&label);
                            locked_output.write_str(" in type ");
                            Ty.print(&expected_ty);
                        ))
                        | :Some &field_ty => field_ty
                    );
                    let ty = ty |> Option.map(ty => eval_ast_as_type(ty));
                    if ty is :Some ty then (
                        type_check(
                            .actual = ty,
                            .expected = expected_ty,
                            .span = field_ast^.span,
                        );
                    );
                    let value = match value with (
                        | :Some value => value
                        | :None => label_ast
                    );
                    let value = compile[T](value, .expected_ty = ty);
                    &mut fields |> Tuple.add_named(
                        label,
                        value,
                    );
                );
            ) else (
                let expected_ty = if doing_ty_expr then (
                    :None
                ) else match (
                    &tuple_ty^.fields |> Tuple.get_unnamed_opt(unnamed_idx)
                ) with (
                    | :None => error(.span = field_ast^.span, () => (
                        locked_output.write_str("Too many unnamed fields, expected ");
                        locked_output.write_str(&to_string(
                            &tuple_ty^.fields.unnamed |> ArrayList.length
                        ) |> as_str);
                        locked_output.write_str(" in type ");
                        Ty.print(&expected_ty);
                    ))
                    | :Some &field_ty => :Some field_ty
                );
                let value = compile[T](field_ast, .expected_ty);
                &mut fields |> Tuple.add_unnamed(value);
                unnamed_idx += 1;
            )
        );
    );
    if not doing_ty_expr then (
        let actual_unnamed_fields = &fields.unnamed |> ArrayList.length;
        let expected_unnamed_fields = &tuple_ty^.fields.unnamed |> ArrayList.length;
        if actual_unnamed_fields != expected_unnamed_fields then (
            error(.span, () => (
                locked_output.write_str("Expected ");
                locked_output.write_str(&to_string(expected_unnamed_fields) |> as_str);
                locked_output.write_str(" unnamed fields, got ");
                locked_output.write_str(&to_string(actual_unnamed_fields) |> as_str);
            ));
        );
        let mut not_initialized_fields = ArrayList.new();
        for name in &tuple_ty^.fields.name_order |> ArrayList.iter do (
            if &fields |> Tuple.get_named_opt(name) is :None then (
                &mut not_initialized_fields |> ArrayList.push_back(name);
            );
        );
        if &not_initialized_fields |> ArrayList.length != 0 then (
            error(.span, () => (
                locked_output.write_str("Fields ");
                for { i, &name } in (
                    &not_initialized_fields
                        |> ArrayList.iter
                        |> std.iter.enumerate
                ) do (
                    if i != 0 then (
                        locked_output.write_str(", ");
                    );
                    locked_output.write_str(".");
                    locked_output.write(name);
                );
                locked_output.write_str(" are not initialized");
            ));
        );
    );
    { expected_ty, fields }
);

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
        let { ty, fields } = parse_body[Expr](body, .expected_ty);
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
        let { _, fields } = parse_body[TyExpr](body, .expected_ty = :Some Ty.TYPE);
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
        let { ty, fields } = parse_body[Assignee](body, .expected_ty);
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
        let { ty, fields } = parse_body[Pattern](body, .expected_ty);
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
