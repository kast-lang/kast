module:

use (import "../_common.ks").*;
use (import "../scope.ks").*;
use (import "../type_check.ks").*;

const parse_tuple = [T] (
    body :: &Ast.t,
    .expected_ty :: Option.t[Ty],
    .auto_type :: Bool,
    .get_ty :: &T -> Ty,
) -> { Option.t[type { Ty, TupleTy }], Tuple.t[T] } => (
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

    let span = body^.span;
    # TODO kindof a hack
    let doing_ty_expr = @native "\(T) == \(TyExpr)";
    if expected_ty is :None then (
        if not auto_type then (
            error(.span, () => (
                locked_output.write_str("Could not infer type of tuple expr");
            ))
        )
    );
    let tuple_ty :: Option.t[type (&TupleTy)] = if doing_ty_expr then (
        :None
    ) else (
        &expected_ty
            |> Option.as_ref
            |> Option.map(expected_ty => (
                let ty_shape = expected_ty |> Ty.ensure_inferred_or(
                    () => error(.span, () => (
                        locked_output.write_str("Could not infer type of tuple expr");
                    ))
                );
                match ty_shape^ with (
                    | :Tuple ref ty => ty
                    | _ => error(.span, () => (
                        locked_output.write_str("Tuple can not be ");
                        Ty.print(expected_ty);
                    ))
                )
            ))
    );
    let mut fields = Tuple.new();
    let mut unnamed_idx = 0;
    for field_ast in ast_iter_comma(body) do (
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
                    let expected_ty = tuple_ty |> Option.map(tuple_ty => match (
                        &tuple_ty^^.fields |> Tuple.get_named_opt(&label)
                    ) with (
                        | :None => error(.span = label_ast^.span, () => (
                            locked_output.write_str("No field ");
                            locked_output.write_escaped(&label);
                            locked_output.write_str(" in type ");
                            Ty.print(&(expected_ty |> Option.unwrap));
                        ))
                        | :Some &field_ty => field_ty
                    ));
                    let mut ty = ty |> Option.map(ty => eval_ast_as_ty(ty));
                    if ty is :Some ty then (
                        if expected_ty is :Some expected_ty then (
                            type_check(
                                .actual = ty,
                                .expected = expected_ty,
                                .span = field_ast^.span,
                            );
                        );
                    ) else (
                        ty = expected_ty;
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
                continue;
            );
        );
        let expected_ty = if doing_ty_expr then (
            :None
        ) else (
            tuple_ty |> Option.map(tuple_ty => match (
                &tuple_ty^^.fields |> Tuple.get_unnamed_opt(unnamed_idx)
            ) with (
                | :None => error(.span = field_ast^.span, () => (
                    locked_output.write_str("Too many unnamed fields, expected ");
                    locked_output.write_str(&to_string(
                        &tuple_ty^^.fields.unnamed |> ArrayList.length
                    ) |> as_str);
                    locked_output.write_str(" in type ");
                    Ty.print(&(expected_ty |> Option.unwrap));
                ))
                | :Some &field_ty => field_ty
            ))
        );
        let value = compile[T](field_ast, .expected_ty);
        &mut fields |> Tuple.add_unnamed(value);
        unnamed_idx += 1;
    );
    if not doing_ty_expr then (
        if tuple_ty is :Some tuple_ty then (
            let actual_unnamed_fields = &fields.unnamed |> ArrayList.length;
            let expected_unnamed_fields = &tuple_ty^^.fields.unnamed |> ArrayList.length;
            if actual_unnamed_fields != expected_unnamed_fields then (
                error(.span, () => (
                    locked_output.write_str("Expected ");
                    locked_output.write_str(&to_string(expected_unnamed_fields) |> as_str);
                    locked_output.write_str(" unnamed fields, got ");
                    locked_output.write_str(&to_string(actual_unnamed_fields) |> as_str);
                ));
            );
            let mut not_initialized_fields = ArrayList.new();
            for name in &tuple_ty^^.fields.name_order |> ArrayList.iter do (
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
    );
    let tuple_ty :: Option.t[TupleTy] = if doing_ty_expr then (
        :None
    ) else :Some (
        let mut field_tys = Tuple.new();
        for { member, field } in &fields |> Tuple.iter do (
            &mut field_tys |> Tuple.add(
                Tuple.Member.name(member),
                get_ty(field),
            );
        );
        Rc.new({ .fields = field_tys })
    );
    let expected_ty = if doing_ty_expr then :None else expected_ty;
    let ty :: Option.t[Ty] = expected_ty |> Option.or_else(() => (
        if doing_ty_expr then (
            :None
        ) else (
            :Some Ty.new_inferred(:Tuple Option.unwrap(tuple_ty))
        )
    ));
    {
        ty |> Option.map(ty => { ty, Option.unwrap(tuple_ty) }),
        fields,
    }
);

const compile_arg_patterns = (
    ast :: &Ast.t,
    .expected_ty :: Option.t[type (&ArgTypes)],
) -> ArgPatterns => (
    let { :Some { ty, tuple_ty }, patterns } = parse_tuple[Pattern](
        ast,
        .expected_ty = expected_ty |> Option.map(args => args^^.combined_ty),
        .auto_type = true,
        .get_ty = pattern => pattern^^.ty,
    );
    let ty :: ArgTypes = Rc.new({
        .tuple = tuple_ty,
        .combined_ty = ty,
    });
    Rc.new({
        .tuple = patterns,
        .ty,
        .span = ast^.span,
    })
);

const ast_iter_comma = (
    ast :: &Ast.t,
) -> std.iter.Iterable[type (&Ast.t)] => (
    Ast.iter_list(
        ast,
        .binary_rule_name = "core:comma",
        .trailing_or_leading_rule_name = :Some "core:trailing comma",
    )
);

const ast_iter_union = (
    ast :: &Ast.t,
) -> std.iter.Iterable[type (&Ast.t)] => (
    Ast.iter_list(
        ast,
        .binary_rule_name = "core:union",
        .trailing_or_leading_rule_name = :Some "core:leading union",
    )
);

const CompileSpecific = [K] type (
    (&Ast.t, .root :: &Ast.Group, .expected_ty :: Option.t[Ty]) -> K
);

const CoreSyntax = newtype {
    .name :: &str,
    .compile :: {
        .any_expr :: CompileSpecific[AnyExpr],
        .expr :: CompileSpecific[Expr],
        .place_expr :: CompileSpecific[PlaceExpr],
        .ty_expr :: CompileSpecific[TyExpr],
        .assignee :: CompileSpecific[Assignee],
        .pattern :: CompileSpecific[Pattern],
    },
};

const impl_compile = (Trait :: std.Ast) -> std.Ast => `(
    {
        .any_expr = (AnyExpr as $Trait).compile,
        .expr = (Expr as $Trait).compile,
        .place_expr = (PlaceExpr as $Trait).compile,
        .ty_expr = (TyExpr as $Trait).compile,
        .assignee = (Assignee as $Trait).compile,
        .pattern = (Pattern as $Trait).compile,
    }
);

const impl_any_expr_syntax = (
    name :: &str,
    compile_fn :: (
        &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> AnyExpr,
) -> std.Ast => `(
    const CompileTrait = [Self] newtype {
        .compile :: (
            &Ast.t,
            .root :: &Ast.Group,
            .expected_ty :: Option.t[Ty],
        ) -> Self,
    };

    impl AnyExpr as CompileTrait = {
        .compile = compile_fn,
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
        .compile = (...args) => any_expr_to_type_expr(
            (AnyExpr as CompileTrait).compile(...args),
            .span = args.0^.span,
        ),
    };
    impl Pattern as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a pattern");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Assignee as CompileTrait = {
        .compile = (ast, ...args) => (
            let expr = (AnyExpr as CompileTrait).compile(ast, ...args);
            let shape = match expr.shape with (
                | :Place _ => :Place any_expr_to_place_expr(expr, .span = ast^.span)
                | :Expr _ => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span = ast^.span,
                        .message = () => (
                            locked_output.write_str(name);
                            locked_output.write_str(" can't be assigned to");
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            );
            Rc.new({
                .shape,
                .ty = expr.ty,
                .span = ast^.span,
            })
        ),
    };

    (:: CoreSyntax) {
        .name,
        .compile = impl_compile!(CompileTrait),
    }
);

const impl_pattern_syntax = (
    name :: &str,
    compile_fn :: (
        &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> Pattern,
) -> std.Ast => `(
    const CompileTrait = [Self] newtype {
        .compile :: (
            &Ast.t,
            .root :: &Ast.Group,
            .expected_ty :: Option.t[Ty],
        ) -> Self,
    };

    impl AnyExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Expr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl PlaceExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a place expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl TyExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a type expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Pattern as CompileTrait = {
        .compile = compile_fn,
    };
    impl Assignee as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an assignee");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };

    (:: CoreSyntax) {
        .name,
        .compile = impl_compile!(CompileTrait),
    }
);

const impl_assignee_syntax = (
    name :: &str,
    compile_fn :: (
        &Ast.t,
        .root :: &Ast.Group,
        .expected_ty :: Option.t[Ty],
    ) -> Assignee,
) -> std.Ast => `(
    const CompileTrait = [Self] newtype {
        .compile :: (
            &Ast.t,
            .root :: &Ast.Group,
            .expected_ty :: Option.t[Ty],
        ) -> Self,
    };

    impl AnyExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Expr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl PlaceExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a place expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl TyExpr as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a type expr");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Pattern as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a pattern");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Assignee as CompileTrait = {
        .compile = compile_fn,
    };

    (:: CoreSyntax) {
        .name,
        .compile = impl_compile!(CompileTrait),
    }
);

const impl_type_expr_syntax = (
    name :: &str,
    compile_fn :: (
        &Ast.t,
        .root :: &Ast.Group,
    ) -> TyExpr,
) -> std.Ast => `(
    const CompileTrait = [Self] newtype {
        .compile :: (
            &Ast.t,
            .root :: &Ast.Group,
        ) -> Self,
    };

    impl AnyExpr as CompileTrait = {
        .compile = (...args) => {
            .shape = :Expr :Type (TyExpr as CompileTrait).compile(...args),
            .ty = Ty.TYPE,
        },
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
        .compile = compile_fn,
    };
    impl Pattern as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be a pattern");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };
    impl Assignee as CompileTrait = {
        .compile = (ast, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = ast^.span,
                .message = () => (
                    locked_output.write_str(name);
                    locked_output.write_str(" can't be an assignee");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
    };

    const compile_impl = (K :: Type) -> std.Ast => `(
        (ast, .root, .expected_ty) => (
            if expected_ty is :Some expected_ty then (
                type_check(
                    .expected = expected_ty,
                    .actual = Ty.TYPE,
                    .span = ast^.span,
                );
            );
            (K as CompileTrait).compile(ast, .root)
        )
    );

    (:: CoreSyntax) {
        .name,
        .compile = {
            .any_expr = include_ast compile_impl(AnyExpr),
            .expr = include_ast compile_impl(Expr),
            .place_expr = include_ast compile_impl(PlaceExpr),
            .ty_expr = include_ast compile_impl(TyExpr),
            .assignee = include_ast compile_impl(Assignee),
            .pattern = include_ast compile_impl(Pattern),
        },
    }
);
