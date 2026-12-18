use (import "./_common.ks").*;
use (import "./type_check.ks").*;

const super = @current_scope;

module:

const Compiler = (
    module:

    use (import "./scope.ks").*;
    use (import "./core_syntax/_lib.ks").*;
    use (import "./custom_syntax.ks").*;

    const State = Rc.t[newtype {
        .core_syntax :: CoreSyntax.Map,
        .custom_syntax :: OrdMap.t[RcStr, CustomSyntax],
    }];

    const StateContext = @context State;
    const FnsContext = super.FnsContext;
    const InMut = super.InMut;
    const SyntaxRulesetContext = super.SyntaxRulesetContext;

    const init = () -> {
        .fns :: Fns,
        .state :: State,
        .scope :: Scope.t,
    } => {
        .fns = {
            .inject_assignee_bindings = Scope.inject_assignee_bindings,
            .compile = {
                .any_expr = compile[AnyExpr],
                .expr = compile[Expr],
                .place_expr = compile[PlaceExpr],
                .ty_expr = compile[TyExpr],
                .assignee = compile[Assignee],
                .pattern = compile[Pattern],
            },
            .impl_syntax,
            .scope_lookup = Scope.lookup,
        },
        .state = Rc.new({
            .core_syntax = CoreSyntax.init(),
            .custom_syntax = OrdMap.new(),
        }),
        .scope = Scope.new(
            .parent = :None,
            .recursive = false,
        ),
    };

    const or_default_type = (ty :: Option.t[Ty], default :: Ty) -> { Ty, &TyShape } => (
        let ty = ty |> Option.unwrap_or(default);
        let ty_shape = with_return (
            &ty |> Ty.ensure_inferred_or(() => (
                # TODO hmmm impl is supposed to be private
                type_check_impl(
                    .actual = &default,
                    .expected = &ty,
                );
                return &default
                    |> Ty.ensure_inferred_or(() => panic("impossible"))
            ))
        );
        { ty, ty_shape }
    );

    const Compilable = [Self] newtype {
        .set_span :: (&mut Self, Span) -> (),
        .unit :: (.span :: Span, .expected_ty :: Option.t[Ty]) -> Self,
        .number :: (&Token.NumberToken, .span :: Span, .expected_ty :: Option.t[Ty]) -> Self,
        .ident :: (&RcStr, .span :: Span, .expected_ty :: Option.t[Ty]) -> Self,
        .string :: (&Token.StringToken, .span :: Span, .expected_ty :: Option.t[Ty]) -> Self,
        .core_syntax :: (&CoreSyntax.t, &Ast.t, .root :: &Ast.Group, .expected_ty :: Option.t[Ty]) -> Self,
    };

    impl AnyExpr as Compilable = {
        .set_span = (...) => (),
        .unit = (.span, .expected_ty) => {
            .shape = :Expr :Unit,
            .ty = check_expected(Ty.UNIT, .expected_ty, .span),
        },
        .number = (&{ .raw }, .span, .expected_ty) => (
            let const_place = Lazy.new(@move () => (
                let raw = &raw;
                let default_ty = if raw |> RcStr.as_str |> String.contains(".") then (
                    Ty.FLOAT
                ) else (
                    Ty.INT
                );
                let { ty, ty_shape } = expected_ty |> or_default_type(default_ty);
                let value_shape :: ValueShape = match ty_shape^ with (
                    | :Int { .signed, .bits } => (
                        let value = parse(raw |> RcStr.as_str);
                        if IntTy.literal_range({ .signed, .bits }) is :Some range then (
                            if value < range.min or value > range.max then (
                                let diagnostic = {
                                    .severity = :Error,
                                    .source = :Compiler,
                                    .span,
                                    .message = () => (
                                        Ty.print(&ty);
                                        locked_output.write_str(" must be between ");
                                        locked_output.write_str(&to_string(range.min) |> as_str);
                                        locked_output.write_str(" and ");
                                        locked_output.write_str(&to_string(range.max) |> as_str);
                                    ),
                                    .related = ArrayList.new(),
                                };
                                Diagnostic.report_and_unwind(diagnostic)
                            );
                        );
                        :Int value
                    )
                    | :Float { .bits = _ } => (
                        :Float parse(raw |> RcStr.as_str)
                    )
                    | _ => (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Compiler,
                            .span,
                            .message = () => (
                                locked_output.write_str("Number literal can not be ");
                                Ty.print(&ty);
                            ),
                            .related = ArrayList.new(),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    )
                );
                Place.init(Value.new_inferred(value_shape, ty))
            ));
            {
                .shape = :Expr :Const const_place,
                .ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred),
            }
        ),
        .string = (string_token, .span, .expected_ty) => (
            let { ty, value_shape :: ValueShape } = (
                if &string_token^.open |> Token.raw == "'" then (
                    let { ty, ty_shape } = expected_ty |> or_default_type(Ty.CHAR);
                    let expected_single_char = () => (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Compiler,
                            .span,
                            .message = () => (
                                locked_output.write_str(''
                                    Char literal must contain single char'');
                            ),
                            .related = ArrayList.new(),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    );
                    let shape = match ty_shape^ with (
                        | :Char => (
                            let s = &string_token^.contents;
                            if s |> RcStr.length == 0 then (
                                expected_single_char()
                            );
                            let c = s |> RcStr.at(0);
                            if s |> RcStr.length != c |> Char.string_encoding_len then (
                                expected_single_char();
                            );
                            :Char c
                        )
                        | _ => (
                            let diagnostic = {
                                .severity = :Error,
                                .source = :Compiler,
                                .span,
                                .message = () => (
                                    locked_output.write_str("Char literal can not be ");
                                    Ty.print(&ty);
                                ),
                                .related = ArrayList.new(),
                            };
                            Diagnostic.report_and_unwind(diagnostic)
                        )
                    );
                    { ty, shape }
                ) else (
                    let { ty, ty_shape } = expected_ty |> or_default_type(Ty.STRING);
                    let shape = match ty_shape^ with (
                        | :String => :String string_token^.contents
                        | _ => (
                            let diagnostic = {
                                .severity = :Error,
                                .source = :Compiler,
                                .span,
                                .message = () => (
                                    locked_output.write_str("String literal can not be ");
                                    Ty.print(&ty);
                                ),
                                .related = ArrayList.new(),
                            };
                            Diagnostic.report_and_unwind(diagnostic)
                        )
                    );
                    { ty, shape }
                )
            );
            let place = Place.init(Value.new_inferred(value_shape, ty));
            {
                .shape = :Expr :Const Lazy.new_forced(place),
                .ty,
            }
        ),
        .ident = (name, .span, .expected_ty) => with_return (
            let local = Scope.lookup(name, .span);
            let result = match local^.shape with (
                | :Binding binding => {
                    .shape = :Place :Binding binding,
                    .ty = binding^.ty,
                }
                | :Const place => {
                    .shape = :Place :Const Lazy.new_forced(place),
                    .ty = place^.ty,
                }
            );
            if expected_ty is :Some expected_ty then (
                type_check(
                    .actual = result.ty,
                    .expected = expected_ty,
                    .span,
                );
            );
            result
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.any_expr(...args)
        ),
    };

    impl Expr as Compilable = {
        .set_span = (self, span) => (
            self^^.span = span;
        ),
        .unit = (.span, .expected_ty) => any_expr_to_expr(
            (AnyExpr as Compilable).unit(.span, .expected_ty),
            .span,
        ),
        .number = (...args) => any_expr_to_expr(
            (AnyExpr as Compilable).number(...args),
            .span = args.span,
        ),
        .string = (...args) => any_expr_to_expr(
            (AnyExpr as Compilable).string(...args),
            .span = args.span,
        ),
        .ident = (...args) => any_expr_to_expr(
            (AnyExpr as Compilable).ident(...args),
            .span = args.span,
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.expr(...args)
        ),
    };

    impl PlaceExpr as Compilable = {
        .set_span = (self, span) => (
            self^^.span = span;
        ),
        .unit = (.span, .expected_ty) => any_expr_to_place_expr(
            (AnyExpr as Compilable).unit(.span, .expected_ty),
            .span,
        ),
        .number = (...args) => any_expr_to_place_expr(
            (AnyExpr as Compilable).number(...args),
            .span = args.span,
        ),
        .string = (...args) => any_expr_to_place_expr(
            (AnyExpr as Compilable).string(...args),
            .span = args.span,
        ),
        .ident = (...args) => any_expr_to_place_expr(
            (AnyExpr as Compilable).ident(...args),
            .span = args.span,
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.place_expr(...args)
        ),
    };

    impl TyExpr as Compilable = {
        .set_span = (self, span) => (
            self^^.span = span;
        ),
        .unit = (.span, .expected_ty) => (
            check_expected(Ty.TYPE, .expected_ty, .span);
            Rc.new({
                .shape = :Const Ty.UNIT,
                .span,
            })
        ),
        .number = (.span, ...) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message = () => (
                    locked_output.write_str("Expected a type, got number literal");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .string = (...args) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = args.span,
                .message = () => (
                    locked_output.write_str("Expected a type, got string literal");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .ident = (...args) => (
            let expr = (Expr as Compilable).ident(...args);
            let span = args.span;
            type_check(.actual = expr^.ty, .expected = Ty.TYPE, .span);
            Rc.new({ .shape = :Expr expr, .span })
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.ty_expr(...args)
        ),
    };

    impl Assignee as Compilable = {
        .set_span = (self, span) => (
            self^^.span = span;
        ),
        .unit = (.span, .expected_ty) => panic("TODO unit assignee"),
        .number = (..., .span) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message = () => (
                    locked_output.write_str("Can't assign to a number literal");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .string = (..., .span) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message = () => (
                    locked_output.write_str("Can't assign to a string literal");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ),
        .ident = (name, .span, .expected_ty) => (
            let local = Scope.lookup(name, .span);
            let result = match local^.shape with (
                | :Binding binding => (
                    if not binding^.mutable then (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Compiler,
                            .span,
                            .message = () => (
                                locked_output.write(&binding^.name);
                                locked_output.write_str(" is not mutable");
                            ),
                            .related = (
                                let mut list = ArrayList.new();
                                &mut list |> ArrayList.push_back({
                                    .message = () => (
                                        locked_output.write(name);
                                        locked_output.write_str(" is defined here");
                                    ),
                                    .span = local^.binding^.span,
                                });
                                list
                            ),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    );
                    Rc.new({
                        .shape = :Binding binding,
                        .ty = binding^.ty,
                        .span,
                    })
                )
                | :Const _ => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span,
                        .message = () => (
                            locked_output.write_str("Can't assign to ");
                            locked_output.write(name);
                            locked_output.write_str(" since it is a constant");
                        ),
                        .related = (
                            let mut list = ArrayList.new();
                            &mut list |> ArrayList.push_back({
                                .message = () => (
                                    locked_output.write(name);
                                    locked_output.write_str(" is defined here");
                                ),
                                .span = local^.binding^.span,
                            });
                            list
                        ),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            );
            if expected_ty is :Some expected_ty then (
                type_check(
                    .actual = result^.ty,
                    .expected = expected_ty,
                    .span,
                );
            );
            result
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.assignee(...args)
        ),
    };

    impl Pattern as Compilable = {
        .set_span = (self, span) => (
            self^^.span = span;
        ),
        .unit = (.span, .expected_ty) => panic("TODO unit pattern"),
        .number = (...) => panic("TODO number pattern"),
        .string = (...) => panic("TODO string pattern"),
        .ident = (name, .span, .expected_ty) => (
            let ty = match expected_ty with (
                | :Some ty => ty
                | :None => with_return (
                    return Ty.new_not_inferred();
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Compiler,
                        .span,
                        .message = () => (
                            locked_output.write_str("Failed to infer binding type");
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            );
            let binding :: Binding = Rc.new({
                .id = Id.gen(),
                .name = name^,
                .ty,
                .mutable = @current InMut,
                .span,
            });
            let result = Rc.new({
                .shape = :Binding binding,
                .ty,
                .span,
            });
            result
        ),
        .core_syntax = (core_syntax, ...args) => (
            core_syntax^.compile.pattern(...args)
        ),
    };

    const compile = [K] (ast :: &Ast.t, .expected_ty :: Option.t[Ty]) -> K => (
        let span = ast^.span;
        Diagnostic.add_context!(.span, () => (
            locked_output.write_str("while compiling this");
        ));
        # TODO better wrap these contexts
        let parent_panic_handler = @current std.PanicHandler;
        with std.PanicHandler = {
            .handle = @move (msg :: &str) => (
                Log.error_fn(() => (
                    locked_output.write_str("while compiling ");
                    Span.print(&span);
                ));
                parent_panic_handler.handle(msg)
            ),
        };
        let state = @current StateContext;
        match ast^.shape^ with (
            | :Empty => (K as Compilable).unit(.span, .expected_ty)
            | :Token ref token => match token^.shape^ with (
                | :Ident { .name = ref name, ... } => (K as Compilable).ident(name, .span, .expected_ty)
                | :Number ref number => (K as Compilable).number(number, .span, .expected_ty)
                | :String ref s => (K as Compilable).string(s, .span, .expected_ty)
            )
            | :Rule {
                .rule = ref rule,
                .root = ref root,
            } => match &rule^^.name |> RcStr.as_str |> String.strip_prefix(.prefix = "core:") with (
                | :Some core_syntax_name => match &state^.core_syntax |> OrdMap.get(&core_syntax_name) with (
                    | :None => (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Compiler,
                            .span,
                            .message = () => (
                                locked_output.write_str("Core syntax not found: ");
                                locked_output.write_str(&String.escape(core_syntax_name) |> as_str);
                            ),
                            .related = ArrayList.new(),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    )
                    | :Some core_syntax => (
                        (K as Compilable).core_syntax(core_syntax, ast, .root, .expected_ty)
                    )
                )
                | :None => match &state^.custom_syntax |> OrdMap.get(&rule^^.name) with (
                    | :Some custom_syntax => (
                        let mut compiled = compile[K](&CustomSyntax.expand(custom_syntax, root), .expected_ty);
                        (K as Compilable).set_span(&mut compiled, span);
                        compiled
                    )
                    | :None => (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Compiler,
                            .span,
                            .message = () => (
                                locked_output.write_str("no impl for syntax ");
                                locked_output.write_escaped(&rule^^.name);
                            ),
                            .related = ArrayList.new(),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    )
                )
            )
        )
    );

    const impl_syntax = (
        .rule :: &Rc.t[SyntaxRule.t],
        .pattern_root :: &Ast.Group,
        .bindings :: OrdMap.t[RcStr, Binding],
        .@"impl" :: Expr,
    ) => (
        let custom_syntax :: CustomSyntax = {
            .pattern_root = pattern_root^,
            .bindings,
            .@"impl",
        };
        &mut (@current StateContext)^.custom_syntax
            |> OrdMap.add(rule^^.name, custom_syntax);
    );
);
