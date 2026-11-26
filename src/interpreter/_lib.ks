use (import "./_common.ks").*;
use (import "./scope.ks").*;
use (import "./native/_lib.ks").*;
use (import "./quote.ks").*;

const super = @current_scope;

module:

const Interpreter = (
    module:

    const Scope = super.Scope;
    const expect_value = super.expect_value;

    const State = newtype {
        .natives :: Native.Map,
    };

    const StateContext = @context Rc.t[State];
    const Context = InterpreterContext;

    const init = () -> {
        .interpreter :: InterpreterContextT,
        .state :: State,
        .scope :: Scope.t,
    } => {
        .interpreter = {
            .eval,
        },
        .state = {
            .natives = Native.init(),
        },
        .scope = Scope.new(.parent = :None),
    };

    const read_place = (place :: &Place, .span :: Span) -> Value => (
        let error = (s :: &str) => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str(s);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        match place^^.state with (
            | :Uninitialized => error("Place is uninitialized")
            | :Occupied value => value # TODO ownership
            | :MovedOut => error("Place was moved out of")
        )
    );

    const claim = (place :: Place, .span :: Span) -> Value => (
        # TODO
        read_place(&place, .span)
    );

    const claim_move = (.from :: Place, .into :: &mut Place, .span :: Span) => (
        assign_place(into, claim(from, .span));
    );

    const assign_place = (place :: &mut Place, value :: Value) => (
        # TODO drop existing value
        place^^.state = :Occupied value;
    );

    const get_field = (
        place :: &Place,
        field :: &RcStr,
        .span :: Span,
    ) -> Place => (
        let value = read_place(place, .span);
        let field_doesnt_exist = () => (
            let diagnostic = {
                .severity = :Error,
                .source = :Internal,
                .span,
                .message = () => (
                    locked_output.write_str("No field ");
                    locked_output.write(field);
                    locked_output.write_str(" in ");
                    Value.print(&value);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        match value^.shape with (
            | :Tuple ref tuple => (
                match &tuple^.fields |> Tuple.get_named_opt(field) with (
                    | :Some &field_place => field_place
                    | :None => field_doesnt_exist()
                )
            )
            | _ => field_doesnt_exist()
        )
    );

    const eval_place = (expr :: &PlaceExpr) -> Place => (
        let span = expr^^.span;
        let result = match expr^^.shape with (
            | :Temp ref expr => (
                Place.init(eval(expr))
            )
            | :Binding ref binding => (
                Scope.get(binding, .span)
            )
            | :Scope ref expr => (
                with Scope.Context = Scope.new(
                    .parent = :Some (@current Scope.Context),
                );
                eval_place(expr)
            )
            | :Const place => place
            | :Field {
                .obj = ref obj,
                .field = ref field,
            } => (
                let obj = eval_place(obj);
                get_field(&obj, field, .span)
            )
        );
        result
    );

    const PatternMatchContext = @context newtype {
        .matched_binding :: (&Binding, Place) -> (),
    };

    const pattern_match = (pattern :: &Pattern, value :: Place) => (
        match pattern^^.shape with (
            | :Binding ref binding => (
                (@current PatternMatchContext).matched_binding(binding, value);
            )
        );
    );

    const pattern_match_and_inject_bindings = (pattern :: &Pattern, value :: Place) => (
        let span = pattern^^.span;
        with PatternMatchContext = {
            .matched_binding = (binding, value) => (
                let mut new_value = Place.uninitialized(.ty = value^.ty);
                claim_move(.from = value, .into = &mut new_value, .span);
                Scope.inject_binding(binding, new_value);
            )
        };
        pattern_match(pattern, value);
    );

    const assign = (assignee :: &Assignee, mut value :: Place) => (
        let span = assignee^^.span;
        match assignee^^.shape with (
            | :Binding ref binding => (
                let mut existing_place = Scope.get(binding, .span);
                claim_move(.from = value, .into = &mut existing_place, .span);
            )
            | :Let ref pattern => pattern_match_and_inject_bindings(pattern, value)
        );
    );

    const apply = (
        f :: Value,
        args :: ArrayList.t[ValueWithSpan],
        .caller :: Span,
    ) -> Value => (
        match f^.shape with (
            | :Fn ref f => (
                with Scope.Context = Scope.new(.parent = :Some (@current Scope.Context));
                let args_len = &args |> ArrayList.length;
                let expected_args_len = &f^.args |> ArrayList.length;
                if args_len != expected_args_len then (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Interpreter,
                        .span = caller,
                        .message = () => (
                            locked_output.write_str("Expected ");
                            locked_output.write_str(&to_string(expected_args_len) |> as_str);
                            locked_output.write_str(" args, got ");
                            locked_output.write_str(&to_string(args_len) |> as_str);
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                );
                for i in 0..args_len do (
                    let { arg, .span = arg_span } = (&args |> ArrayList.at(i))^;
                    let arg_pattern = &f^.args |> ArrayList.at(i);
                    pattern_match_and_inject_bindings(arg_pattern, Place.init(arg));
                );
                eval(Lazy.force(&f^.body))
            )
            | :NativeFn native => (
                native.@"impl"(args, .caller)
            )
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span = caller,
                    .message = () => (
                        locked_output.write_str("Expected a function, got ");
                        Value.print(&f);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        )
    );

    const unsafe_cast = (value :: Value, ty :: Ty, .span :: Span) -> Value => (
        match value^.shape with (
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        Value.print(&value);
                        locked_output.write_str(" can not be casted into ");
                        Ty.print(&ty);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        )
    );

    const eval = (expr :: &Expr) -> Value => (
        let span = expr^^.span;
        let result = match expr^^.shape with (
            | :Unit => Value.UNIT
            | :Read ref place_expr => (
                let place = eval_place(place_expr);
                read_place(&place, .span)
            )
            | :Const ref place => (
                read_place(place, .span)
            )
            | :Assign { .assignee = ref assignee, .value = ref value } => (
                let value = eval_place(value);
                assign(assignee, value);
                Value.UNIT
            )
            | :Type ref type_expr => Rc.new({
                .shape = :Type eval_type(type_expr),
                .ty = Ty.TYPE,
            })
            | :Native ref s => (
                Native.get(&(@current StateContext)^.natives, s, expr^^.ty, .span)
            )
            | :Stmt ref expr => (
                let ignored = eval(expr);
                Value.UNIT
            )
            | :Then ref list => (
                let mut result = Value.UNIT;
                for expr in list |> ArrayList.iter do (
                    result = eval(expr);
                );
                result
            )
            | :Fn { .args = ref args, .body = ref body } => Rc.new({
                .shape = :Fn {
                    # .captured = ...,
                    .args = args^,
                    .body = body^,
                },
                .ty = expr^^.ty,
            })
            | :Apply { .f = ref f_expr, .args = ref args_exprs } => (
                let f = eval(f_expr);
                let mut args = ArrayList.new();
                for arg in args_exprs |> ArrayList.iter do (
                    &mut args |> ArrayList.push_back({ eval(arg), .span = arg^^.span });
                );
                apply(f, args, .caller = span)
            )
            | :Scope ref body => (
                with Scope.Context = Scope.new(
                    .parent = :Some (@current Scope.Context),
                );
                eval(body)
            )
            | :Quote ref quote_expr => Rc.new({
                .shape = :Ast quote(quote_expr),
                .ty = Ty.AST,
            })
            | :Module ref module_expr => (
                with Scope.Context = Scope.new(
                    .parent = :Some (@current Scope.Context),
                );
                eval(&module_expr^.body);
                let mut fields = Tuple.new();
                for binding in &module_expr^.bindings |> ArrayList.iter do (
                    &mut fields |> Tuple.add_named(
                        binding^^.name,
                        Scope.get(binding, .span = binding^^.span),
                    );
                );
                Rc.new({
                    .shape = :Tuple {
                        .fields,
                    },
                    .ty = expr^^.ty,
                })
            )
            | :If {
                .condition = ref condition,
                .then_case = ref then_case,
                .else_case = ref else_case,
            } => (
                let condition = eval(condition)
                    |> expect_value.into_bool(.span = condition^^.span);
                if condition then (
                    eval(then_case)
                ) else (
                    eval(else_case)
                )
            )
            | :Loop ref body => (
                @loop (
                    eval(body);
                )
            )
            | :Unwindable {
                .token = ref token,
                .body = ref body,
            } => (
                unwindable raw_token (
                    with Scope.Context = Scope.new(
                        .parent = :Some (@current Scope.Context),
                    );
                    pattern_match_and_inject_bindings(
                        token,
                        Place.init(Rc.new({
                            .shape = :UnwindToken {
                                .id = Id.gen(),
                                .raw = raw_token,
                            },
                            .ty = token^^.ty,
                        })),
                    );
                    eval(body)
                )
            )
            | :Unwind {
                .token = ref token,
                .value = ref value,
            } => (
                let token = eval(token)
                    |> expect_value.into_unwind_token(.span = token^^.span);
                let value = eval(value);
                unwind (token.raw) value
            )
            | :UnsafeCast ref value => (
                let value = eval(value);
                unsafe_cast(value, expr^^.ty, .span)
            )
        );
        result
    );

    const eval_type = (expr :: &TyExpr) -> Ty => (
        let span = expr^^.span;
        let result = match expr^^.shape with (
            | :Const ty => ty
            | :Expr ref expr => (
                eval(expr) |> expect_value.into_type(.span)
            )
            | :Fn { .args = ref args_exprs, .result = ref result_expr } => (
                let mut args = ArrayList.new();
                for arg_expr in args_exprs |> ArrayList.iter do (
                    &mut args |> ArrayList.push_back(eval_type(arg_expr));
                );
                let result = eval_type(result_expr);
                Ty.new_inferred(:Fn Rc.new({ .args, .result }))
            )
        );
        result
    );
);
