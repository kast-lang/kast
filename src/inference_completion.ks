use (import "./hir/_lib.ks").*;
use (import "./tuple.ks").*;
use (import "./span.ks").*;
use (import "./id.ks").*;
use (import "./lazy.ks").*;
use (import "./rc_str.ks").*;
use std.collections.OrdMap;

module:

const InferenceCompletion = (
    module:

    const Context = @context newtype {
        .handle_not_inferred :: () -> Never,
    };

    const not_inferred = [T] () -> T => (
        (@current Context).handle_not_inferred() |> from_never
    );

    const complete_value = (value :: &Value) => (
        let shape = value |> Value.ensure_inferred_or(not_inferred[_]);
        match shape^ with (
            | :Unit => ()
            | :Bool _ => ()
            | :Int _ => ()
            | :Float _ => ()
            | :Char _ => ()
            | :String _ => ()
            | :Ref ref place => complete_place(place)
            | :Type ref ty => complete_ty(ty)
            | :Fn ref f => complete_fn(f)
            | :Tuple { .fields = ref fields } => (
                for { _member, field } in fields |> Tuple.iter do (
                    complete_place(field);
                );
            )
            | :Variant { .label = _, .data = ref data } => (
                if data^ is :Some ref data then (
                    complete_place(data);
                );
            )
            | :NativeFn _ => ()
            | :Ast _ => ()
            | :ArrayList ref list => (
                for place in list |> ArrayList.iter do (
                    complete_place(place);
                );
            )
            | :UnwindToken _ => ()
            | :NativeOpaque _ => ()
            | :Template ref t => complete_template(t)
        );
    );

    const complete_ty = (ty :: &Ty) => (
        let shape = ty |> Ty.ensure_inferred_or(not_inferred[_]);
        match shape^ with (
            | :Unit => ()
            | :Bool => ()
            | :Int _ => ()
            | :Float _ => ()
            | :Char => ()
            | :String => ()
            | :StringSlice => ()
            | :Type => ()
            | :Fn ref f => complete_fn_ty(f)
            | :Template ref t => complete_template_ty(t)
            | :Tuple ref ty => complete_tuple_ty(ty)
            | :OneOf ref ty => complete_oneof_ty(ty)
            | :UnwindToken ref ty => complete_ty(ty)
            | :Ref { .mutable = _, .referenced = ref referenced } => (
                complete_ty(referenced);
            )
            | :ArrayList ref ty => complete_ty(ty)
            | :Ast => ()
            | :Opaque _ => ()
        );
    );

    const complete_oneof_ty = (ty :: &OneOfTy) => (
        let { .variants = ref variants } = ty^^;
        for &{ .key = _, .value = ref variant_data_ty } in variants |> OrdMap.iter do (
            if variant_data_ty^ is :Some ref variant_data_ty then (
                complete_ty(variant_data_ty);
            );
        );
    );

    const complete_tuple_ty = (ty :: &TupleTy) => (
        let { .fields = ref fields } = ty^^;
        for { _member, field } in fields |> Tuple.iter do (
            complete_ty(field);
        );
    );

    const complete_fn = (f :: &Fn) => (
        let {
            .captured = _,
            .args = ref args,
            .body = ref body,
            .span,
        } = f^^;
        complete_arg_patterns(args);
        complete_expr(Lazy.force(body, .span));
    );

    const complete_template = (t :: &Template) => (
        let {
            .captured = _,
            .args = ref args,
            .body = _,
            .instantiations = _,
        } = t^^;
        complete_arg_patterns(args);
    );

    const complete_args = (args :: &Args) => (
        let { .tuple = ref tuple } = args^^;
        for { _member, value } in tuple |> Tuple.iter do (
            complete_value(value);
        );
    );

    const complete_arg_patterns = (args :: &ArgPatterns) => (
        let {
            .tuple = ref tuple,
            .ty = ref ty,
            .span = _,
        } = args^^;
        for { _member, pattern } in tuple |> Tuple.iter do (
            complete_pattern(pattern);
        );
        complete_arg_types(ty);
    );

    const complete_arg_types = (args :: &ArgTypes) => (
        let {
            .tuple = ref tuple,
            .combined_ty = ref combined_ty,
        } = args^^;
        complete_tuple_ty(tuple);
        complete_ty(combined_ty);
    );

    const complete_fn_ty = (ty :: &FnTy) => (
        let {
            .args = ref args,
            .result = ref result,
        } = ty^^;
        complete_arg_types(args);
        complete_ty(result);
    );

    const complete_template_ty = (ty :: &TemplateTy) => (
        let {
            .args = ref args,
        } = ty^^;
        complete_arg_types(args);
    );

    const complete_binding = (binding :: &Binding) => (
        let {
            .id = _,
            .name = _,
            .ty = ref ty,
            .mutable :: Bool = _,
            .span :: Span = _,
        } = binding^^;
        complete_ty(ty);
    );

    const complete_pattern = (pattern :: &Pattern) => (
        let {
            .shape = ref shape,
            .span = _,
            .ty = ref ty,
        } = pattern^^;
        complete_ty(ty);
        match shape^ with (
            | :Placeholder => ()
            | :Binding ref binding => complete_binding(binding)
            | :Ref {
                .mutable :: Bool = _,
                .referenced = ref referenced,
            } => complete_pattern(referenced)
            | :Tuple {
                .fields = ref fields
            } => (
                for { _member, field } in fields |> Tuple.iter do (
                    complete_pattern(field);
                );
            )
        );
    );

    const complete_expr = (expr :: &Expr) => (
        let {
            .shape = ref shape,
            .ty = ref ty,
            .span,
        } = expr^^;
        complete_ty(ty);
        match shape^ with (
            | :Unit => ()
            | :Read ref place => complete_place_expr(place)
            | :Type ref ty => complete_ty_expr(ty)
            | :Const ref place => complete_place(Lazy.force(place, .span))
            | :Ref {
                .mutable :: Bool = _,
                .place = ref place,
            } => complete_place_expr(place)
            | :Assign {
                .assignee = ref assignee,
                .value = ref value,
            } => (
                complete_assignee(assignee);
                complete_place_expr(value);
            )
            | :Native { .parts = ref parts } => (
                for part in parts |> ArrayList.iter do (
                    match part^ with (
                        | :Raw (_ :: RcStr) => ()
                        | :Interpolated ref expr => (
                            complete_expr(expr);
                        )
                    );
                );
            )
            | :Stmt ref expr => complete_expr(expr)
            | :Then ref list => (
                for expr in list |> ArrayList.iter do (
                    complete_expr(expr);
                );
            )
            | :Fn {
                .args = ref args,
                .body = ref body,
            } => (
                complete_arg_patterns(args);
                complete_expr(Lazy.force(body, .span));
            )
            | :Apply {
                .f = ref f,
                .args = ref args,
            } => (
                complete_place_expr(f);
                for { _member, arg } in args |> Tuple.iter do (
                    complete_expr(arg);
                );
            )
            | :Module {
                .body = ref body,
                .bindings = ref bindings,
            } => (
                complete_expr(body);
                for binding in bindings |> ArrayList.iter do (
                    complete_binding(binding);
                );
            )
            | :If {
                .condition = ref condition,
                .then_case = ref then_case,
                .else_case = ref else_case,
            } => (
                complete_expr(condition);
                complete_expr(then_case);
                complete_expr(else_case);
            )
            | :Scope ref expr => complete_expr(expr)
            | :Quote ref expr => complete_quote_expr(expr)
            | :Loop ref expr => complete_expr(expr)
            | :Unwindable {
                .token = ref token,
                .body = ref body,
            } => (
                complete_pattern(token);
                complete_expr(body);
            )
            | :Unwind {
                .token = ref token,
                .value = ref value,
            } => (
                complete_expr(token);
                complete_expr(value);
            )
            | :UnsafeCast ref expr => complete_expr(expr)
            | :Tuple {
                .fields = ref fields,
            } => (
                for { _member, field } in fields |> Tuple.iter do (
                    complete_expr(field);
                );
            )
        );
    );

    const complete_place_expr = (expr :: &PlaceExpr) => (
        let {
            .shape = ref shape,
            .ty = ref ty,
            .span,
        } = expr^^;
        complete_ty(ty);
        match shape^ with (
            | :Temp ref expr => complete_expr(expr)
            | :Binding ref binding => complete_binding(binding)
            | :Scope ref inner => complete_place_expr(inner)
            | :Deref ref expr => complete_expr(expr)
            | :Field {
                .obj = ref obj,
                .member :: Tuple.Member = _,
            } => complete_place_expr(obj)
            | :Const ref place => complete_place(Lazy.force(place, .span))
        );
    );

    const complete_assignee = (assignee :: &Assignee) => (
        let {
            .shape = ref shape,
            .ty = ref ty,
            .span = _,
        } = assignee^^;
        complete_ty(ty);
        match shape^ with (
            | :Placeholder => ()
            | :Binding ref binding => complete_binding(binding)
            | :Place ref expr => complete_place_expr(expr)
            | :Let ref pattern => complete_pattern(pattern)
            | :Tuple {
                .fields = ref fields
            } => (
                for { _member, field } in fields |> Tuple.iter do (
                    complete_assignee(field);
                );
            )
        );
    );
    const complete_ty_expr = (expr :: &TyExpr) => (
        let {
            .shape = ref shape,
            .span = _,
        } = expr^^;
        match shape^ with (
            | :Const ref ty => complete_ty(ty)
            | :Expr ref expr => complete_expr(expr)
            | :Fn {
                .args = ref args,
                .result = ref result,
            } => (
                for { _member, arg } in args |> Tuple.iter do (
                    complete_ty_expr(arg);
                );
                complete_ty_expr(result);
            )
            | :Tuple {
                .fields = ref fields,
            } => (
                for { _member, field } in fields |> Tuple.iter do (
                    complete_ty_expr(field);
                );
            )
            | :Ref {
                .mutable :: Bool = _,
                .referenced = ref referenced,
            } => (
                complete_ty_expr(referenced);
            )
        );
    );

    const complete_place = (place :: &Place) => (
        let {
            .id :: Id = _,
            .state = ref state,
            .ty = ref ty,
        } = place^^;
        complete_ty(ty);
        match state^ with (
            | :Uninitialized => ()
            | :Occupied ref value => complete_value(value)
            | :MovedOut => ()
        );
    );

    const complete_quote_expr_group = (group :: &QuoteExpr.Group) => (
        for part in &group^.parts |> ArrayList.iter do (
            match part^ with (
                | :Ignored _ => ()
                | :Keyword _ => ()
                | :Value ref value => complete_quote_expr(&value^^)
                | :Group ref group => complete_quote_expr_group(&group^^)
            );
        );
    );

    const complete_quote_expr = (expr :: &QuoteExpr.t) => (
        let {
            .shape = ref shape,
            .ignored_tokens_before = _,
            .span = _,
        } = expr^^;
        match shape^ with (
            | :Unquote ref expr => complete_expr(expr)
            | :Construct ref shape => match shape^ with (
                | :Empty => ()
                | :Token _ => ()
                | :InterpolatedString {
                    .parts = ref parts,
                    ...
                } => (
                    for part in parts |> ArrayList.iter do (
                        match part^ with (
                            | :Content _ => ()
                            | :Interpolated {
                                .ast = ref ast,
                                ...
                            } => (
                                complete_quote_expr(ast);
                            )
                        );
                    );
                )
                | :Rule {
                    .rule = _,
                    .root = ref root,
                } => (
                    complete_quote_expr_group(root);
                )
                | :Syntax {
                    .command = _,
                    .value_after = ref value_after,
                } => (
                    if value_after^ is :Some ref value_after then (
                        complete_quote_expr(value_after);
                    );
                )
                | :Error _ => ()
            )
        )
    );
);
