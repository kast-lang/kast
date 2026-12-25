use (import "../_common.ks").*;
use (import "../pattern_match/_lib.ks").*;

module:

use (import "./apply.ks").*;

const eval = (expr :: &Expr) -> Value => (
    let span = expr^^.span;
    let result = match expr^^.shape with (
        | :Unit => Value.UNIT
        | :Read ref place_expr => (
            let place = eval_place(place_expr);
            read_place(&place, .span)^
        )
        | :Const ref place => (
            read_place(Lazy.force(place, .span), .span)^
        )
        | :Ref {
            .mutable,
            .place = ref place,
        } => (
            let place = eval_place(place);
            Value.new_inferred(
                :Ref place,
                expr^^.ty,
            )
        )
        | :Assign { .assignee = ref assignee, .value = ref value } => (
            let value = eval_place(value);
            assign(assignee, value);
            Value.UNIT
        )
        | :Type ref ty_expr => Value.new_inferred(
            :Type eval_ty(ty_expr),
            Ty.TYPE,
        )
        | :Native { .parts = ref parts } => (
            let name = with_return (
                if parts |> ArrayList.length == 1 then (
                    if parts^.[0] is :Raw ref s then (
                        return s;
                    );
                );
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str(
                            "interpreter native must be a pure string"
                        );
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            );
            Native.get(
                &(@current Interpreter.StateContext)^.natives,
                name,
                expr^^.ty,
                .span,
            )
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
        | :Fn { .args = ref args, .body = ref body } => Value.new_inferred(
            :Fn Rc.new({
                .captured = @current Scope.Context,
                .args = args^,
                .body = body^,
                .span,
            }),
            expr^^.ty,
        )
        | :Apply ref apply_expr => (
            eval_apply_expr(apply_expr, .expr)
        )
        | :Scope ref body => (
            (import "./scope.ks")(body, .expr)
        )
        | :Quote ref quote_expr => (
            (import "./quote.ks")(quote_expr, .expr)
        )
        | :Module ref module_expr => (
            (import "./module.ks")(module_expr, .expr)
        )
        | :If ref if_expr => (
            (import "./if.ks")(if_expr, .expr)
        )
        | :Loop ref body => (
            @loop (
                eval(body);
            )
        )
        | :Unwindable ref unwindable_expr => (
            (import "./unwindable.ks")(unwindable_expr, .expr)
        )
        | :Unwind ref unwind_expr => (
            (import "./unwind.ks")(unwind_expr, .expr)
        )
        | :UnsafeCast ref unsafe_cast_expr => (
            (import "./unsafe_cast.ks")(unsafe_cast_expr, .expr)
        )
        | :Tuple { .fields = ref fields } => (
            let mut tuple_value = {
                .fields = Tuple.new(),
            };
            for { member, field } in fields |> Tuple.iter do (
                &mut tuple_value.fields |> Tuple.add(
                    Tuple.Member.name(member),
                    Place.init(eval(field)),
                );
            );
            Value.new_inferred(
                :Tuple tuple_value,
                expr^^.ty,
            )
        )
        | :Variant { .label, .data = ref data } => (
            let data = data
                |> Option.as_ref
                |> Option.map(data => eval(data) |> Place.init);
            Value.new_inferred(
                :Variant { .label, .data },
                expr^^.ty,
            )
        )
        | :Match { .value = ref value, .cases = ref cases } => with_return (
            let value = eval_place(value);
            for case in cases |> ArrayList.iter do (
                with Scope.Context = Scope.new(
                    .parent = :Some (@current Scope.Context),
                );
                with PatternMatchContext = {
                    .failed_to_match = () => continue,
                    .matched_binding = match_binding,
                };
                pattern_match(&case^.pattern, value);
                return eval(&case^.body);
            );
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str(
                        "pattern match was not exhaustive, value = "
                    );
                    Place.print(&value);
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    );
    result
);
