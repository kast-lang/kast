use (import "../_common.ks").*;

module:

const eval_ty = (expr :: &TyExpr) -> Ty => (
    let span = expr^^.span;
    let result = match expr^^.shape with (
        | :Const ty => ty
        | :Expr ref expr => (
            eval(expr) |> expect_value.into_type(.span)
        )
        | :Fn { .args = ref args_exprs, .result = ref result_expr } => (
            let mut args = ArrayList.new();
            for arg_expr in args_exprs |> ArrayList.iter do (
                &mut args |> ArrayList.push_back(eval_ty(arg_expr));
            );
            let result = eval_ty(result_expr);
            Ty.new_inferred(:Fn Rc.new({ .args, .result }))
        )
        | :Tuple { .fields = ref fields } => (
            let mut tuple_ty = {
                .fields = Tuple.new(),
            };
            for { member, field } in fields |> Tuple.iter do (
                &mut tuple_ty.fields |> Tuple.add(
                    Tuple.Member.name(member),
                    eval_ty(field),
                );
            );
            Ty.new_inferred(:Tuple Rc.new(tuple_ty))
        )
    );
    result
);
