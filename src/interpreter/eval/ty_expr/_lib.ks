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
            let args = ArgTypes.new(args_exprs
                |> Tuple.map_ref(eval_ty));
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
        | :Ref { .mutable, .referenced = ref referenced } => (
            let referenced = eval_ty(referenced);
            Ty.new_inferred(:Ref { .mutable, .referenced })
        )
    );
    result
);
