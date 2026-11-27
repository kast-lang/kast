use (import "../_common.ks").*;

(.expr, &{
    .condition = ref condition,
    .then_case = ref then_case,
    .else_case = ref else_case,
}) => (
    let condition = eval(condition)
        |> expect_value.into_bool(.span = condition^^.span);
    if condition then (
        eval(then_case)
    ) else (
        eval(else_case)
    )
)
