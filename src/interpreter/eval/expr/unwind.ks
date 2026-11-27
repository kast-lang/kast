use (import "../_common.ks").*;

(.expr, &{
    .token = ref token,
    .value = ref value,
}) => (
    let token = eval(token)
        |> expect_value.into_unwind_token(.span = token^^.span);
    let value = eval(value);
    unwind (token.raw) value
)
