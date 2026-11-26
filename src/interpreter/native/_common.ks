module:

use (import "../_common.ks").*;

const Native = (
    module:

    const t = newtype {
        .get :: (Ty, .span :: Span) -> Value,
    };

    const Map = OrdMap.t[RcStr, t];
);

const InitContext = @context type(&mut Native.Map);

const init_value = (
    name :: &str,
    value :: Value,
) => (
    (@current InitContext) |> OrdMap.add(RcStr.allocate(name), { .get = @move (...) => value });
);

const init_value_with = (
    name :: &str,
    value :: (Ty, .span :: Span) -> Value,
) => (
    (@current InitContext) |> OrdMap.add(RcStr.allocate(name), { .get = value });
);

const init_ty = (name :: &str, ty :: Ty) => (
    init_value(
        &format!("type \(name)") |> as_str,
        Rc.new({ .shape = :Type ty, .ty = Ty.TYPE }),
    );
);
