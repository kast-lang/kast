use (import "./_common.ks").*;
use (import "../../backend/wasm/_lib.ks").*;

() => (
    init_fn("backend.compile", @move (fn_ty, .span) => (
        @move (args :: Args, .caller :: Span) -> Value => (
            let value = args^.tuple
                |> Tuple.unwrap_unnamed_1;
            with wasm.Context = wasm.ContextT.new();
            let reference = wasm.compile_value(value, .span = caller);
            wasm.add_to_engine();
            wasm.get_from_engine(&reference);
            -- TODO
            Value.UNIT
        )
    ));
)
