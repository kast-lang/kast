use (import "./_common.ks").*;
const backend = import "./backend.ks";

const super = @current_scope;

module:

const Native = (
    module:

    use super.Native.*;

    const init = () -> Map => (
        let mut map = OrdMap.new();
        with InitContext = &mut map;
        init_ty("Int", Ty.INT);
        init_ty("UInt", Ty.UINT);
        init_ty("Int8", Ty.new_inferred(:Int { .signed = true, .bits = :Some 8 }));
        init_ty("Int16", Ty.new_inferred(:Int { .signed = true, .bits = :Some 16 }));
        init_ty("Int32", Ty.new_inferred(:Int { .signed = true, .bits = :Some 32 }));
        init_ty("Int64", Ty.new_inferred(:Int { .signed = true, .bits = :Some 64 }));
        init_ty("UInt8", Ty.new_inferred(:Int { .signed = false, .bits = :Some 8 }));
        init_ty("UInt16", Ty.new_inferred(:Int { .signed = false, .bits = :Some 16 }));
        init_ty("UInt32", Ty.new_inferred(:Int { .signed = false, .bits = :Some 32 }));
        init_ty("UInt64", Ty.new_inferred(:Int { .signed = false, .bits = :Some 64 }));
        init_ty("Float", Ty.FLOAT);
        init_ty("Float32", Ty.new_inferred(:Float { .bits = :Some 32 }));
        init_ty("Float64", Ty.new_inferred(:Float { .bits = :Some 64 }));
        init_ty("Bool", Ty.BOOL);
        init_value("true", Value.TRUE);
        init_value("false", Value.FALSE);
        init_ty("Char", Ty.CHAR);
        init_ty("String", Ty.STRING);
        init_ty("&str", Ty.STRING_SLICE);
        init_ty("Type", Ty.TYPE);
        init_ty("Ast", Ty.AST);
        init_generic_ty("ArrayList", T => Ty.new_inferred(:ArrayList T));
        (import "./cmp.ks")();
        (import "./op.ks")();
        (import "./debug.ks")();
        (import "./ffi.ks")();
        (import "./io.ks")();
        (import "./random.ks")();
        (import "./string.ks")();
        (import "./array_list.ks")();
        (import "./fs.ks")();
        (import "./sys.ks")();
        backend();
        map
    );

    const get = (map :: &Map, name :: &RcStr, ty :: Ty, .span :: Span) -> Value => (
        match map |> OrdMap.get(name) with (
            | :None => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str("There is no native called ");
                        locked_output.write_escaped(name);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
            | :Some native => native^.get(ty, .span)
        )
    );
);
