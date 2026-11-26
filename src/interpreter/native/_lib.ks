use (import "./_common.ks").*;

const super = @current_scope;

module:

const Native = (
    module:

    use super.Native.*;

    const init = () -> Map => (
        let mut map = OrdMap.new();
        with InitContext = &mut map;
        init_ty("Int", Ty.INT);
        init_ty("Bool", Ty.BOOL);
        init_value("true", Value.TRUE);
        init_value("false", Value.FALSE);
        init_ty("String", Ty.STRING);
        init_ty("Type", Ty.TYPE);
        init_ty("Ast", Ty.AST);
        (import "./cmp.ks")();
        (import "./op.ks")();
        (import "./debug.ks")();
        (import "./ffi.ks")();
        (import "./io.ks")();
        (import "./random.ks")();
        (import "./string.ks")();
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
