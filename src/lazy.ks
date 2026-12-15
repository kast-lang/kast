use (import "./util.ks").*;
use (import "./span.ks").*;
use (import "./diagnostic.ks").*;
use (import "./output.ks").*;
use std.rc.Rc;

module:

const Lazy = (
    module:

    const t = [T] Rc.t[newtype (
        | :Deferred (() -> T)
        | :Calculating
        | :Calculated T
    )];

    const new = [T] (f :: () -> T) -> Lazy.t[T] => (
        let mut captured_context = @context;
        let f = @move () => (
            let &@context = &mut captured_context;
            f()
        );
        Rc.new(:Deferred f)
    );

    const new_forced = [T] (value :: T) -> Lazy.t[T] => (
        Rc.new(:Calculated value)
    );

    const force = [T] (lazy :: &Lazy.t[T], .span :: Span) -> &T => (
        let lazy :: &mut Lazy.t[T] = unsafe_cast(lazy);
        match lazy^^ with (
            | :Deferred f => (
                Diagnostic.add_context!(.span, () => (
                    locked_output.write_str("while forcing lazy");
                ));
                lazy^^ = :Calculating;
                lazy^^ = :Calculated f();
                let :Calculated ref value = lazy^^;
                value
            )
            | :Calculating => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Internal,
                    .span,
                    .message = () => (
                        locked_output.write_str("recursive lazy force");
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
            | :Calculated ref value => value
        )
    );
);
