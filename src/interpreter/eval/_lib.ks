use (import "./_common.ks").*;

module:

use (import "./expr/_lib.ks").*;
use (import "./place_expr/_lib.ks").*;
use (import "./ty_expr/_lib.ks").*;
use (import "./assign/_lib.ks").*;
use (import "./pattern_match/_lib.ks").*;

const read_place = (place :: &Place, .span :: Span) -> &Value => (
    let error = (s :: &str) => (
        let diagnostic = {
            .severity = :Error,
            .source = :Interpreter,
            .span,
            .message = () => (
                locked_output.write_str(s);
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    match place^^.state with (
        | :Uninitialized => error("Place is uninitialized")
        | :Occupied ref value => value
        | :MovedOut => error("Place was moved out of")
    )
);

const claim = (place :: Place, .span :: Span) -> Value => (
    # TODO
    read_place(&place, .span)^
);

const claim_move = (.from :: Place, .into :: &mut Place, .span :: Span) => (
    assign_place(into, claim(from, .span));
);

const assign_place = (place :: &mut Place, value :: Value) => (
    # TODO drop existing value
    place^^.state = :Occupied value;
);

const get_field = (
    place :: &Place,
    member :: Tuple.Member,
    .span :: Span,
) -> &Place => with_return (
    # without looking up associated module
    const get_field_impl = (
        place :: &Place,
        member :: Tuple.Member,
        .span :: Span,
    ) -> Option.t[type (&Place)] => (
        let value = read_place(place, .span);
        let value_shape = value |> Value.ensure_inferred_or(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str("Can't get field of uninferred value");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        match value_shape^ with (
            | :Tuple ref tuple => (
                match &tuple^.fields |> Tuple.get_opt(member) with (
                    | :Some field_place => :Some field_place
                    | :None => :None
                )
            )
            | :CompilerScope ref scope => with_return (
                let member_name = match member with (
                    | :Name ref name => name
                    | :Index _ => return :None
                );
                let compiler_fns = @current Interpreter.CompilerFnsContext;
                let local = compiler_fns.Scope.lookup(scope, member_name, .span);
                match local^.shape with (
                    | :Const ref place => :Some place
                    | :Binding _ => (
                        let diagnostic = {
                            .severity = :Error,
                            .source = :Interpreter,
                            .span,
                            .message = () => (
                                locked_output.write_str("Can't reference runtime binding like that (should work in future)");
                            ),
                            .related = ArrayList.new(),
                        };
                        Diagnostic.report_and_unwind(diagnostic)
                    )
                )
            )
            | _ => :None
        )
    );
    if get_field_impl(place, member, .span) is :Some result then (
        return result;
    );
    let value = read_place(place, .span);
    let as_module = &(@current Interpreter.StateContext)^.impl_as_module
        |> OrdMap.get(value);
    if as_module is :Some as_module then (
        let as_module = as_module |> Lazy.force(.span);
        if get_field_impl(as_module, member, .span) is :Some result then (
            return result;
        );
    );
    let diagnostic = {
        .severity = :Error,
        .source = :Interpreter,
        .span,
        .message = () => (
            locked_output.write_str("No field .");
            Tuple.Member.print(&member);
            locked_output.write_str(" in ");
            Value.print(value);
            if as_module is :Some as_module then (
                let as_module = as_module |> Lazy.force(.span);
                locked_output.write_str(", as module = ");
                Place.print(as_module);
            );
            @comment_out (
                let mut prev :: Option.t[Value] = :None;
                for { .key, .value = _ } in (@current Interpreter.StateContext)^.impl_as_module
                    |> OrdMap.into_iter do (
                    locked_output.write_str("\nexisting impl as module for ");
                    Value.print(&key);
                    if prev is :Some prev then (
                        locked_output.write_str(", prev = ");
                        Value.print(&prev);
                        locked_output.write_str(", compare with prev = ");
                        let ordering = match Value.compare(&key, &prev) with (
                            | :Less => "less"
                            | :Greater => "greater"
                            | :Equal => "equal"
                        );
                        locked_output.write_str(ordering);
                    );
                    locked_output.write_str(", compare with value = ");
                    let ordering = match Value.compare(&key, value) with (
                        | :Less => "less"
                        | :Greater => "greater"
                        | :Equal => "equal"
                    );
                    locked_output.write_str(ordering);
                    prev = :Some key;
                );
            );
        ),
        .related = ArrayList.new(),
    };
    Diagnostic.report_and_unwind(diagnostic)
);
