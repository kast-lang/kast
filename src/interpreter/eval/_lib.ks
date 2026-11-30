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
) -> &Place => (
    let value = read_place(place, .span);
    let field_doesnt_exist = () => (
        let diagnostic = {
            .severity = :Error,
            .source = :Internal,
            .span,
            .message = () => (
                locked_output.write_str("No field .");
                Tuple.Member.print(&member);
                locked_output.write_str(" in ");
                Value.print(value);
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    let value_shape = value |> Value.ensure_inferred_or(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Internal,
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
                | :Some field_place => field_place
                | :None => field_doesnt_exist()
            )
        )
        | _ => field_doesnt_exist()
    )
);
