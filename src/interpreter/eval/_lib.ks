use (import "./_common.ks").*;

module:

# TODO imports instead of includes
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
    field :: &RcStr,
    .span :: Span,
) -> &Place => (
    let value = read_place(place, .span);
    let field_doesnt_exist = () => (
        let diagnostic = {
            .severity = :Error,
            .source = :Internal,
            .span,
            .message = () => (
                locked_output.write_str("No field ");
                locked_output.write(field);
                locked_output.write_str(" in ");
                Value.print(value);
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    match value^^.shape with (
        | :Tuple ref tuple => (
            match &tuple^.fields |> Tuple.get_named_opt(field) with (
                | :Some field_place => field_place
                | :None => field_doesnt_exist()
            )
        )
        | _ => field_doesnt_exist()
    )
);
