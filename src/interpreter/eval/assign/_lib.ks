use (import "../_common.ks").*;

module:

const assign = (assignee :: &Assignee, value :: Place) => (
    let span = assignee^^.span;
    match assignee^^.shape with (
        | :Placeholder => ()
        | :Binding ref binding => (
            let mut existing_place = Scope.get(binding, .span);
            claim_move(.from = value, .into = &mut existing_place, .span);
        )
        | :Place ref place_expr => (
            claim_move(.from = value, .into = &mut eval_place(place_expr), .span);
        )
        | :Let ref pattern => pattern_match_and_inject_bindings(pattern, value)
    );
);
