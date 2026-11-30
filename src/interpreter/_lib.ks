use (import "./_common.ks").*;
use (import "./scope.ks").*;
use (import "./native/_lib.ks").*;

const super = @current_scope;

module:

const Interpreter = (
    module:

    const Scope = super.Scope;
    const expect_value = super.expect_value;

    use super.Interpreter.*;
    use (import "./eval/_lib.ks").*;

    const init = () -> {
        .fns :: Fns,
        .state :: State,
        .scope :: Scope.t,
    } => {
        .fns = {
            .apply_fn,
            .apply,
            .eval,
            .eval_place,
            .eval_ty,
            .read_place,
            .claim,
            .claim_move,
            .assign,
            .pattern_match_and_inject_bindings,
            .pattern_match_and_inject_args,
            .get_field,
        },
        .state = Rc.new({
            .natives = Native.init(),
        }),
        .scope = Scope.new(.parent = :None),
    };
);
