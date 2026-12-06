use (import "./_common.ks").*;
use (import "./scope.ks").*;
use (import "./native/_lib.ks").*;

const super = @current_scope;

module:

const Interpreter = (
    module:

    const Scope = super.Scope;
    const expect_value = super.expect_value;
    const expect_ty = super.expect_ty;

    use super.Interpreter.*;
    use (import "./eval/_lib.ks").*;

    const set_argv = (argv :: ArrayList.t[&str]) => (
        let mut rc_argv = ArrayList.new();
        for arg in argv |> ArrayList.into_iter do (
            &mut rc_argv |> ArrayList.push_back(RcStr.allocate(arg));
        );
        (@current StateContext)^.argv = rc_argv;
    );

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
            .argv = ArrayList.new(),
            .natives = Native.init(),
            .impl_as_module = OrdMap.new_with_compare(Value.compare),
        }),
        .scope = Scope.new(.parent = :None),
    };
);
