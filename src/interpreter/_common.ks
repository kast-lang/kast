# TODO this is imported twice because
# macro needs to be compiled outside the module
# but it uses the dependencies
use (import "../span.ks").*;
use (import "../output.ks").*;
use (import "../rc_str.ks").*;
use (import "../diagnostic.ks").*;
use (import "../hir/_lib.ks").*;
use (import "../lazy.ks").*;
use std.rc.Rc;

const forward = (name :: std.Ast) -> std.Ast => `(
    const $name = (...args) => (
        (@current (@no_hygiene Interpreter).FnsContext).$name(...args)
    );
);

const impl_value_into = (
    name :: &str,
    T :: std.Type,
    tag :: std.Ast,
) -> std.Ast => @cfg (
    | target.name == "interpreter" => `(
        (value :: Value, .span :: Span) -> T => match value^.shape with (
            | :$tag result => result
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str("Expected ");
                        locked_output.write_str(name);
                        locked_output.write_str(", got ");
                        Ty.print(&value^.ty);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        )
    )
    | true => panic("comptime only pls")
);

module:

use (import "../id.ks").*;
use (import "../span.ks").*;
use (import "../output.ks").*;
use (import "../diagnostic.ks").*;
use (import "../ast.ks").*;
use (import "../token.ks").*;
use (import "../tuple.ks").*;
use (import "../log.ks").*;
use (import "../hir/_lib.ks").*;
use (import "../rc_str.ks").*;
use (import "../lazy.ks").*;
use (import "../ffi.ks").*;
use std.collections.OrdMap;
use std.rc.Rc;

const expect_value = (
    module:

    const into_int = include_ast impl_value_into("int", IntValue, `(Int));
    const into_float = include_ast impl_value_into("float", FloatValue, `(Float));
    const into_bool = include_ast impl_value_into("Bool", Bool, `(Bool));
    const into_string = include_ast impl_value_into("String", RcStr, `(String));
    const into_type = include_ast impl_value_into("Type", Ty, `(Type));
    const into_ast = include_ast impl_value_into("Ast", Ast.t, `(Ast));
    const into_native_opaque = include_ast impl_value_into(
        "native opaque",
        NativeOpaqueValue,
        `(NativeOpaque),
    );
    const into_unwind_token = include_ast impl_value_into(
        "unwind token",
        UnwindTokenValue,
        `(UnwindToken),
    );
    const into_template = include_ast impl_value_into(
        "template",
        Template,
        `(Template),
    );

    const with_span = (
        module:

        const impl_with_span = (name :: std.Ast) -> std.Ast => @cfg (
            | target.name == "interpreter" => `(
                const $name = (args :: ValueWithSpan) => expect_value.$name(...args);
            )
            | true => panic("comptime only pls")
        );

        const into_int = (args :: ValueWithSpan) => expect_value.into_int(...args);
        const into_float = (args :: ValueWithSpan) => expect_value.into_float(...args);
        const into_bool = (args :: ValueWithSpan) => expect_value.into_bool(...args);
        const into_string = (args :: ValueWithSpan) => expect_value.into_string(...args);
        const into_type = (args :: ValueWithSpan) => expect_value.into_type(...args);
        const into_ast = (args :: ValueWithSpan) => expect_value.into_ast(...args);
        const into_native_opaque = (args :: ValueWithSpan) => expect_value.into_native_opaque(...args);
        const into_unwind_token = (args :: ValueWithSpan) => expect_value.into_unwind_token(...args);
        const into_template = (args :: ValueWithSpan) => expect_value.into_template(...args);

        # include_ast impl_with_span(into_int);
        # include_ast impl_with_span(into_string);
        # include_ast impl_with_span(into_type);
        # include_ast impl_with_span(into_ast);
    );
);

const Native = (
    module:

    const t = newtype {
        .get :: (Ty, .span :: Span) -> Value,
    };

    const Map = OrdMap.t[RcStr, t];
);

const Interpreter = (
    module:

    const State = Rc.t[newtype {
        .natives :: Native.Map,
    }];
    const StateContext = @context State;

    const Fns = newtype {
        .eval :: &Expr -> Value,
        .eval_place :: &PlaceExpr -> Place,
        .eval_ty :: &TyExpr -> Ty,
        .assign :: (&Assignee, Place) -> (),
        .read_place :: (&Place, .span :: Span) -> &Value,
        .claim :: (Place, .span :: Span) -> Value,
        .claim_move :: (
            .from :: Place,
            .into :: &mut Place,
            .span :: Span,
        ) -> (),
        .pattern_match_and_inject_bindings :: (&Pattern, Place) -> (),
        .get_field :: (&Place, &RcStr, .span :: Span) -> &Place,
    };
    const FnsContext = @context Fns;
);

forward!(eval);
forward!(eval_place);
forward!(eval_ty);
forward!(assign);
forward!(read_place);
forward!(claim);
forward!(claim_move);
forward!(pattern_match_and_inject_bindings);
forward!(get_field);
