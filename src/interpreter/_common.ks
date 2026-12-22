# TODO this is imported twice because
# macro needs to be compiled outside the module
# but it uses the dependencies
use (import "../util.ks").*;
use (import "../span.ks").*;
use (import "../output.ks").*;
use (import "../rc_str.ks").*;
use (import "../diagnostic.ks").*;
const hir = import "../hir/_lib.ks";
use hir.*;
use (import "../lazy.ks").*;
use std.rc.Rc;

const forward = (name :: std.Ast) -> std.Ast => `(
    const $name = (...args) => (
        (@current (@no_hygiene Interpreter).FnsContext).$name(...args)
    );
);

const impl_ty_into = (
    name :: &str,
    T :: std.Type,
    tag :: std.Ast,
) -> std.Ast => @cfg (
    | target.name == "interpreter" => `(
        (ty :: Ty, .span :: Span) -> T => (
            let ty_shape = &ty |> Ty.ensure_inferred_or(() => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str("Expected ");
                        locked_output.write_str(name);
                        locked_output.write_str(" but couldn't infer the type");
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            ));
            match ty_shape^ with (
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
                            Ty.print(&ty);
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            )
        )
    )
    | true => panic("comptime only pls")
);
const impl_value_as = (
    name :: &str,
    T :: std.Type,
    tag :: std.Ast,
) -> std.Ast => @cfg (
    | target.name == "interpreter" => `(
        (value :: &Value, .span :: Span) -> &T => (
            let value_shape = value |> Value.ensure_inferred_or(() => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str("Expected ");
                        locked_output.write_str(name);
                        locked_output.write_str(", but could not infer the value");
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            ));
            match value_shape^ with (
                | :$tag ref result => result
                | _ => (
                    let diagnostic = {
                        .severity = :Error,
                        .source = :Interpreter,
                        .span,
                        .message = () => (
                            locked_output.write_str("Expected ");
                            locked_output.write_str(name);
                            locked_output.write_str(", got ");
                            Ty.print(&value^^.ty);
                        ),
                        .related = ArrayList.new(),
                    };
                    Diagnostic.report_and_unwind(diagnostic)
                )
            )
        )
    )
    | true => panic("comptime only pls")
);

const impl_value_into = (
    name :: &str,
    T :: std.Type,
    tag :: std.Ast,
) -> std.Ast => `(
    (value :: Value, .span :: Span) -> T => (
        (include_ast impl_value_as(name, T, tag))(&value, .span)^
    )
);

module:

use (import "../util.ks").*;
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
use hir;

const super = @current_scope;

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
        .argv :: ArrayList.t[RcStr],
        .natives :: Native.Map,
        .impl_as_module :: OrdMap.t[Value, Lazy.t[Place]],
    }];
    const StateContext = @context State;

    const Fns = newtype {
        .apply_fn :: (&Fn, Args, .caller :: Span) -> Value,
        .apply :: (&Value, Args, .caller :: Span) -> Value,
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
        .pattern_match_and_inject_args :: (&ArgPatterns, Args) -> (),
        .get_field :: (&Place, Tuple.Member, .span :: Span) -> &Place,
    };
    const FnsContext = @context Fns;

    const CompilerFns = newtype {
        .Scope :: {
            .lookup :: (
                &Compiler.Scope.t,
                &RcStr,
                .span :: Span,
            ) -> &Compiler.Scope.Local,
        },
    };
    const CompilerFnsContext = @context CompilerFns;
);

forward!(apply_fn);
forward!(apply);
forward!(eval);
forward!(eval_place);
forward!(eval_ty);
forward!(assign);
forward!(read_place);
forward!(claim);
forward!(claim_move);
forward!(pattern_match_and_inject_bindings);
forward!(pattern_match_and_inject_args);
forward!(get_field);

const expect_ty = (
    module:

    const into_fn = include_ast impl_ty_into("fn", FnTy, `(Fn));
    const into_tuple = include_ast impl_ty_into("tuple", TupleTy, `(Tuple));
    const into_oneof = include_ast impl_ty_into("oneof", OneOfTy, `(OneOf));
    const into_array_list_element = include_ast impl_ty_into(
        "array list",
        Ty,
        `(ArrayList),
    );
);

const expect_value = (
    module:

    const into_int = include_ast impl_value_into("int", IntValue, `(Int));
    const into_float = include_ast impl_value_into("float", FloatValue, `(Float));
    const into_bool = include_ast impl_value_into("bool", Bool, `(Bool));
    const into_string = include_ast impl_value_into("string", RcStr, `(String));
    const into_char = include_ast impl_value_into("char", Char, `(Char));
    const into_type = include_ast impl_value_into("type", Ty, `(Type));
    const into_ast = include_ast impl_value_into("ast", Ast.t, `(Ast));
    const into_ref = include_ast impl_value_into("reference", Place, `(Ref));
    const into_variant = include_ast impl_value_into(
        "variant",
        VariantValue,
        `(Variant),
    );
    const as_variant = include_ast impl_value_as(
        "variant",
        VariantValue,
        `(Variant),
    );
    const as_array_list = include_ast impl_value_as(
        "array list",
        ArrayListValue,
        `(ArrayList),
    );
    const into_array_list = include_ast impl_value_into(
        "array list",
        ArrayListValue,
        `(ArrayList),
    );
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
    const into_fn = (value :: Value, .span :: Span) -> NativeFn => (
        let value_shape = &value |> Value.ensure_inferred_or(() => (
            let diagnostic = {
                .severity = :Error,
                .source = :Interpreter,
                .span,
                .message = () => (
                    locked_output.write_str("Expected fn, but could not infer value");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        ));
        match value_shape^ with (
            | :Fn f => (
                {
                    .name = :None,
                    .@"impl" = @move (args, .caller) => (
                        (@current Interpreter.FnsContext).apply_fn(&f, args, .caller)
                    ),
                }
            )
            | :NativeFn f => f
            | _ => (
                let diagnostic = {
                    .severity = :Error,
                    .source = :Interpreter,
                    .span,
                    .message = () => (
                        locked_output.write_str("Expected fn, got ");
                        Ty.print(&value^.ty);
                    ),
                    .related = ArrayList.new(),
                };
                Diagnostic.report_and_unwind(diagnostic)
            )
        )
    );
);
