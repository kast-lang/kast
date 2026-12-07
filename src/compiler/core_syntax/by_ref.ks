use (import "./_common.ks").*;
use (import "../scope.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> Pattern => (
    let mutable = match (
        &root^.children
            |> Tuple.get_named_opt(&RcStr.allocate("mut"))
    ) with (
        | :Some _ => true
        | :None => false
    );
    let ident_ast = &root^.children
        |> Tuple.get_unnamed(0)
        |> Ast.unwrap_child_value;
    let ident = ident_ast |> AstHelpers.expect_ident;
    let ty = expected_ty |> Option.unwrap_or_else(Ty.new_not_inferred);
    let binding :: Binding = Rc.new({
        .id = Id.gen(),
        .name = ident,
        .ty = Ty.new_inferred(:Ref {
            .mutable,
            .referenced = ty,
        }),
        .mutable = false,
        .span = ident_ast^.span,
    });
    Rc.new({
        .shape = :ByRef {
            .binding,
            .mutable,
        },
        .span = ast^.span,
        .ty,
    })
);

include_ast impl_pattern_syntax("by_ref", compile_impl)
