use (import "./_common.ks").*;

const compile_impl = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
) -> TyExpr => (
    let variants_ast = root
        |> AstHelpers.expect_single_child(:None);
    let mut variants = OrdMap.new();
    for variant_ast in variants_ast |> ast_iter_union do (
        let { label_ast, data_ty } :: { _, _ } = with_return (
            if variant_ast^.shape^ is :Rule { .rule = ref rule, .root = ref root } then (
                let rule_name = &rule^^.name |> RcStr.as_str;
                if rule_name == "core:variant" then (
                    let { label, data_ty } = root |> AstHelpers.expect_two_children(
                        :Some { "label", "data" }
                    );
                    return { label, :Some data_ty };
                );
                if rule_name == "core:variant_without_data" then (
                    let label = root |> AstHelpers.expect_single_child(
                        :Some "label"
                    );
                    return { label, :None };
                );
            );
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .message = () => (
                    locked_output.write_str(''
                        Must use variant syntax to declare oneof variants'');
                ),
                .span = variant_ast^.span,
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        let label = label_ast |> AstHelpers.expect_ident;
        let data_ty = data_ty |> Option.map(eval_ast_as_ty);
        if &variants |> OrdMap.get(&label) is :Some _ then (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .message = () => (
                    locked_output.write_str("Variant :");
                    locked_output.write(&label);
                    locked_output.write_str(" was already defined in this oneof type");
                ),
                .span = label_ast^.span,
                # TODO point to prev definition
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        &mut variants |> OrdMap.add(label, data_ty);
    );
    let ty :: Ty = Ty.new_inferred(:OneOf Rc.new({
        .variants,
    }));
    Rc.new({
        .shape = :Const ty,
        .span = ast^.span,
    })
);

include_ast impl_type_expr_syntax(
    "oneof",
    compile_impl,
)
