use (import "./_common.ks").*;

const compile_field = (
    ast :: &Ast.t,
    .root :: &Ast.Group,
    .expected_ty :: Option.t[Ty],
) -> AnyExpr => with_return (
    let { obj, member_ast } = root
        |> AstHelpers.expect_two_children(:Some { "obj", "field" });
    let member = member_ast |> AstHelpers.expect_member;
    let obj = compile[PlaceExpr](obj, .expected_ty = :None);
    if obj^.shape is :Const place then (
        let span = ast^.span;
        let field_place = Lazy.new(@move () => (
            Interpreter.get_field(
                Lazy.force(&place, .span = ast^.span),
                member,
                .span,
            )^
        ));
        let ty = Lazy.force(&field_place, .span = ast^.span)^^.ty;
        return {
            .shape = :Place :Const field_place,
            .ty,
        };
    );
    let obj_ty = &obj^.ty |> Ty.ensure_inferred_or(() => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = obj^.span,
            .message = () => (
                locked_output.write_str("Failed to infer obj type");
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    ));
    let field_doesnt_exist = () => (
        let diagnostic = {
            .severity = :Error,
            .source = :Compiler,
            .span = obj^.span,
            .message = () => (
                locked_output.write_str("No field .");
                Tuple.Member.print(&member);
                locked_output.write_str(" in type ");
                Ty.print(&obj^.ty);
            ),
            .related = ArrayList.new(),
        };
        Diagnostic.report_and_unwind(diagnostic)
    );
    let field_ty = match obj_ty^ with (
        | :Tuple ref tuple => (
            match &tuple^^.fields |> Tuple.get_opt(member) with (
                | :Some &field_ty => field_ty
                | :None => field_doesnt_exist()
            )
        )
        | _ => field_doesnt_exist()
    );
    {
        .shape = :Place :Field {
            .obj,
            .member,
        },
        .ty = check_expected(field_ty, .expected_ty, .span = ast^.span),
    }
);

include_ast impl_any_expr_syntax(
    ".",
    compile_field,
)
