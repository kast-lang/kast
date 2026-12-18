const IntValue = Int64;
const FloatValue = Float32;

const ValueShape = newtype (
    | :Unit
    | :Bool Bool
    | :Int IntValue
    | :Float FloatValue
    | :Char Char
    | :String RcStr
    | :Ref Place
    | :Type Ty
    | :Fn Fn
    | :Tuple TupleValue
    | :Variant VariantValue
    | :NativeFn NativeFn
    | :Ast Ast.t
    | :ArrayList ArrayListValue
    | :UnwindToken UnwindTokenValue
    | :NativeOpaque NativeOpaqueValue
    | :Template Template
    | :CompilerScope Compiler.Scope.t
);

const ArrayListValue = type (ArrayList.t[Place]);

const NativeOpaqueValue = @opaque_type "size_t";

const VariantValue = newtype {
    .label :: RcStr,
    .data :: Option.t[Place],
};

impl VariantValue as module = (
    module:

    const print = (self :: &VariantValue) => (
        locked_output.write_str(":");
        locked_output.write(&self^.label);
        if self^.data is :Some ref data then (
            locked_output.write_str(" ");
            Place.print(data);
        );
    );
);

const UnwindTokenValue = newtype {
    .id :: Id,
    .raw :: std.UnwindToken[Value],
};

const TupleValue = newtype {
    .fields :: Tuple.t[Place],
};

impl TupleValue as module = (
    module:

    const print = (self :: &TupleValue) => (
        Tuple.print(
            &self^.fields,
            .open = "{",
            .close = "}",
            .delimiter = ",",
            .before_field_name = ".",
            .after_field_name = " = ",
            .print_value = Place.print,
            .trailing_delimiter = true,
            .multiline = true,
        );
    );
);

const Args = Rc.t[newtype {
    .tuple :: Tuple.t[Value],
}];

impl Args as module = (
    module:

    const new = (tuple :: Tuple.t[Value]) -> Args => (
        Rc.new({
            .tuple,
        })
    );

    const print = (self :: &Args) => (
        Tuple.print(
            &self^^.tuple,
            .open = "",
            .close = "",
            .delimiter = ",",
            .before_field_name = ".",
            .after_field_name = " = ",
            .print_value = Value.print,
            .trailing_delimiter = false,
            .multiline = false,
        );
    );
);

impl Args as std.cmp.Ord = {
    .compare = (a, b) => (
        Tuple.compare_with(&a^^.tuple, &b^^.tuple, .compare_value = Value.compare)
    ),
};

const Template = Rc.t[newtype {
    .captured :: Compiler.Scope.t,
    .args :: ArgPatterns,
    .body :: Ast.t,
    .instantiations :: OrdMap.t[Args, Place],
}];

impl Template as module = (
    module:

    const compare = (a :: &Template, b :: &Template) -> std.cmp.Ordering => (
        compare_rc_ptr(a, b)
    );

    const print = (self :: &Template) => (
        locked_output.write_str("<template ");
        locked_output.write_str(&to_string(@native "(\(type Int64))\(self)->data" :: Int64) |> as_str);
        locked_output.write_str(">");
    );
);

const Fn = Rc.t[newtype {
    .captured :: Interpreter.Scope.t,
    .args :: ArgPatterns,
    .body :: Lazy.t[Expr],
    .span :: Span,
}];

impl Fn as module = (
    module:

    const print = (self :: &Fn) => (
        locked_output.write_str("<fn>");
    );
);

const NativeFnImpl = type (
    (Args, .caller :: Span) -> Value
);

const NativeFn = newtype {
    .name :: Option.t[RcStr],
    .@"impl" :: NativeFnImpl,
};

impl ValueShape as module = (
    module:

    const infer_based_on_ty = (ty :: &TyShape) -> Option.t[ValueShape] => (
        match ty^ with (
            | :Unit => :Some :Unit
            | :Bool => :None
            | :Int _ => :None
            | :Float _ => :None
            | :Char => :None
            | :String => :None
            | :StringSlice => :None
            | :Ref _ => :None
            | :Type => :Some :Type Ty.new_not_inferred()
            | :Fn _ => :None
            | :Template _ => :None
            | :CompilerScope => :None
            | :Tuple _ => (
                # TODO
                :None
            )
            | :OneOf _ => :None
            | :ArrayList _ => :None
            | :UnwindToken _ => :None
            | :Ast => :None
            | :Opaque _ => :None
        )
    );

    const print = (self :: &ValueShape) => (
        match self^ with (
            | :Unit => locked_output.write_str("()")
            | :Bool b => locked_output.write_str(&to_string(b) |> as_str)
            | :Int x => locked_output.write_str(&to_string(x) |> as_str)
            | :Float x => locked_output.write_str(&to_string(x) |> as_str)
            | :Char c => (
                const delimiter = "'";
                locked_output.write_str(delimiter);
                locked_output.write_str(
                    &String.escape_contents(
                        &format!("\(c)") |> as_str,
                        .delimiter,
                    ) |> as_str
                );
                locked_output.write_str(delimiter);
            )
            | :String ref s => locked_output.write_escaped(s)
            | :Ref ref place => (
                locked_output.write_str("&");
                Place.print(place);
            )
            | :Type ref ty => (
                locked_output.write_str("type ");
                Ty.print(ty)
            )
            | :Fn ref f => Fn.print(f)
            | :Template ref t => Template.print(t)
            | :CompilerScope _ => (
                locked_output.write_str("<compiler scope>");
            )
            | :Tuple ref t => TupleValue.print(t)
            | :Variant ref v => VariantValue.print(v)
            | :NativeFn ref f => (
                locked_output.write_str("<native ");
                match f^.name with (
                    | :Some ref name => locked_output.write(name)
                    | :None => locked_output.write_str("fn")
                );
                locked_output.write_str(">")
            )
            | :Ast ref ast => (
                Ast.print(ast);
            )
            | :ArrayList ref list => (
                locked_output.write_str("{");
                locked_output.inc_indentation();
                let mut first = true;
                for place in list |> ArrayList.iter do (
                    if first then (
                        locked_output.write_str("\n");
                        first = false;
                    );
                    Place.print(place);
                    locked_output.write_str(",\n");
                );
                locked_output.dec_indentation();
                locked_output.write_str("}");
            )
            | :UnwindToken { .id = ref id, .raw = _ } => (
                locked_output.write_str("<unwind token ");
                Id.print(id);
                locked_output.write_str(">");
            )
            | :NativeOpaque _ => (
                locked_output.write_str("<opaque>");
            )
        );
    );
);

const Value = Rc.t[newtype {
    .shape :: Inference.Var.t[ValueShape],
    .ty :: Ty,
}];

impl Value as module = (
    module:

    const new_inferred = (shape :: ValueShape, ty :: Ty) -> Value => (
        Rc.new({
            .shape = Inference.Var.new_inferred(shape),
            .ty,
        })
    );
    const new_not_inferred = (ty :: Ty) -> Value => (
        Rc.new({
            .shape = Inference.Var.new_not_inferred(),
            .ty,
        })
    );
    const ensure_inferred_or = (
        value :: &Value,
        or_else :: () -> Never,
    ) -> &ValueShape => with_return (
        Inference.Var.ensure_inferred_or(&value^^.shape, () -> Never => (
            let ty_shape = &value^^.ty
                |> Ty.ensure_inferred_or(or_else);
            if ValueShape.infer_based_on_ty(ty_shape) is :Some shape then (
                Inference.Var.infer_as(&value^^.shape, shape);
                return Inference.Var.ensure_inferred_or(&value^^.shape, () => panic("unreachable"))
            ) else (
                or_else()
            )
        ))
    );
    const inferred_opt = (
        value :: &Value,
    ) -> Option.t[type (&ValueShape)] => (
        Inference.Var.inferred_opt(&value^^.shape)
    );

    const UNIT :: Value = @exec_fork new_inferred(:Unit, Ty.UNIT);
    const TRUE :: Value = @exec_fork new_inferred(:Bool true, Ty.BOOL);
    const FALSE :: Value = @exec_fork new_inferred(:Bool false, Ty.BOOL);

    const print = (value :: &Value) => (
        Inference.Var.print(&value^^.shape, ValueShape.print);
    );

    const print_with_ty = (value :: &Value) => (
        print(value);
        locked_output.write_str(" :: ");
        Ty.print(&value^^.ty);
    );

    const compare = (a :: &Value, b :: &Value) -> std.cmp.Ordering => (
        let not_inferred = () => (
            panic("can't compare not inferred values")
        );
        let a_shape = a |> ensure_inferred_or(not_inferred);
        let b_shape = b |> ensure_inferred_or(not_inferred);
        match ({ a_shape, b_shape } :: { _, _ }) with (
            | { &(:Unit), &(:Unit) } => :Equal
            | { &(:Unit), _ } => :Less
            | { _, &(:Unit) } => :Greater
            | { &(:Bool ref a), &(:Bool ref b) } => std.cmp.compare(a, b)
            | { &(:Bool _), _ } => :Less
            | { _, &(:Bool _) } => :Greater
            | { &(:Int ref a), &(:Int ref b) } => std.cmp.compare(a, b)
            | { &(:Int _), _ } => :Less
            | { _, &(:Int _) } => :Greater
            | { &(:Char ref a), &(:Char ref b) } => std.cmp.compare(a, b)
            | { &(:Char _), _ } => :Less
            | { _, &(:Char _) } => :Greater
            | { &(:Float ref a), &(:Float ref b) } => std.cmp.compare(a, b)
            | { &(:Float _), _ } => :Less
            | { _, &(:Float _) } => :Greater
            | { &(:String ref a), &(:String ref b) } => std.cmp.compare(a, b)
            | { &(:String _), _ } => :Less
            | { _, &(:String _) } => :Greater
            | { &(:Type ref a), &(:Type ref b) } => Ty.compare(a, b)
            | { &(:Type _), _ } => :Less
            | { _, &(:Type _) } => :Greater
            | { &(:Template ref a), &(:Template ref b) } => Template.compare(a, b)
            | { &(:Template _), _ } => :Less
            | { _, &(:Template _) } => :Greater
            | _ => Diagnostic.report_and_unwind({
                .severity = :Error,
                .source = :Interpreter,
                .message = () => (
                    locked_output.write_str("TODO compare\n");
                    locked_output.inc_indentation();
                    locked_output.write_str("a = ");
                    Value.print(a);
                    locked_output.write_str("\nb = ");
                    Value.print(b);
                    locked_output.dec_indentation();
                ),
                .related = ArrayList.new(),
                .span = Span.beginning_of(:Special RcStr.allocate(__FILE__)),
            })
        )
    );
);

const ValueWithSpan = newtype {
    Value,
    .span :: Span,
};
