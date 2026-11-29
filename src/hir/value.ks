const IntValue = Int64;
const FloatValue = Float32;

const ValueShape = newtype (
    | :Unit
    | :Bool Bool
    | :Int IntValue
    | :Float FloatValue
    | :Char Char
    | :String RcStr
    | :Type Ty
    | :Fn Fn
    | :Tuple TupleValue
    | :NativeFn NativeFn
    | :Ast Ast.t
    | :UnwindToken UnwindTokenValue
    | :NativeOpaque NativeOpaqueValue
    | :Template Template
);

const NativeOpaqueValue = @opaque_type "size_t";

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
        );
    );
);

const Args = Rc.t[newtype {
    .tuple :: Tuple.t[Value],
}];

impl Args as std.cmp.Ord = {
    .compare = (a, b) => (
        Tuple.compare_with(&a^^.tuple, &b^^.tuple, .compare = Value.compare)
    ),
};

const Template = Rc.t[newtype {
    .args :: ArgPatterns,
    .body :: Ast.t,
    .instantiations :: OrdMap.t[Args, Place],
}];

const Fn = Rc.t[newtype {
    .args :: ArrayList.t[Pattern],
    .body :: Lazy.t[Expr],
}];

const NativeFnImpl = type (
    (ArrayList.t[ValueWithSpan], .caller :: Span) -> Value
);

const NativeFn = newtype {
    .name :: Option.t[RcStr],
    .@"impl" :: NativeFnImpl,
};

impl ValueShape as module = (
    module:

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
            | :Type ref ty => (
                locked_output.write_str("type ");
                Ty.print(ty)
            )
            | :Fn _ => (
                locked_output.write_str("<fn>");
            )
            | :Template _ => (
                locked_output.write_str("<template>");
            )
            | :Tuple ref t => TupleValue.print(t)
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
    .shape :: ValueShape,
    .ty :: Ty,
}];

impl Value as module = (
    module:

    const UNIT :: Value = Rc.new({ .shape = :Unit, .ty = Ty.UNIT });
    const TRUE :: Value = Rc.new({ .shape = :Bool true, .ty = Ty.BOOL });
    const FALSE :: Value = Rc.new({ .shape = :Bool false, .ty = Ty.BOOL });

    const print = (value :: &Value) => (
        ValueShape.print(&value^^.shape);
        locked_output.write_str(" :: ");
        Ty.print(&value^^.ty);
    );

    const compare = (a :: &Value, b :: &Value) -> std.cmp.Ordering => (
        match ({ &a^^.shape, &b^^.shape } :: { _, _ }) with (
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
        )
    );
);

const ValueWithSpan = newtype {
    Value,
    .span :: Span,
};
