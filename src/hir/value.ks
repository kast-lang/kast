const IntValue = Int64;

const ValueShape = newtype (
    | :Unit
    | :Bool Bool
    | :Int IntValue
    | :String RcStr
    | :Type Ty
    | :Fn Fn
    | :Tuple TupleValue
    | :NativeFn NativeFn
    | :Ast Ast.t
    | :UnwindToken UnwindTokenValue
    | :NativeOpaque NativeOpaqueValue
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

const Fn = newtype {
    .args :: ArrayList.t[Pattern],
    .body :: Lazy.t[Expr],
};

const NativeFn = newtype {
    .name :: Option.t[RcStr],
    .@"impl" :: (ArrayList.t[ValueWithSpan], .caller :: Span) -> Value,
};

impl ValueShape as module = (
    module:

    const print = (self :: &ValueShape) => (
        match self^ with (
            | :Unit => locked_output.write_str("()")
            | :Bool b => locked_output.write_str(&to_string(b) |> as_str)
            | :Int x => locked_output.write_str(&to_string(x) |> as_str)
            | :String ref s => locked_output.write_escaped(s)
            | :Type ref ty => (
                locked_output.write_str("type ");
                Ty.print(ty)
            )
            | :Fn _ => (
                locked_output.write_str("<fn>");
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
);

const ValueWithSpan = newtype {
    Value,
    .span :: Span,
};
