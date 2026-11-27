const TyShape = newtype (
    | :Unit
    | :Bool
    | :Int IntTy
    | :String
    | :Type
    | :Fn FnTy
    | :Tuple TupleTy
    | :UnwindToken Ty
    | :Ast
    | :Opaque OpaqueTy
);

const IntTy = newtype {
    .signed :: Bool,
    .bits :: Option.t[Int32]
};

impl IntTy as module = (
    module:

    const literal_range = (self :: IntTy) -> { .min :: IntValue, .max :: IntValue } => (
        let mut bits = self.bits |> Option.unwrap_or(32);
        if self.signed then (
            bits -= 1;
        );
        # TODO 63 bit max because IntValue is signed int64
        if bits > 63 then (
            bits = 63;
        );
        let max = @native "(1LL << \(bits)) - 1";
        { .min = if self.signed then (-max - 1) else 0, .max }
    );
);

const OpaqueTy = newtype {
    .id :: Id,
    .name :: Option.t[RcStr],
};

const TupleTy = Rc.t[newtype {
    .fields :: Tuple.t[Ty],
}];

impl TupleTy as module = (
    module:

    const print = (self :: &TupleTy) => (
        Tuple.print(
            &self^^.fields,
            .open = "{",
            .close = "}",
            .delimiter = ",",
            .before_field_name = ".",
            .after_field_name = " :: ",
            .print_value = Ty.print,
        );
    );
);

const FnTy = Rc.t[newtype {
    .args :: ArrayList.t[Ty],
    .result :: Ty,
}];

impl FnTy as module = (
    module:

    const print = (self :: &FnTy) => (
        if &self^^.args |> ArrayList.length != 1 then (
            locked_output.write_str("(");
        );
        for { i, arg } in &self^^.args |> ArrayList.iter |> std.iter.enumerate do (
            if i != 0 then (
                locked_output.write_str(", ");
            );
            Ty.print(arg);
        );
        if &self^^.args |> ArrayList.length != 1 then (
            locked_output.write_str(")");
        );
        locked_output.write_str(" -> ");
        Ty.print(&self^^.result);
    );
);

impl TyShape as module = (
    module:

    const print = (self :: &TyShape) => (
        match self^ with (
            | :Unit => locked_output.write_str("()")
            | :Bool => locked_output.write_str("Bool")
            | :Int { .signed, .bits } => (
                if not signed then (
                    locked_output.write_str("U")
                );
                locked_output.write_str("Int");
                if bits is :Some bits then (
                    locked_output.write_str(&to_string(bits) |> as_str);
                );
            )
            | :String => locked_output.write_str("String")
            | :Type => locked_output.write_str("Type")
            | :Fn ref f => FnTy.print(f)
            | :Tuple ref t => TupleTy.print(t)
            | :Ast => locked_output.write_str("Ast")
            | :UnwindToken ref ty => (
                locked_output.write_str("UnwindToken[");
                Ty.print(ty);
                locked_output.write_str("]");
            )
            | :Opaque ref ty => (
                locked_output.write_str("@opaque ");
                if ty^.name is :Some ref name then (
                    locked_output.write_escaped(name);
                ) else (
                    Id.print(&ty^.id);
                );
            )
        );
    );
);

const Ty = Inference.Var.t[TyShape];

impl Ty as module = (
    module:

    const UNIT :: Ty = Inference.Var.new_inferred(:Unit);
    const BOOL :: Ty = Inference.Var.new_inferred(:Bool);
    const INT :: Ty = Inference.Var.new_inferred(:Int { .signed = true, .bits = :None });
    const STRING :: Ty = Inference.Var.new_inferred(:String);
    const TYPE :: Ty = Inference.Var.new_inferred(:Type);
    const AST :: Ty = Inference.Var.new_inferred(:Ast);

    const print = (self :: &Ty) => (
        Inference.Var.print(self, TyShape.print);
    );

    const new_inferred = Inference.Var.new_inferred[TyShape];
    const new_not_inferred = Inference.Var.new_not_inferred[TyShape];
    const ensure_inferred_or = Inference.Var.ensure_inferred_or[TyShape];
);
