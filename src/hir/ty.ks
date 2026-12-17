const TyShape = newtype (
    | :Unit
    | :Bool
    | :Int IntTy
    | :Float FloatTy
    | :Char
    | :String
    | :StringSlice
    | :Type
    | :Fn FnTy
    | :Template TemplateTy
    | :Tuple TupleTy
    | :OneOf OneOfTy
    | :UnwindToken Ty
    | :Ref RefTy
    | :ArrayList Ty
    | :Ast
    | :Opaque OpaqueTy
    | :CompilerScope
);

const RefTy = newtype {
    .mutable :: Bool,
    .referenced :: Ty,
};

impl RefTy as module = (
    module:

    const compare = (
        a :: &RefTy,
        b :: &RefTy,
    ) -> std.cmp.Ordering => with_return (
        match std.cmp.compare(&a^.mutable, &b^.mutable) with (
            | :Equal => ()
            | other => return other
        );
        Ty.compare(&a^.referenced, &b^.referenced)
    );
);

const IntTy = newtype {
    .signed :: Bool,
    .bits :: Option.t[Int32]
};

impl IntTy as module = (
    module:

    const literal_range = (
        self :: IntTy,
    ) -> Option.t[type { .min :: IntValue, .max :: IntValue }] => with_return (
        let mut bits = self.bits |> Option.unwrap_or_else(() => return :None);
        if self.signed then (
            bits -= 1;
        );
        # TODO 63 bit max because IntValue is signed int64
        if bits > 63 then (
            bits = 63;
        );
        let max = @native "(1LL << \(bits)) - 1";
        :Some { .min = if self.signed then (-max - 1) else 0, .max }
    );

    const compare = (a :: &IntTy, b :: &IntTy) -> std.cmp.Ordering => with_return (
        match std.cmp.compare(&a^.signed, &b^.signed) with (
            | :Equal => ()
            | other => return other
        );
        compare_option(&a^.bits, &b^.bits)
    );
);

const FloatTy = newtype {
    .bits :: Option.t[Int32]
};

impl FloatTy as module = (
    module:

    const compare = (a :: &FloatTy, b :: &FloatTy) -> std.cmp.Ordering => (
        compare_option(&a^.bits, &b^.bits)
    );
);

const OpaqueTy = newtype {
    .id :: Id,
    .name :: Option.t[RcStr],
};

impl OpaqueTy as module = (
    module:

    const compare = (a :: &OpaqueTy, b :: &OpaqueTy) -> std.cmp.Ordering => with_return (
        match Id.compare(&a^.id, &b^.id) with (
            | :Equal => ()
            | other => return other
        );
        compare_option(&a^.name, &b^.name)
    );
);

const OneOfTy = Rc.t[newtype {
    .variants :: OrdMap.t[RcStr, Option.t[Ty]],
}];

impl OneOfTy as module = (
    module:

    const print = (self :: &OneOfTy) => (
        locked_output.write_str("oneof (");
        locked_output.inc_indentation();
        let mut first = true;
        for &{ .key = ref name, .value = ref ty } in (
            &self^^.variants |> OrdMap.iter
        ) do (
            if first then (
                locked_output.write_str("\n");
                first = false;
            );
            locked_output.write_str("| :");
            locked_output.write(name);
            if ty^ is :Some ref ty then (
                locked_output.write_str(" ");
                Ty.print(ty);
            );
            locked_output.write_str("\n");
        );
        locked_output.dec_indentation();
        locked_output.write_str(")")
    );

    const compare = (a :: &OneOfTy, b :: &OneOfTy) -> std.cmp.Ordering => (
        compare_ord_map_with(
            &a^^.variants,
            &b^^.variants,
            .compare_value = (a, b) => (
                compare_option_with(a, b, .compare_value = Ty.compare)
            ),
        )
    );
);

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
            .trailing_delimiter = true,
            .multiline = true,
        );
    );

    const compare = (a :: &TupleTy, b :: &TupleTy) -> std.cmp.Ordering => (
        Tuple.compare_with(&a^^.fields, &b^^.fields, .compare_value = Ty.compare)
    );
);

const ArgTypes = Rc.t[newtype {
    .tuple :: TupleTy,
    .combined_ty :: Ty,
}];

impl ArgTypes as module = (
    module:

    const new = (tuple :: Tuple.t[Ty]) -> ArgTypes => (
        let tuple :: TupleTy = Rc.new({
            .fields = tuple,
        });
        let combined_ty = Ty.new_inferred(:Tuple tuple);
        Rc.new({
            .tuple,
            .combined_ty,
        })
    );

    const print = (self :: &ArgTypes) => (
        Tuple.print(
            &self^^.tuple^.fields,
            .open = "",
            .close = "",
            .delimiter = ",",
            .before_field_name = ".",
            .after_field_name = " :: ",
            .print_value = Ty.print,
            .trailing_delimiter = false,
            .multiline = false,
        );
    );

    const compare = (a :: &ArgTypes, b :: &ArgTypes) -> std.cmp.Ordering => (
        # TODO
        locked_output.write_str;
        Ty.compare(&a^^.combined_ty, &b^^.combined_ty)
    );
);

const TemplateTy = Rc.t[newtype {
    .args :: ArgTypes,
}];

impl TemplateTy as module = (
    module:

    const print = (self :: &TemplateTy) => (
        locked_output.write_str("<template[");
        ArgTypes.print(&self^^.args);
        locked_output.write_str("]>");
    );

    const compare = (a :: &TemplateTy, b :: &TemplateTy) -> std.cmp.Ordering => (
        ArgTypes.compare(&a^^.args, &b^^.args)
    );
);

const FnTy = Rc.t[newtype {
    .args :: ArgTypes,
    .result :: Ty,
}];

impl FnTy as module = (
    module:

    const print = (self :: &FnTy) => (
        locked_output.write_str("(");
        ArgTypes.print(&self^^.args);
        locked_output.write_str(")");
        locked_output.write_str(" -> ");
        Ty.print(&self^^.result);
    );

    const compare = (a :: &FnTy, b :: &FnTy) -> std.cmp.Ordering => with_return (
        # TODO this is hack to delay symbol resolving
        locked_output.write_str;
        match ArgTypes.compare(&a^^.args, &b^^.args) with (
            | :Equal => ()
            | other => return other
        );
        Ty.compare(&a^^.result, &b^^.result)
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
            | :Float { .bits } => (
                locked_output.write_str("Float");
                if bits is :Some bits then (
                    locked_output.write_str(&to_string(bits) |> as_str);
                );
            )
            | :Char => locked_output.write_str("Char")
            | :String => locked_output.write_str("String")
            | :StringSlice => locked_output.write_str("&str")
            | :Type => locked_output.write_str("Type")
            | :Ref {
                .mutable,
                .referenced = ref referenced,
            } => (
                locked_output.write_str("&");
                if mutable then (
                    locked_output.write_str("mut ");
                );
                Ty.print(referenced);
            )
            | :Fn ref f => FnTy.print(f)
            | :Template ref t => TemplateTy.print(t)
            | :Tuple ref t => TupleTy.print(t)
            | :OneOf ref t => OneOfTy.print(t)
            | :Ast => locked_output.write_str("Ast")
            | :CompilerScope => locked_output.write_str("CompilerScope")
            | :ArrayList ref ty => (
                locked_output.write_str("ArrayList[");
                Ty.print(ty);
                locked_output.write_str("]");
            )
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

    const new_inferred = Inference.Var.new_inferred[TyShape];
    const new_not_inferred = Inference.Var.new_not_inferred[TyShape];
    const ensure_inferred_or = Inference.Var.ensure_inferred_or[TyShape];
    const inferred_opt = Inference.Var.inferred_opt[TyShape];

    const UNIT :: Ty = new_inferred(:Unit);
    const BOOL :: Ty = new_inferred(:Bool);
    const INT :: Ty = new_inferred(:Int { .signed = true, .bits = :None });
    const UINT :: Ty = new_inferred(:Int { .signed = false, .bits = :None });
    const FLOAT :: Ty = new_inferred(:Float { .bits = :None });
    const CHAR :: Ty = new_inferred(:Char);
    const STRING :: Ty = new_inferred(:String);
    const STRING_SLICE :: Ty = new_inferred(:StringSlice);
    const TYPE :: Ty = new_inferred(:Type);
    const AST :: Ty = new_inferred(:Ast);
    const COMPILER_SCOPE :: Ty = new_inferred(:CompilerScope);

    const print = (self :: &Ty) => (
        Inference.Var.print(self, TyShape.print);
    );

    const compare = (a :: &Ty, b :: &Ty) -> std.cmp.Ordering => (
        let not_inferred = () => (
            panic("can't compare not inferred types")
        );
        let a_shape = a |> ensure_inferred_or(not_inferred);
        let b_shape = b |> ensure_inferred_or(not_inferred);
        match ({ a_shape, b_shape } :: { _, _ }) with (
            | { &(:Unit), &(:Unit) } => :Equal
            | { &(:Unit), _ } => :Less
            | { _, &(:Unit) } => :Greater
            | { &(:Bool), &(:Bool) } => :Equal
            | { &(:Bool), _ } => :Less
            | { _, &(:Bool) } => :Greater
            | { &(:Int ref a), &(:Int ref b) } => IntTy.compare(a, b)
            | { &(:Int _), _ } => :Less
            | { _, &(:Int _) } => :Greater
            | { &(:Float ref a), &(:Float ref b) } => FloatTy.compare(a, b)
            | { &(:Float _), _ } => :Less
            | { _, &(:Float _) } => :Greater
            | { &(:Char), &(:Char) } => :Equal
            | { &(:Char), _ } => :Less
            | { _, &(:Char) } => :Greater
            | { &(:String), &(:String) } => :Equal
            | { &(:String), _ } => :Less
            | { _, &(:String) } => :Greater
            | { &(:StringSlice), &(:StringSlice) } => :Equal
            | { &(:StringSlice), _ } => :Less
            | { _, &(:StringSlice) } => :Greater
            | { &(:Type), &(:Type) } => :Equal
            | { &(:Type), _ } => :Less
            | { _, &(:Type) } => :Greater
            | { &(:Fn ref a), &(:Fn ref b) } => FnTy.compare(a, b)
            | { &(:Fn _), _ } => :Less
            | { _, &(:Fn _) } => :Greater
            | { &(:Template ref a), &(:Template ref b) } => TemplateTy.compare(a, b)
            | { &(:Template _), _ } => :Less
            | { _, &(:Template _) } => :Greater
            | { &(:Tuple ref a), &(:Tuple ref b) } => TupleTy.compare(a, b)
            | { &(:Tuple _), _ } => :Less
            | { _, &(:Tuple _) } => :Greater
            | { &(:OneOf ref a), &(:OneOf ref b) } => OneOfTy.compare(a, b)
            | { &(:OneOf _), _ } => :Less
            | { _, &(:OneOf _) } => :Greater
            | { &(:ArrayList ref a), &(:ArrayList ref b) } => Ty.compare(a, b)
            | { &(:ArrayList _), _ } => :Less
            | { _, &(:ArrayList _) } => :Greater
            | { &(:Ref ref a), &(:Ref ref b) } => RefTy.compare(a, b)
            | { &(:Ref _), _ } => :Less
            | { _, &(:Ref _) } => :Greater
            | { &(:UnwindToken ref a), &(:UnwindToken ref b) } => Ty.compare(a, b)
            | { &(:UnwindToken _), _ } => :Less
            | { _, &(:UnwindToken _) } => :Greater
            | { &(:Ast), &(:Ast) } => :Equal
            | { &(:Ast), _ } => :Less
            | { _, &(:Ast) } => :Greater
            | { &(:CompilerScope), &(:CompilerScope) } => :Equal
            | { &(:CompilerScope), _ } => :Less
            | { _, &(:CompilerScope) } => :Greater
            | { &(:Opaque ref a), &(:Opaque ref b) } => OpaqueTy.compare(a, b)
            | { &(:Opaque _), _ } => :Less
            | { _, &(:Opaque _) } => :Greater
        )
    );
);
