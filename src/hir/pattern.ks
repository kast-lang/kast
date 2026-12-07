const PatternShape = newtype (
    | :Placeholder
    | :Binding Binding
    | :ByRef {
        .binding :: Binding,
        .mutable :: Bool,
    }
    | :Ref {
        .mutable :: Bool,
        .referenced :: Pattern,
    }
    | :Tuple {
        .fields :: Tuple.t[Pattern],
    }
    | :Variant {
        .label :: RcStr,
        .data :: Option.t[Pattern],
    }
);

const Pattern = Rc.t[newtype {
    .shape :: PatternShape,
    .span :: Span,
    .ty :: Ty,
}];

const ArgPatterns = Rc.t[newtype {
    .tuple :: Tuple.t[Pattern],
    .ty :: ArgTypes,
    .span :: Span,
}];
