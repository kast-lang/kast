const PatternShape = newtype (
    | :Binding Binding
    | :Tuple {
        .fields :: Tuple.t[Pattern],
    }
);

const Pattern = Rc.t[newtype {
    .shape :: PatternShape,
    .span :: Span,
    .ty :: Ty,
}];
