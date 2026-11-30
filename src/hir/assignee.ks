const AssigneeShape = newtype (
    | :Placeholder
    # TODO remove Binding, Place covers it already
    | :Binding Binding
    | :Place PlaceExpr
    | :Let Pattern
    | :Tuple {
        .fields :: Tuple.t[Assignee],
    }
);

const Assignee = Rc.t[newtype {
    .shape :: AssigneeShape,
    .span :: Span,
    .ty :: Ty,
}];
