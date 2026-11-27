const AssigneeShape = newtype (
    | :Binding Binding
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
