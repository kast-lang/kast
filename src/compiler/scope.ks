use (import "./_common.ks").*;

module:

const Scope = (
    module:

    use hir.Compiler.Scope.*;

    const new = (
        .parent :: Option.t[Scope.t],
        .recursive :: Bool,
    ) -> Scope.t => (
        Rc.new({
            .parent,
            .locals = OrdMap.new(),
            .forbidden_locals = OrdMap.new(),
            .recursive,
            .closed = false,
        })
    );

    const close = (self :: Scope.t) => (
        self^.closed = true;
    );

    const Context = @context t;

    const lookup_in = (
        scope :: &Scope.t,
        name :: &RcStr,
        .span :: Span,
    ) -> &Local => (
        if &scope^^.locals |> OrdMap.get(name) is :Some local then (
            local
        ) else if scope^^.parent is :Some ref parent then (
            if scope^^.recursive and not scope^^.closed then (
                &mut scope^^.forbidden_locals
                    |> OrdMap.add(name^, {
                        .cause_span = span,
                    });
            );
            lookup_in(parent, name, .span)
        ) else (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span,
                .message = () => (
                    locked_output.write_str("Could not find ");
                    locked_output.write_escaped(name);
                    locked_output.write_str(" in scope");
                ),
                .related = ArrayList.new(),
            };
            Diagnostic.report_and_unwind(diagnostic)
        )
    );

    const lookup = (name :: &RcStr, .span :: Span) -> &Local => (
        lookup_in(&(@current Context), name, .span)
    );

    const inject_assignee_bindings = (assignee :: &Assignee) => (
        match assignee^^.shape with (
            | :Placeholder => ()
            | :Binding _ => ()
            | :Place _ => ()
            | :Let ref pattern => inject_pattern_bindings(pattern)
        );
    );

    const inject_pattern_bindings = (pattern :: &Pattern) => (
        match pattern^^.shape with (
            | :Placeholder => ()
            | :Ref {
                .mutable :: Bool = _,
                .referenced = ref referenced,
            } => (
                inject_pattern_bindings(referenced);
            )
            | :Binding ref binding => inject_binding(binding)
            | :ByRef {
                .binding = ref binding,
                .mutable = _,
            } => inject_binding(binding)
            | :Tuple { .fields = ref fields } => (
                for { _, field_pattern } in fields |> Tuple.iter do (
                    inject_pattern_bindings(field_pattern);
                );
            )
            | :Variant { .label = _, .data = ref data } => (
                if data^ is :Some ref data then (
                    inject_pattern_bindings(data);
                );
            )
        );
    );

    const inject_arg_patterns_bindings = (arg_patterns :: &ArgPatterns) => (
        for { _member, pattern } in &arg_patterns^^.tuple |> Tuple.iter do (
            inject_pattern_bindings(pattern);
        );
    );

    const inject_binding = (binding :: &Binding) => (
        add_local(binding^^.name, {
            .shape = :Binding binding^,
            .binding = binding^,
        });
    );

    const inject_const = (binding :: &Binding, value :: Value) => (
        inject_const_place(binding, Place.init(value));
    );

    const inject_const_place = (binding :: &Binding, place :: Place) => (
        add_local(binding^^.name, {
            .shape = :Const place,
            .binding = binding^,
        });
    );

    const add_local = (name :: RcStr, local :: Local) => (
        let ref mut scope = @current Context;
        if &scope^^.locals |> OrdMap.get(&name) is :Some existing then (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = local.binding^.span,
                .message = () => (
                    locked_output.write_str("Duplicate local ");
                    locked_output.write_escaped(&name);
                ),
                .related = (
                    let mut list = ArrayList.new();
                    &mut list |> ArrayList.push_back({
                        .message = () => (
                            locked_output.write_str("Previously defined here");
                        ),
                        .span = existing^.binding^.span,
                    });
                    list
                ),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        if &scope^^.forbidden_locals |> OrdMap.get(&name) is :Some forbidden then (
            let diagnostic = {
                .severity = :Error,
                .source = :Compiler,
                .span = local.binding^.span,
                .message = () => (
                    locked_output.write_str("Compiler assumed previously that ");
                    locked_output.write_escaped(&name);
                    locked_output.write_str(" is not present in this scope");
                ),
                .related = (
                    let mut list = ArrayList.new();
                    &mut list |> ArrayList.push_back({
                        .message = () => (
                            locked_output.write_str("When looking up the symbol here");
                        ),
                        .span = forbidden^.cause_span,
                    });
                    list
                ),
            };
            Diagnostic.report_and_unwind(diagnostic)
        );
        &mut scope^^.locals
            |> OrdMap.add(name, local);
    );
);
