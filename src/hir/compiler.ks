const Compiler = (
    module:

    const Scope = (
        module:

        const LocalShape = newtype (
            # TODO maybe remove this since its duplicate of Local.binding
            | :Binding Binding
            | :Const Place
        );

        const Local = newtype {
            .binding :: Binding,
            .shape :: LocalShape,
        };

        const ForbiddenLocal = newtype {
            .cause_span :: Span,
        };

        const t = Rc.t[newtype {
            .parent :: Option.t[Scope.t],
            .locals :: OrdMap.t[RcStr, Local],
            .forbidden_locals :: OrdMap.t[RcStr, ForbiddenLocal],
            .recursive :: Bool,
            .closed :: Bool,
        }];
    );
);
