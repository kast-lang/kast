const ExprShape = newtype (
    | :Unit
    -- TODO :Claim
    | :Read PlaceExpr
    | :Type TyExpr
    | :Const Lazy.t[Place]
    | :Ref {
        .mutable :: Bool,
        .place :: PlaceExpr,
    }
    | :Assign {
        .assignee :: Assignee,
        .value :: PlaceExpr,
    }
    | :Native NativeExpr.t
    | :Stmt Expr
    | :Then ArrayList.t[Expr]
    | :Fn {
        .args :: ArgPatterns,
        .body :: Lazy.t[Expr],
    }
    | :Apply {
        .f :: PlaceExpr,
        .args :: Tuple.t[Expr],
    }
    | :Module {
        .body :: Expr,
        .bindings :: ArrayList.t[Binding],
    }
    | :If {
        .condition :: Expr,
        .then_case :: Expr,
        .else_case :: Expr,
    }
    | :Scope Expr
    | :Quote QuoteExpr.t
    | :Loop Expr
    | :Unwindable {
        .token :: Pattern,
        .body :: Expr,
    }
    | :Unwind {
        .token :: Expr,
        .value :: Expr,
    }
    | :UnsafeCast Expr
    | :Tuple {
        .fields :: Tuple.t[Expr],
    }
    | :Variant {
        .label :: RcStr,
        .data :: Option.t[Expr],
    }
    | :Match {
        .value :: PlaceExpr,
        .cases :: ArrayList.t[MatchCase],
    }
);

const NativeExpr = (
    module:

    const t = newtype { .parts :: ArrayList.t[Part] };
    const Part = newtype (
        | :Raw RcStr
        | :Interpolated Expr
    );
);

const MatchCase = newtype {
    .pattern :: Pattern,
    .body :: Expr,
};

const Expr = Rc.t[newtype {
    .shape :: ExprShape,
    .ty :: Ty,
    .span :: Span,
}];

const QuoteExpr = (
    module:

    use (
        include_ast MakeAstModule((.t, .t_span, .Shape) => {
            .t_def = `(
                const Shape = newtype (
                    | :Unquote Expr
                    | :Construct $Shape.t
                );
                Rc.t[newtype {
                    .shape :: Shape,
                    .ignored_tokens_before :: Rc.t[ArrayList.t[Token.t]],
                    .span :: Span,
                }]
            ),
            .t_span_def = `((expr :: &$t) -> Span => expr^^.span),
            .print_def = `(
                (expr :: &$t) => (
                    match expr^^.shape with (
                        | :Unquote ref expr => panic("TODO print expr")
                        | :Construct ref shape => (
                            $Shape.print(shape);
                        )
                    )
                )
            ),
        })
    ).*;
);

const PlaceExprShape = newtype (
    | :Temp Expr
    | :Binding Binding
    | :Scope PlaceExpr
    | :Deref Expr
    | :Field {
        .obj :: PlaceExpr,
        .member :: Tuple.Member,
    }
    | :Const Lazy.t[Place]
);

const PlaceExpr = Rc.t[newtype {
    .shape :: PlaceExprShape,
    .ty :: Ty,
    .span :: Span,
}];

# TODO why we even need it again? instead of just evaluating type immediately
const TyExprShape = newtype (
    | :Const Ty
    | :Expr Expr
    | :Fn {
        .args :: Tuple.t[TyExpr],
        .result :: TyExpr,
    }
    | :Tuple {
        .fields :: Tuple.t[TyExpr],
    }
    | :Ref {
        .mutable :: Bool,
        .referenced :: TyExpr,
    }
);

const TyExpr = Rc.t[newtype {
    .shape :: TyExprShape,
    .span :: Span,
}];
