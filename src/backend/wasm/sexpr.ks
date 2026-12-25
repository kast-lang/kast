use (import "./_common.ks").*;

module:

const Sexpr = newtype (
    | :Atom RcStr
    | :Interpolated &Expr
    | :List ArrayList.t[Sexpr]
);

impl Sexpr as module = (
    module:

    const parse = (
        &{ .parts = ref parts } :: &NativeExpr.t,
        .span :: Span,
    ) -> ArrayList.t[Sexpr] => (
        let mut stack = ArrayList.new[Sexpr]();
        let mut parens_stack = ArrayList.new[Int32]();
        for part in parts |> ArrayList.iter do (
            match part^ with (
                | :Raw ref s => (
                    let mut atom_start = 0;
                    let maybe_push_atom = (i :: Int32) => (
                        if atom_start != i then (
                            let atom = s |> RcStr.substring(atom_start, i - atom_start);
                            &mut stack |> ArrayList.push_back(:Atom atom)
                        );
                        atom_start = i + 1;
                    );
                    for { i, c } in s |> RcStr.iteri do (
                        if c == '(' then (
                            maybe_push_atom(i);
                            let current_stack_size = &stack |> ArrayList.length;
                            &mut parens_stack |> ArrayList.push_back(current_stack_size);
                        ) else if c == ')' then (
                            maybe_push_atom(i);
                            if &parens_stack |> ArrayList.length == 0 then (
                                error("mismatched parens", .span);
                            );
                            let last_parens = &mut parens_stack |> ArrayList.pop_back;
                            let mut list = ArrayList.new();
                            for i in last_parens..&stack |> ArrayList.length do (
                                &mut list |> ArrayList.push_back(stack.[i]);
                            );
                            for i in last_parens..&stack |> ArrayList.length do (
                                &mut stack |> ArrayList.pop_back;
                            );
                            &mut stack |> ArrayList.push_back(:List list);
                        ) else if Char.is_whitespace(c) then (
                            maybe_push_atom(i);
                        );
                    );
                    maybe_push_atom(s |> RcStr.length);
                )
                | :Interpolated ref interpolated_expr => (
                    &mut stack |> ArrayList.push_back(:Interpolated interpolated_expr);
                )
            )
        );
        if &parens_stack |> ArrayList.length != 0 then (
            error("unclosed parens remain", .span);
        );
        stack
    );
);
