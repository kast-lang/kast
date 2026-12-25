use (import "./_common.ks").*;
use (import "./sexpr.ks").*;

module:

const Instruction = newtype (
    | :I32Add
    | :I32Const Int32
    | :LocalGet UInt32
);

impl Instruction as module = (
    module:

    const parse = (
        list :: &ArrayList.t[Sexpr],
        i :: &mut Int32,
        .span :: Span,
    ) -> Instruction => with_return (
        let check_length = (message) => (
            if i^ >= list |> ArrayList.length then (
                error(message, .span);
            );
        );
        let i32 = () -> Int32 => (
            check_length("expected i32");
            match list^.[i^] with (
                | :Atom ref s => (
                    i^ += 1;
                    String.parse(s |> RcStr.as_str)
                )
                | _ => error("expected i32", .span)
            )
        );
        check_length("expected instruction");
        match list^.[i^] with (
            | :Atom ref s => (
                let s = s |> RcStr.as_str;
                i^ += 1;
                if s == "i32.add" then (
                    return :I32Add;
                );
                if s == "i32.const" then (
                    return :I32Const i32();
                );
                error(&format!("unknown instruction \(s)") |> as_str, .span)
            )
            | _ => error("expected instruction", .span)
        )
    );
);
