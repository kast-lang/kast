use (import "./position.ks").*;
use (import "./rc_str.ks").*;

module:

const Reader = newtype {
    .contents :: RcStr,
    .position :: Position,
};

impl Reader as module = (
    module:

    const new = (contents :: RcStr) -> Reader => {
        .contents,
        .position = Position.beginning(),
    };

    const prev = (reader :: &Reader) -> Option.t[Char] => (
        if reader^.position.string_encoding_index == 0 then (
            :None
        ) else (
            :Some (&reader^.contents |> RcStr.at(reader^.position.string_encoding_index - 1))
        )
    );

    const peek = (reader :: &Reader) -> Option.t[Char] => (
        if reader^.position.string_encoding_index < &reader^.contents |> RcStr.length then (
            :Some (&reader^.contents |> RcStr.at(reader^.position.string_encoding_index))
        ) else (
            :None
        )
    );

    const peek2 = (reader :: &Reader) -> Option.t[Char] => with_return (
        for { i, c } in (
            &(&reader^.contents
                |> RcStr.substring_from(reader^.position.string_encoding_index))
                |> RcStr.iteri
        ) do (
            if i == 1 then return :Some c;
        );
        :None
    );

    const peek3 = (reader :: &Reader) -> Option.t[Char] => with_return (
        for { i, c } in (
            &(&reader^.contents
                |> RcStr.substring_from(reader^.position.string_encoding_index))
                |> RcStr.iteri
        ) do (
            if i == 2 then return :Some c;
        );
        :None
    );

    const advance = (reader :: &mut Reader) => (
        let c = peek(&reader^) |> Option.unwrap;
        &mut reader^.position |> Position.advance(c);
    );

    const read_while = (reader :: &mut Reader, f :: Char -> Bool) -> RcStr => (
        let start = reader^.position.string_encoding_index;
        while peek(&reader^) is :Some c do (
            if not f(c) then break;
            advance(reader);
        );
        let end = reader^.position.string_encoding_index;
        &reader^.contents |> RcStr.substring(start, end - start)
    );
);
