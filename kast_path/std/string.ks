const String :: Type = @native "type String";
const StringSlice :: Type = @native "type &str";

impl String as module (
    include_ast std.cmp.impl_native(`(String));

    const substring = (
        s :: String,
        offset :: Int,
        length :: Int,
    ) -> String => (
        (@native "String.substring" :: (_, _, _) -> _)(s, offset, length)
    );

    const length = (s :: String) -> Int => (
        (@native "String.length" :: String -> Int)(s)
    );

    const at = (s :: String, i :: Int) -> Char => (
        (@native "String.at" :: (String, Int) -> Char)(s, i)
    );

    const concat = (a :: String, b :: String) -> String => (
        (@native "String.concat" :: (_, _) -> _)(a, b)
    );

    const iteri = (s :: String) -> std.iter.Iterable[type { Int, Char }] => (
        (@native "String.iteri" :: _ -> _)(s)
    );

    const iteri_rev = (s :: String) -> std.iter.Iterable[type { Int, Char }] => (
        (@native "String.iteri_rev" :: _ -> _)(s)
    );

    const iter = (s :: String) -> std.iter.Iterable[Char] => {
        .iter = @move consumer => (
            for { i, c } in iteri(s) do (
                consumer(c);
            );
        ),
    };

    const iter_rev = (s :: String) -> std.iter.Iterable[Char] => {
        .iter = @move consumer => (
            for { i, c } in iteri_rev(s) do (
                consumer(c);
            );
        ),
    };

    const trim = (s :: String) -> String => with_return (
        let first_char = unwindable first_char (
            for { i, c } in iteri(s) do (
                if not Char.is_whitespace(c) then (
                    unwind first_char i;
                );
            );
            return ""
        );
        let last_char = unwindable last_char (
            for { i, c } in iteri_rev(s) do (
                if not Char.is_whitespace(c) then (
                    unwind last_char i;
                );
            );
            return ""
        );
        s |> substring(first_char, last_char - first_char + 1)
    );

    const index_of = (s :: String, c :: Char) -> Option[Int] => with_return (
        for { i, s_c } in iteri(s) do (
            if s_c == c then (
                return :Some i;
            );
        );
        :None
    );

    const index_of_str = (s :: String, pattern :: String) -> Option[Int] => with_return (
        for i in 0..length(s) - length(pattern) + 1 do (
            if substring(s, i, length(pattern)) == pattern then (
                return :Some i;
            );
        );
        :None
    );

    const last_index_of = (s :: String, c :: Char) -> Option[Int] => with_return (
        let mut result :: Option[Int] = :None;
        # TODO iteri_rev
        for { i, s_c } in iteri(s) do (
            if s_c == c then (
                result = :Some i;
            );
        );
        result
    );

    const to_string = [T] (value :: &T) -> String => (
        (@native "to_string" :: _ -> _)(value)
    );
    const to_string_repr = [T] (value :: &T) -> String => (
        (@native "to_string_repr" :: _ -> _)(value)
    );
    const parse = [T] (s :: String) -> T => (
        (@native "parse" :: _ -> _)(s)
    );

    const split = (
        s :: String,
        split_on :: Char,
    ) -> std.iter.Iterable[String] => {
        .iter = @move consumer => (
            let mut start = 0;
            let perform_split = i => (
                consumer(substring(s, start, i - start));
                start = i + 1;
            );
            for { i, c } in iteri(s) do (
                if c == split_on then (
                    perform_split(i);
                );
            );
            perform_split(length(s));
        ),
    };

    const split_str = (
        s :: String,
        split_on :: String,
    ) -> std.iter.Iterable[String] => {
        .iter = @move consumer => (
            let mut start = 0;
            let perform_split = i => (
                consumer(substring(s, start, i - start));
                start = i + length(split_on);
            );
            let mut i = 0;
            while i <= length(s) - length(split_on) do (
                if substring(s, i, length(split_on)) == split_on then (
                    perform_split(i);
                    i += length(split_on);
                ) else (
                    i += 1;
                );
            );
            perform_split(length(s));
        ),
    };

    const lines = (s :: String) -> std.iter.Iterable[String] => (
        split(s, '\n')
    );

    const substring_from = (
        s :: String,
        i :: Int,
    ) -> String => (
        substring(s, i, length(s) - i)
    );

    const split_once = (
        s :: String,
        c :: Char,
    ) -> Option[type { String, String }] => (
        index_of(s, c) |> Option.map(i => {
            substring(s, 0, i),
            # TODO +Char.encoding_len instead of +1
            substring_from(s, i + 1),
        })
    );

    const split_once_str = (
        s :: String,
        pattern :: String,
    ) -> Option[type { String, String }] => (
        index_of_str(s, pattern) |> Option.map(i => {
            substring(s, 0, i),
            substring_from(s, i + length(pattern)),
        })
    );

    const starts_with = (
        s :: String,
        prefix :: String,
    ) -> Bool => (
        length(s) >= length(prefix) and substring(s, 0, length(prefix)) == prefix
    );

    const strip_prefix = (
        s :: String,
        prefix :: String,
    ) -> Option[String] => (
        if s |> starts_with(prefix) then (
            :Some substring_from(s, length(prefix))
        ) else (
            :None
        )
    );

    const trim_prefix = (
        s :: String,
        prefix :: String,
    ) -> String => (
        match strip_prefix(s, prefix) with (
            | :None => s
            | :Some suffix => suffix
        )
    );

    const reverse = (s :: String) -> String => (
        let mut result = "";
        for c in iter_rev(s) do (
            result = concat(result, to_string(&c));
        );
        result
    );
);
