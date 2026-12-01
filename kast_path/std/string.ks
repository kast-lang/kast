const Char :: Type = @native "type Char";
const String :: Type = @native "type String";
const StringSlice :: Type = @native "type &str";

const StringMod = (
    module:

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

    const iteri = (s :: String) -> iter.Iterable[type { Int, Char }] => (
        (@native "String.iteri" :: _ -> _)(s)
    );

    const parse = [T] (s :: String) -> T => (
        (@native "parse" :: String -> T)(s)
    );

    const split = (
        s :: String,
        split_on :: Char,
    ) -> iter.Iterable[String] => {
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
);
