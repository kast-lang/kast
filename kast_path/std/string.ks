const Char :: Type = @native "type Char";
const String :: Type = @native "type String";
const StringSlice :: Type = @native "type &str";

const StringMod = (
    module:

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
);
