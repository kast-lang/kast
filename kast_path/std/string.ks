const Char :: Type = @native "type Char";
const String :: Type = @native "type String";
const StringView :: Type = @native "type String";

const String_at = (s :: String, i :: Int) -> Char => (
    (@native "String.at" :: (String, Int) -> Char)(s, i)
);

const String_iteri = (s :: String) -> iter.Iterable[type { Int, Char }] => (
    (@native "String.iteri" :: _ -> _)(s)
);

const parse = [T] (s :: String) -> T => (
    (@native "parse" :: String -> T)(s)
);
