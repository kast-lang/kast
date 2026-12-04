const Char :: Type = @native "type Char";

const CharMod = (
    module:

    const is_whitespace = (c :: Char) -> Bool => (
        c == '\n' or c == ' ' or c == '\t'
    );
);
