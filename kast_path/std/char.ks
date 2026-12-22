const Char :: Type = @native "type Char";

impl Char as module (
    const is_whitespace = (c :: Char) -> Bool => (
        c == '\r' or c == '\n' or c == ' ' or c == '\t'
    );
    include_ast std.cmp.impl_native(`(Char));
);
