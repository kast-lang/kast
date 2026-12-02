module:

const Path = String;

const join = (a :: Path, b :: Path) -> Path => (
    StringMod.concat(a, StringMod.concat("/", b))
);

const dirname = (path :: Path) -> Path => (
    let last_slash = StringMod.last_index_of(path, '/');
    if last_slash == -1 then (
        "."
    ) else (
        StringMod.substring(path, 0, last_slash)
    )
);
