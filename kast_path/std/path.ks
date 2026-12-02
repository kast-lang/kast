module:

const dirname = (path :: String) -> String => (
    let last_slash = StringMod.last_index_of(path, '/');
    if last_slash == -1 then (
        "."
    ) else (
        StringMod.substring(path, 0, last_slash)
    )
);
