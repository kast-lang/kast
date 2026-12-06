module:

const Path = String;

const join = (a :: Path, b :: Path) -> Path => (
    String.concat(a, String.concat("/", b))
);

const dirname = (path :: Path) -> Path => (
    let last_slash = String.last_index_of(path, '/');
    if last_slash == -1 then (
        "."
    ) else (
        String.substring(path, 0, last_slash)
    )
);
