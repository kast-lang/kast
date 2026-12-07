module:

const Path = String;

const join = (a :: Path, b :: Path) -> Path => (
    String.concat(a, String.concat("/", b))
);

const dirname = (path :: Path) -> Path => (
    match String.last_index_of(path, '/') with (
        | :None => "."
        | :Some last_slash => (
            String.substring(path, 0, last_slash)
        )
    )
);
