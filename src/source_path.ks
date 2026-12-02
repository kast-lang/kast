use (import "../deps/uri/src/lib.ks").*;
use (import "./output.ks").*;
use (import "./rc_str.ks").*;
use std.rc.Rc;

module:

const SourcePath = newtype (
    | :Stdin
    | :Uri Rc.t[Uri]
    | :Special RcStr
);

impl SourcePath as std.fmt.Display = {
    .display = (self, fmt) => match self^ with (
        | :Stdin => (
            std.fmt.write!(fmt, "<stdin>");
        )
        | :Uri uri => if &uri^.scheme |> String.as_str == "file" then (
            # TODO relative to cwd?
            fmt^.write_str(&uri^.path |> String.as_str);
        ) else (
            fmt^.write_str(&Uri.to_string(&uri^) |> String.as_str);
        )
        | :Special ref name => (
            std.fmt.write!(fmt, "\(name^)");
        )
    ),
};

impl SourcePath as module = (
    module:

    const parse_and_resolve_impl = (
        s :: &str,
        .base :: Option.t[type (&SourcePath)],
    ) -> SourcePath => (
        let mut uri :: Uri = String.parse(s);
        if base is :Some &(:Uri ref base) then (
            uri = Uri.resolve(&uri, .base = &base^^);
        );
        if &uri.scheme |> String.as_str == "kast" then (
            let mut kast_path = match std.sys.get_env("KAST_PATH") with (
                | :Some kast_path => kast_path
                | :None => (
                    let exe_path = std.sys.get_executable_path();
                    let package_path = &exe_path
                        |> as_str
                        |> std.path.dirname
                        |> std.path.dirname;
                    format!("\(package_path)/kast_path")
                )
            );
            # ensure kast_path ends with /
            if &kast_path |> as_str |> String.last_index_of('/') != (&kast_path |> as_str |> String.length) - 1 then (
                kast_path = format!("\(kast_path)/");
            );
            uri.scheme = String.from_str("");
            uri = Uri.resolve(
                &uri,
                .base = &Uri.spec_path("file", &kast_path |> String.as_str),
            );
        ) else if &uri.scheme |> String.as_str == "" then (
            uri.scheme = String.from_str("file");
        );
        :Uri Rc.new(uri)
    );

    const parse_and_resolve = (
        s :: &str,
        .base :: &SourcePath,
    ) -> SourcePath => (
        parse_and_resolve_impl(s, .base = :Some base)
    );

    const parse = (s :: &str) -> SourcePath => (
        parse_and_resolve_impl(s, .base = :None)
    );

    const file = (path :: &str) -> SourcePath => (
        :Uri Rc.new(
            # TODO resolve to absolute
            Uri.spec_path("file", path)
        )
    );

    const file_path = (path :: &SourcePath) -> Option.t[&str] => (
        match path^ with (
            | :Uri uri => (
                if &uri^.scheme |> String.as_str == "file" then (
                    :Some (&uri^.path |> String.as_str)
                ) else (
                    :None
                )
            )
            | _ => :None
        )
    );

    const print = (self :: &SourcePath) => (
        locked_output.write_str(&format!("\(self^)") |> as_str);
    );
);
