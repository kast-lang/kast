use (import "./output.ks").*;

module:

const Id = newtype {
    .raw :: Int32,
};

const IdGen = newtype {
    .next_id :: Int32,
};

impl IdGen as module = (
    module:

    const new = () -> IdGen => {
        .next_id = 0,
    };
);

const IdGenCtx = @context IdGen;

impl Id as std.cmp.Ord = {
    .compare = (a, b) => (
        std.cmp.compare(&a^.raw, &b^.raw)
    ),
};

impl Id as std.String.ToString = {
    .to_string = self => format!("#\(self.raw)"),
};

impl Id as module = (
    module:

    const gen = () -> Id => (
        let next_id = &mut (@current IdGenCtx).next_id;
        let raw = next_id^;
        next_id^ += 1;
        { .raw }
    );

    const print = (self :: &Id) => (
        locked_output.write_str(&to_string(self^.raw) |> as_str);
    );

    const compare = (a :: &Id, b :: &Id) -> std.cmp.Ordering => (
        std.cmp.compare(a, b)
    );
);
