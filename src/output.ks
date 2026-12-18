use (import "./rc_str.ks").*;
use std.rc.Rc;
use std.sync.Mutex;

module:

const OutputSync = newtype {
    .inner :: Rc.t[Mutex.t[OutputUnsync]],
};

const OutputUnsync = newtype {
    .color :: Bool,
    .write :: &str -> (),
    .inc_indentation :: () -> (),
    .dec_indentation :: () -> (),
    .flush :: () -> (),
};

const Output = @context OutputSync;
const LockedOutput = @context type (&OutputUnsync);

const Stdout = @context OutputSync;
const Stderr = @context OutputSync;

# TODO drop trait
const Output_drop = (output :: OutputSync) => (
    Mutex.drop(output.inner^);
);

const lock_output = [T] (f :: () -> T) -> T => (
    let lock = Mutex.lock(&(@current Output).inner^);
    @defer Mutex.unlock(lock);
    with LockedOutput = &lock.value^;
    f()
);

const locked_output = (
    module:

    const inc_indentation = () => (
        (@current LockedOutput)^.inc_indentation();
    );

    const dec_indentation = () => (
        (@current LockedOutput)^.dec_indentation();
    );

    const write_str = (s :: &str) => (
        (@current LockedOutput)^.write(s);
    );

    const formatter = () -> std.fmt.Formatter => {
        .write_str,
    };

    const write_fmt = (args :: std.Ast) -> std.Ast => `(
        std.fmt.write!(&mut formatter(), $args)
    );

    const write = (s :: &RcStr) => (
        write_str(RcStr.as_str(s));
    );

    const write_escaped = (s :: &RcStr) => (
        let escaped = String.escape(s |> RcStr.as_str);
        write_str(&escaped |> as_str);
    );

    const write_escaped_contents = (s :: &RcStr, .delimiter :: &RcStr) => (
        let escaped = String.escape_contents(
            s |> RcStr.as_str,
            .delimiter = delimiter |> RcStr.as_str,
        );
        write_str(&escaped |> as_str);
    );

    const flush = () => (
        (@current LockedOutput)^.flush();
    );
);

const new_std_output = (
    .write :: &str -> (),
    .flush :: () -> (),
    .color :: Bool,
) -> OutputSync => (
    let indentation_string = if color then "│  " else "    ";
    new_output(.write, .flush, .indentation_string, .color)
);

const output_to_string = (f :: () -> ()) -> String => (
    let mut result = std.StringBuilder.new();
    with Output = new_output(
        .write = s => (
            &mut result |> std.StringBuilder.add_str(s);
        ),
        .flush = () => (),
        .indentation_string = "    ",
        .color = false,
    );
    @defer Output_drop(@current Output);
    lock_output(f);
    result |> std.StringBuilder.into_string
);

const new_output = (
    .write :: &str -> (),
    .flush :: () -> (),
    .indentation_string :: &str,
    .color :: Bool,
) -> OutputSync => (
    let indentation_string = String.from_str(indentation_string);
    let indentation = std.rc.Rc.new(0);
    let mut started_line = false;
    let write = @move mut s => (
        loop (
            if s == "" then break;
            let i = s |> String.index_of('\n');
            if not started_line and i != 0 then (
                if indentation^ != 0 then (
                    if (@current LockedOutput)^.color then (
                        write("\x1b[");
                        write(ansi.Mode.open_code(:Dim));
                        write("m");
                    );
                    for _ in 0..indentation^ do (
                        write(&indentation_string |> as_str);
                    );
                    if (@current LockedOutput)^.color then (
                        write("\x1b[");
                        write(ansi.Mode.close_code(:Dim));
                        write("m");
                    );
                );
            );
            if i < 0 then (
                write(s);
                started_line = true;
                break;
            );
            let i = i + 1;
            write(s |> String.substring(0, i));
            s = s |> String.substring(i, String.length(s) - i);
            started_line = false;
        );
    );
    let unsync = {
        .color,
        .inc_indentation = @move () => (
            indentation^ += 1;
        ),
        .dec_indentation = @move () => (
            indentation^ -= 1;
        ),
        .write,
        .flush,
    };
    { .inner = Rc.new(Mutex.new(unsync)) }
);

const ansi = (
    module:

    const Mode = newtype (
        | :Bold
        | :Dim
        | :Italic
        | :Under
        | :Blink
        | :Strike
        | :Black
        | :Red
        | :Green
        | :Yellow
        | :Blue
        | :Magenta
        | :Cyan
        | :White
        | :Gray
        | :BlackBg
        | :RedBg
        | :GreenBg
        | :YellowBg
        | :BlueBg
        | :MagentaBg
        | :CyanBg
        | :WhiteBg
        | :GrayBg
    );

    impl Mode as module = (
        module:

        const open_code = (self :: Mode) -> &str => match self with (
            | :Bold => "1"
            | :Dim => "2"
            | :Italic => "3"
            | :Under => "4"
            | :Blink => "5"
            | :Strike => "9"
            | :Black => "30"
            | :Red => "31"
            | :Green => "32"
            | :Yellow => "33"
            | :Blue => "34"
            | :Magenta => "35"
            | :Cyan => "36"
            | :White => "37"
            | :Gray => "90"
            | :BlackBg => "40"
            | :RedBg => "41"
            | :GreenBg => "42"
            | :YellowBg => "43"
            | :BlueBg => "44"
            | :MagentaBg => "45"
            | :CyanBg => "46"
            | :WhiteBg => "47"
            | :GrayBg => "100"
        );

        const close_code = (self :: Mode) -> &str => match self with (
            | :Bold => "22"
            | :Dim => "22"
            | :Italic => "23"
            | :Under => "24"
            | :Blink => "25"
            | :Strike => "29"
            | :Black => "39"
            | :Red => "39"
            | :Green => "39"
            | :Yellow => "39"
            | :Blue => "39"
            | :Magenta => "39"
            | :Cyan => "39"
            | :White => "39"
            | :Gray => "39"
            | :BlackBg => "49"
            | :RedBg => "49"
            | :GreenBg => "49"
            | :YellowBg => "49"
            | :BlueBg => "49"
            | :MagentaBg => "49"
            | :CyanBg => "49"
            | :WhiteBg => "49"
            | :GrayBg => "49"
        );
    );

    const write_code = (code :: &str) => (
        let output = @current LockedOutput;
        if output^.color then (
            output^.write("\x1b[");
            output^.write(code);
            # if multiple code can separate with ";"
            output^.write("m");
        );
    );

    const open = (mode :: Mode) => (
        write_code(mode |> Mode.open_code);
    );

    const close = (mode :: Mode) => (
        write_code(mode |> Mode.close_code);
    );

    const with_mode = (mode :: Mode, f :: () -> ()) => (
        open(mode);
        f();
        close(mode);
    );
);
