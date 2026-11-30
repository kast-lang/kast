use (import "src/tuple.ks").*;
use (import "src/rc_str.ks").*;
use (import "src/output.ks").*;

let mut tuple = Tuple.new();
&mut tuple |> Tuple.add_unnamed(1);
&mut tuple |> Tuple.add_unnamed(2);
&mut tuple |> Tuple.add_named(RcStr.allocate("name"), 3);

with Output = new_std_output(
    .write = std.io.stdout.write,
    .flush = () => @native "fflush(stdout)",
    .color = true,
);

lock_output(() => (
    Tuple.print(
        &tuple,
        .open = "",
        .delimiter = ",",
        .before_field_name = ".",
        .after_field_name = " = ",
        .print_value = x => (
            locked_output.write_str(&to_string(x^) |> as_str);
        ),
        .close = "",
        .trailing_delimiter = false,
        .multiline = true,
    );
));
