module:

use (import "../../hir/_lib.ks").*;
use (import "../../diagnostic.ks").*;
use (import "../../span.ks").*;
use (import "../../output.ks").*;
use (import "../../rc_str.ks").*;
use (import "../../lazy.ks").*;
use (import "../../id.ks").*;
use (import "../../tuple.ks").*;
use (import "../../log.ks").*;
const wasmtime = import "../../wasmtime/_lib.ks";
use std.collections.OrdMap;

const error = [T] (message :: &str, .span :: Span) -> T => (
    Diagnostic.report_and_unwind({
        .severity = :Error,
        .source = :Compiler,
        .message = () => (
            locked_output.write_str(message);
        ),
        .related = ArrayList.new(),
        .span,
    })
);
