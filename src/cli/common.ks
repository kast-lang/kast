module:

use (import "../log.ks").*;
use (import "../diagnostic.ks").*;
use (import "../token_stream.ks").*;
use (import "../source.ks").*;
use (import "../source_path.ks").*;
use (import "../lexer/_lib.ks").*;
use (import "../syntax_parser.ks").*;
use (import "../syntax_ruleset.ks").*;
use (import "../parser.ks").*;
use (import "../hir/_lib.ks").*;
use (import "../compiler/_lib.ks").*;
use (import "../interpreter/_lib.ks").*;
use (import "../backend/wasm/_lib.ks").*;
use std.rc.Rc;

const Common = (
    module:

    const Syntax = newtype {
        .ruleset :: String,
        .ext :: Option.t[String],
    };

    const path_arg_for_syntax = (path :: &str, .@"syntax" :: Option.t[type (&Syntax)]) -> String => (
        let ext = match @"syntax" with (
            | :None => :Some "ks"
            | :Some s => &s^.ext |> Option.as_ref |> Option.map(as_str)
        );
        path_arg(path, .ext)
    );

    const path_arg = (path :: &str, .ext :: Option.t[&str]) -> String => (
        let fail = () => (
            let mut message = String.from_str("Expected a path");
            if ext is :Some ext then (
                message = format!("\(message) with .\(ext) extension");
            );
            message = format!("\(message), got \(String.escape(path))");
            Diagnostic.abort(&message |> as_str)
        );
        if String.length(path) == 0 then fail();
        if path |> String.at(0) == '-' then fail();
        let last_dot = path |> String.last_index_of('.');
        if last_dot < 0 then fail();
        let actual_ext = path |> String.substring_from(last_dot + 1);
        if ext is :Some ext then (
            if actual_ext != ext then fail();
        );
        String.from_str(path)
    );

    const Args = (
        module:

        const ColorMode = newtype (
            | :Auto
            | :Always
            | :Never
        );

        const t = newtype {
            .output_mode :: (
                | :None
                | :Human
                | :Json
            ),
            .stop_on_error :: Bool,
            .color :: ColorMode,
            .min_log_level :: Log.Level,
        };

        const default = () -> Args.t => {
            .output_mode = :Human,
            .stop_on_error = true,
            .color = :Auto,
            .min_log_level = :Info,
        };

        const parse_arg = (
            args :: &mut Args.t,
            arg_idx :: &mut Int32,
        ) => with_return (
            let arg = std.sys.argv_at(arg_idx^);
            if arg == "--output-mode" then (
                let mode = std.sys.argv_at(arg_idx^ + 1);
                let mode = if mode == "human" then (
                    :Human
                ) else if mode == "none" then (
                    :None
                ) else if mode == "json" then (
                    :Json
                ) else (
                    Diagnostic.abort(&format!("Unknown output mode \(String.escape(mode))") |> as_str)
                );
                args^.output_mode = mode;
                arg_idx^ += 2;
                return;
            );
            if arg == "--continue-on-error" then (
                args^.stop_on_error = false;
                arg_idx^ += 1;
                return;
            );
            if arg == "--log" then (
                let value = std.sys.argv_at(arg_idx^ + 1);
                args^.min_log_level = if value == "info" then (
                    :Info
                ) else if value == "debug" then (
                    :Debug
                ) else if value == "trace" then (
                    :Trace
                ) else (
                    Diagnostic.abort("Unexpected value for --log. Use info/debug/trace")
                );
                arg_idx^ += 2;
                return;
            );
            if arg == "--color" then (
                let value = std.sys.argv_at(arg_idx^ + 1);
                args^.color = if value == "always" then (
                    :Always
                ) else if value == "never" then (
                    :Never
                ) else if value == "auto" then (
                    :Auto
                ) else (
                    Diagnostic.abort("Unexpected value for --color. Use always/never/auto")
                );
                arg_idx^ += 2;
                return;
            );
            Diagnostic.abort(&format!("Unexpected arg \(arg)") |> as_str);
        );
    );

    const output_color = (isatty :: Bool, color :: Args.ColorMode) -> Bool => (
        match color with (
            | :Always => true
            | :Never => false
            | :Auto => isatty
        )
    );

    const default_syntax_ruleset = () -> SyntaxRuleset.t => (
        let ruleset_path = "kast:std/syntax.ks";
        let mut lexer = Lexer.new(Source.read(&SourcePath.parse(ruleset_path)));
        let mut token_stream = TokenStream.from_fn(() => Lexer.next(&mut lexer));
        SyntaxParser.parse_syntax_ruleset(&mut token_stream)
    );

    const with_compiler_interpreter = [R] (f :: () -> R) -> R => (
        let ruleset = default_syntax_ruleset();
        let {
            .fns = compiler_fns,
            .state = mut compiler_state,
            .scope,
        } = Compiler.init();
        with Compiler.SyntaxRulesetContext = &ruleset;
        with Compiler.FnsContext = compiler_fns;
        with Compiler.StateContext = compiler_state;
        with Compiler.Scope.Context = scope;
        with Compiler.InMut = false;
        let {
            .fns = interpreter_fns,
            .state = interpreter_state,
            .scope,
        } = Interpreter.init();
        with Interpreter.CompilerFnsContext = {
            .Scope = {
                .lookup = (scope, ...args) => (
                    with Compiler.Scope.Context = scope^;
                    compiler_fns.scope_lookup(...args)
                ),
            },
        };
        with Interpreter.FnsContext = interpreter_fns;
        with Interpreter.StateContext = interpreter_state;
        with Interpreter.Scope.Context = scope;
        with wasm.Engine.Context = wasm.Engine.new();
        (
            # Prelude
            let prelude_path = "kast:std/implicit_prelude.ks";
            let source = Source.read(&SourcePath.parse(prelude_path));
            let mut lexer = Lexer.new(source);
            let mut token_stream = TokenStream.from_fn(() => Lexer.next(&mut lexer));
            let parsed = Parser.parse(
                .ruleset = &ruleset,
                .entire_source_span = Source.entire_span(&source),
                .path = source.path,
                .token_stream = &mut token_stream,
            );
            Compiler.compile[Expr](&parsed.ast, .expected_ty = :None);
        );
        f()
    );
);
