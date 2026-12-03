use (import "./common.ks").*;
use (import "./generic_repl.ks").*;

use (import "../output.ks").*;
use (import "../diagnostic.ks").*;
use (import "../hir/_lib.ks").*;
use (import "../compiler/_lib.ks").*;
use (import "../interpreter/_lib.ks").*;

const super = @current_scope;

module:

const Repl = (
    module:

    use super.Repl.*;

    const run = (common_args :: Common.Args.t, args :: Args.t) => (
        let ruleset = Common.default_syntax_ruleset();
        let eval = (line :: Line) => with_return (
            with Diagnostic.UnwindableHandler = {
                .unwind_on_error = () -> Never => (
                    return
                ),
            };
            with Diagnostic.HandlerContext = {
                .stop_on_error = false,
                .handle = diagnostic => (
                    Diagnostic.print_to_stderr(&diagnostic);
                ),
            };
            let expr = Compiler.compile[Expr](&line.parsed.ast, .expected_ty = :None);
            let value = Interpreter.eval(&expr);
            if &value |> Value.inferred_opt is :Some &(:Unit) then () else (
                lock_output(() => (
                    Value.print_with_ty(&value);
                    locked_output.write_str("\n");
                ));
            );
        );
        Common.with_compiler_interpreter(
            () => (
                for path in &args.paths |> ArrayList.iter do (
                    let source = Source.read(&SourcePath.parse(path |> as_str));
                    let mut lexer = Lexer.new(source);
                    let mut token_stream = TokenStream.from_fn(() => Lexer.next(&mut lexer));
                    let parsed = Parser.parse(
                        .ruleset = &ruleset,
                        .entire_source_span = Source.entire_span(&source),
                        .path = source.path,
                        .token_stream = &mut token_stream,
                    );
                    let compiled = Compiler.compile[Expr](&parsed.ast, .expected_ty = :None);
                    Interpreter.eval(&compiled);
                );
                run_with(.ruleset = &ruleset, .eval)
            ),
        );
    );
);
