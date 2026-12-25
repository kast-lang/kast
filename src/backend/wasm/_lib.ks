use (import "./_common.ks").*;
use (import "./sexpr.ks").*;
use (import "./instruction.ks").*;

module:

const wasm = (
    module:

    const Engine = newtype {
        .engine :: wasmtime.Engine,
        .store :: wasmtime.Store,
        .context :: wasmtime.Context,
        .linker :: wasmtime.Linker,
    };

    impl Engine as module = (
        module:

        const new = () => (
            let mut config = wasmtime.Config.new();
            let engine = wasmtime.Engine.new(config);
            let store = wasmtime.Store.new(&engine);
            let context = wasmtime.Store.context(&store);
            let linker = wasmtime.Linker.new(&engine);
            {
                .engine,
                .store,
                .context,
                .linker,
            }
        );

        const Context = @context Engine;
    );

    const Ptr = Int32;

    const ContextT = newtype {
    };

    impl ContextT as module = (
        module:

        const new = () -> ContextT => {
        };
    );

    const Context = @context ContextT;

    const ExportRef = newtype {
        .name :: RcStr,
    };

    const ValueInsideEngine = newtype {
        .ptr :: Ptr,
        .extern :: Option.t[wasmtime.Extern],
    };

    const Local = newtype {
        .first_index :: UInt32,
        .amount :: UInt32,
    };

    impl Local as module = (
        module:

        const new = (ty :: &Ty, .span :: Span) -> Local => (
            let ty_shape = ty |> Ty.ensure_inferred_or(() => (
                Diagnostic.report_and_unwind({
                    .severity = :Error,
                    .source = :Compiler,
                    .message = () => (
                        locked_output.write_str(
                            "Can't compile uninferred types to wasm, got "
                        );
                        Ty.print(ty);
                    ),
                    .span,
                    .related = ArrayList.new(),
                })
            ));
            let amount = match ty_shape^ with (
                | :Unit => 0
                | :Char => 1
                | :Bool => 1
                | :Int _ => 1
                | :Float _ => 1
                | _ => (
                    Diagnostic.report_and_unwind({
                        .severity = :Error,
                        .source = :Compiler,
                        .message = () => (
                            locked_output.write_str("Can't compile type ");
                            Ty.print(ty);
                            locked_output.write_str(" to wasm");
                        ),
                        .related = ArrayList.new(),
                        .span,
                    })
                )
            );
            let first_index = (@current FnContext).next_local_index;
            (@current FnContext).next_local_index += amount;
            { .first_index, .amount }
        );

        const get = (self :: &Local) => (
            for i in self^.first_index..self^.first_index + self^.amount do (
                compile_instruction(:LocalGet i);
            );
        );
    );

    const FnContext = @context newtype {
        .next_local_index :: UInt32,
        .locals :: OrdMap.t[Id, Local],
        .instructions :: ArrayList.t[Instruction],
    };

    const compile_instruction = (instruction :: Instruction) with FnContext => (
        &mut (@current FnContext).instructions
            |> ArrayList.push_back(instruction);
    );

    const compile_instructions = (
        exprs :: ArrayList.t[Sexpr],
        .start :: Int32,
        .span :: Span,
    ) => (
        let mut i = start;
        while i < &exprs |> ArrayList.length do (
            match exprs.[i] with (
                | :Atom _ => (
                    Instruction.parse(&exprs, &mut i, .span)
                        |> compile_instruction
                )
                | :List folded => (
                    i += 1;
                    let mut first_length = 0;
                    let first = Instruction.parse(&folded, &mut first_length, .span);
                    compile_instructions(folded, .start = first_length, .span);
                    compile_instruction(first);
                )
                | :Interpolated expr => (
                    i += 1;
                    compile_expr(expr)
                )
            );
        );
    );

    const CompiledPlace = newtype (
        | :Local Local
    );

    const compile_place_expr = (expr :: &PlaceExpr) -> CompiledPlace => (
        let span = expr^^.span;
        match expr^^.shape with (
            | :Scope ref scoped => compile_place_expr(scoped)
            | :Binding ref binding => (
                match &(@current FnContext).locals |> OrdMap.get(&binding^^.id) with (
                    | :Some &local => :Local local
                    | :None => (
                        Diagnostic.report_and_unwind({
                            .severity = :Error,
                            .source = :Internal,
                            .message = () => (
                                locked_output.write_str(
                                    "Failed to find local for the binding"
                                );
                            ),
                            .related = ArrayList.new(),
                            .span,
                        })
                    )
                )
            )
            | _ => (
                Diagnostic.report_and_unwind({
                    .severity = :Error,
                    .source = :Compiler,
                    .message = () => (
                        locked_output.write_str("TODO compile to wasm this place expr");
                    ),
                    .related = ArrayList.new(),
                    .span,
                })
            )
        )
    );

    ---
    add instructions to evaluate expr, adding result to the stack
    ---
    const compile_expr = (expr :: &Expr) => (
        let span = expr^^.span;
        match expr^^.shape with (
            | :Read ref place_expr => (
                match compile_place_expr(place_expr) with (
                    | :Local ref local => (
                        Local.get(local)
                    )
                )
            )
            | :Scope ref scoped_expr => (
                compile_expr(scoped_expr);
            )
            | :Native ref native_expr => (
                Sexpr.parse(native_expr, .span)
                    |> compile_instructions(.start = 0, .span);
            )
            | _ => (
                Diagnostic.report_and_unwind({
                    .severity = :Error,
                    .source = :Compiler,
                    .message = () => (
                        locked_output.write_str("TODO compile to wasm this expr");
                    ),
                    .related = ArrayList.new(),
                    .span,
                })
            )
        )
    );

    const pattern_match = (pattern :: &Pattern, place :: CompiledPlace) => (
        let span = pattern^^.span;
        match pattern^^.shape with (
            | :Placeholder => ()
            | :Binding ref binding => (
                let fc = &mut (@current FnContext);
                -- TODO actually add instructions to assign
                let local = Local.new(&binding^^.ty, .span = binding^^.span);
                &mut fc^.locals |> OrdMap.add(binding^^.id, local);
            )
            | _ => (
                Diagnostic.report_and_unwind({
                    .severity = :Error,
                    .source = :Compiler,
                    .message = () => (
                        locked_output.write_str("TODO wasm pattern match");
                    ),
                    .related = ArrayList.new(),
                    .span,
                })
            )
        );
    );

    const compile_fn = (
        f :: &Fn,
        .span :: Span,
    ) -> ExportRef => (
        let body :: &Expr = Lazy.force(&f^^.body, .span);
        with FnContext = {
            .next_local_index = 0,
            .locals = OrdMap.new(),
            .instructions = ArrayList.new(),
        };

        -- TODO iter stable order
        for { _member, pattern } in &f^^.args^.tuple |> Tuple.iter do (
            let arg :: Local = Local.new(&pattern^^.ty, .span = pattern^^.span);
            pattern_match(pattern, :Local arg);
        );

        compile_expr(body);
        dbg.print(@current FnContext);
        panic("todo")
    );

    const compile_value = (
        value :: Value,
        .span :: Span,
    ) -> ExportRef with Context => (
        let value_shape = &value |> Value.ensure_inferred_or(() => (
            Diagnostic.report_and_unwind({
                .severity = :Error,
                .source = :Compiler,
                .message = () => (
                    locked_output.write_str(
                        "Can't compile uninferred values to wasm, got "
                    );
                    Value.print(&value);
                ),
                .span,
                .related = ArrayList.new(),
            })
        ));
        match value_shape^ with (
            | :Fn ref f => compile_fn(f, .span)
            | _ => (
                Diagnostic.report_and_unwind({
                    .severity = :Error,
                    .source = :Compiler,
                    .message = () => (
                        locked_output.write_str("Can't compile ");
                        Value.print(&value);
                    ),
                    .related = ArrayList.new(),
                    .span,
                })
            )
        )
    );

    const add_to_engine = () with (Context, Engine.Context) => ();

    const get_from_engine = (
        reference :: &ExportRef,
    ) -> ValueInsideEngine with Engine.Context => (
        panic("TODO")
    );
);
