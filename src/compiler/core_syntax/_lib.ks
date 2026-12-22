use (import "./_common.ks").*;

const super = @current_scope;

module:

const CoreSyntax = (
    module:

    const t = super.CoreSyntax;

    const Map = type (OrdMap.t[&str, CoreSyntax.t]);

    const add = (map :: &mut Map, item :: t) => (
        map |> OrdMap.add(item.name, item);
    );

    const init = () -> CoreSyntax.Map => (
        let mut map = OrdMap.new();
        add(&mut map, import "./assign.ks");
        add(&mut map, import "./let.ks");
        add(&mut map, import "./type_ascribe.ks");
        add(&mut map, import "./type.ks");
        add(&mut map, import "./native.ks");
        add(&mut map, import "./stmt.ks");
        add(&mut map, import "./then.ks");
        add(&mut map, import "./const.ks");
        add(&mut map, import "./fn_type.ks");
        add(&mut map, (import "./fn.ks").compile_fn);
        add(&mut map, import "./apply.ks");
        add(&mut map, import "./quote.ks");
        add(&mut map, import "./scope.ks");
        add(&mut map, import "./impl_syntax.ks");
        add(&mut map, import "./mut.ks");
        add(&mut map, import "./field.ks");
        add(&mut map, import "./if.ks");
        add(&mut map, import "./typeof.ks");
        add(&mut map, import "./loop.ks");
        add(&mut map, import "./unwindable.ks");
        add(&mut map, import "./unwind.ks");
        add(&mut map, import "./placeholder.ks");
        add(&mut map, import "./opaque.ks");
        add(&mut map, import "./unsafe_cast.ks");
        add(&mut map, import "./record.ks");
        add(&mut map, import "./template.ks");
        add(&mut map, import "./instantiate_template.ks");
        add(&mut map, import "./include.ks");
        add(&mut map, import "./comptime_eval.ks");
        add(&mut map, import "./__FILE__.ks");
        add(&mut map, import "./deref.ks");
        add(&mut map, import "./oneof.ks");
        let refs = import "./refs.ks";
        add(&mut map, refs.immutable);
        add(&mut map, refs.mutable);
        let variant = import "./variant.ks";
        add(&mut map, variant.with_data);
        add(&mut map, variant.without_data);
        add(&mut map, import "./match.ks");
        add(&mut map, (import "./module.ks").core_syntax);
        add(&mut map, import "./impl_as_module.ks");
        add(&mut map, import "./by_ref.ks");
        add(&mut map, import "./current_compiler_scope.ks");
        add(&mut map, import "./include_ast.ks");
        map
    );
);
