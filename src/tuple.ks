use (import "./output.ks").*;
use (import "./rc_str.ks").*;
use (import "./util.ks").*;
use std.collections.OrdMap;
use std.Ast;

module:

const Tuple = (
    module:

    const t = [T] newtype {
        .unnamed :: ArrayList.t[T],
        .named :: OrdMap.t[RcStr, T],
        .name_order :: ArrayList.t[RcStr],
    };

    const new = [T] () -> Tuple.t[T] => {
        .unnamed = ArrayList.new(),
        .named = OrdMap.new(),
        .name_order = ArrayList.new(),
    };

    const Member = newtype (
        | :Index Int32
        | :Name RcStr
    );

    impl Member as module = (
        module:

        const index = (self :: Member) -> Option.t[Int32] => (
            match self with (
                | :Index i => :Some i
                | :Name _ => :None
            )
        );

        const name = (self :: Member) -> Option.t[RcStr] => (
            match self with (
                | :Index _ => :None
                | :Name name => :Some name
            )
        );

        const print = (self :: &Member) => (
            match self^ with (
                | :Index i => (
                    locked_output.write_str(&to_string(i) |> as_str);
                )
                | :Name ref name => (
                    locked_output.write(name);
                )
            );
        );
    );

    const unnamed_length = [T] (self :: &Tuple.t[T]) -> Int32 => (
        &self^.unnamed |> ArrayList.length
    );
    const named_length = [T] (self :: &Tuple.t[T]) -> Int32 => (
        &self^.name_order |> ArrayList.length
    );

    const length = [T] (self :: &Tuple.t[T]) -> Int32 => (
        (&self^.unnamed |> ArrayList.length)
        + (&self^.name_order |> ArrayList.length)
    );

    const get = [T] (
        self :: &Tuple.t[T],
        member :: Member,
    ) -> &T => (
        match member with (
            | :Index i => get_unnamed(self, i)
            | :Name name => get_named(self, &name)
        )
    );

    const get_unnamed = [T] (
        self :: &Tuple.t[T],
        idx :: Int32,
    ) -> &T => (
        if 0 <= idx and idx < ArrayList.length(&self^.unnamed) then (
            ArrayList.at(&self^.unnamed, idx)
        ) else (
            panic("tuple idx out of range")
        )
    );

    const get_named = [T] (
        self :: &Tuple.t[T],
        name :: &RcStr,
    ) -> &T => (
        match &self^.named |> OrdMap.get(name) with (
            | :Some value => value
            | :None => panic_fmt!("tuple doesnt have field \(String.escape(name |> RcStr.as_str))")
        )
    );

    const has_named = [T] (
        self :: &Tuple.t[T],
        name :: &RcStr,
    ) -> Bool => (
        match &self^.named |> OrdMap.get(name) with (
            | :Some _ => true
            | :None => false
        )
    );

    const get_opt = [T] (
        self :: &Tuple.t[T],
        member :: Member,
    ) -> Option.t[type (&T)] => (
        match member with (
            | :Index i => get_unnamed_opt(self, i)
            | :Name name => get_named_opt(self, &name)
        )
    );

    const get_unnamed_opt = [T] (
        self :: &Tuple.t[T],
        idx :: Int32,
    ) -> Option.t[type (&T)] => (
        if idx < ArrayList.length(&self^.unnamed) then (
            :Some ArrayList.at(&self^.unnamed, idx)
        ) else (
            :None
        )
    );

    const get_named_opt = [T] (
        self :: &Tuple.t[T],
        name :: &RcStr,
    ) -> Option.t[type (&T)] => (
        &self^.named |> OrdMap.get(name)
    );

    const add = [T] (
        self :: &mut Tuple.t[T],
        name :: Option.t[RcStr],
        value :: T,
    ) => (
        match name with (
            | :Some name => self |> add_named(name, value)
            | :None => self |> add_unnamed(value)
        );
    );

    const add_named = [T] (
        self :: &mut Tuple.t[T],
        name :: RcStr,
        value :: T,
    ) => (
        &mut self^.named |> OrdMap.add(name, value);
        &mut self^.name_order |> ArrayList.push_back(name);
    );

    const add_unnamed = [T] (
        self :: &mut Tuple.t[T],
        value :: T,
    ) => (
        &mut self^.unnamed |> ArrayList.push_back(value);
    );

    const array_to_tuple = (a :: Ast, N :: Int32) -> Ast => @cfg (
        | target.name == "interpreter" => (
            if N == 0 then `(
            ) else if N == 1 then `(
                $a.[0]
            ) else `(
                $(array_to_tuple(a, N - 1)), $a.[N - 1]
            )
        )
        | true => panic("comptime only")
    );

    const array_to_tuple_ref = (a :: Ast, N :: Int32) -> Ast => @cfg (
        | target.name == "interpreter" => (
            if N == 0 then `(
            ) else if N == 1 then `(
                &$a.[0]
            ) else `(
                $(array_to_tuple_ref(a, N - 1)), &$a.[N - 1]
            )
        )
        | true => panic("comptime only")
    );

    const unwrap_unnamed_impl = (self :: Ast, N :: Int32) -> Ast => @cfg (
        | target.name == "interpreter" => `(
            if &$self.name_order |> ArrayList.length != 0 then (
                panic("Has named fields");
            );
            let length = &$self.unnamed |> ArrayList.length;
            if length != N then (
                panic_fmt!("Expected \(N) unnamed fields, got \(length)");
            );
            { $(array_to_tuple(`($self.unnamed), N)) }
        )
        | true => panic("comptime only")
    );

    const unwrap_unnamed_ref_impl = (self :: Ast, N :: Int32) -> Ast => @cfg (
        | target.name == "interpreter" => `(
            if &$self^.name_order |> ArrayList.length != 0 then (
                panic("Has named fields");
            );
            let length = &$self^.unnamed |> ArrayList.length;
            if length != N then (
                panic_fmt!("Expected \(N) unnamed fields, got \(length)");
            );
            { $(array_to_tuple_ref(`($self^.unnamed), N)) }
        )
        | true => panic("comptime only")
    );

    const unwrap_unnamed_3 = [T] (self :: Tuple.t[T]) -> { T, T, T } => (
        include_ast unwrap_unnamed_impl(`(self), 3)
    );

    const unwrap_unnamed_3_ref = [T] (self :: &Tuple.t[T]) -> { &T, &T, &T } => (
        include_ast unwrap_unnamed_ref_impl(`(self), 3)
    );

    const unwrap_unnamed_2 = [T] (self :: Tuple.t[T]) -> { T, T } => (
        include_ast unwrap_unnamed_impl(`(self), 2)
    );

    const unwrap_unnamed_2_ref = [T] (self :: &Tuple.t[T]) -> { &T, &T } => (
        include_ast unwrap_unnamed_ref_impl(`(self), 2)
    );

    const unwrap_unnamed_1 = [T] (self :: Tuple.t[T]) -> T => (
        let { inner } = include_ast unwrap_unnamed_impl(`(self), 1);
        inner
    );

    const unwrap_unnamed_1_ref = [T] (self :: &Tuple.t[T]) -> &T => (
        let { inner } = include_ast unwrap_unnamed_ref_impl(`(self), 1);
        inner
    );

    const print = [T] (
        self :: &Tuple.t[T],
        .open :: &str,
        .delimiter :: &str,
        .before_field_name :: &str,
        .after_field_name :: &str,
        .print_value :: &T -> (),
        .close :: &str,
        .trailing_delimiter :: Bool,
        .multiline :: Bool,
    ) => (
        locked_output.write_str(open);
        let whitespace = if multiline then "\n" else " ";
        if multiline then (
            locked_output.inc_indentation();
        );
        let mut first = true;
        let mut last = false;
        let start_item = () => (
            if first then (
                if open != "" then (
                    locked_output.write_str(whitespace);
                );
                first = false;
            ) else (
                locked_output.write_str(delimiter);
                if not last or close != "" then (
                    locked_output.write_str(whitespace);
                );
            );
        );
        for value in &self^.unnamed |> ArrayList.iter do (
            start_item();
            print_value(value);
        );
        for name in &self^.name_order |> ArrayList.iter do (
            start_item();
            locked_output.write_str(before_field_name);
            locked_output.write(name);
            locked_output.write_str(after_field_name);
            print_value(&self^.named |> OrdMap.get(name) |> Option.unwrap);
        );
        last = true;
        if not first then (
            if trailing_delimiter then (
                start_item();
            ) else if close != "" then (
                locked_output.write_str(whitespace);
            );
        );
        if multiline then (
            locked_output.dec_indentation();
        );
        locked_output.write_str(close);
    );

    const into_iter = [T] (self :: Tuple.t[T]) -> std.iter.Iterable[type { Member, T }] => {
        .iter = @move consumer => (
            let mut self = self;
            for { index, element } in self.unnamed |> ArrayList.into_iter |> std.iter.enumerate do (
                consumer({ :Index index, element });
            );
            for name in self.name_order |> ArrayList.into_iter do (
                let element = &mut self.named |> OrdMap.remove(&name) |> Option.unwrap;
                consumer({ :Name name, element });
            );
        ),
    };

    const iter = [T] (self :: &Tuple.t[T]) -> std.iter.Iterable[type { Member, &T }] => {
        .iter = @move consumer => (
            for { index, element } in &self^.unnamed |> ArrayList.iter |> std.iter.enumerate do (
                consumer({ :Index index, element });
            );
            for name in &self^.name_order |> ArrayList.iter do (
                let element = &self^.named |> OrdMap.get(name) |> Option.unwrap;
                consumer({ :Name name^, element });
            );
        ),
    };

    const compare_with = [T] (
        a :: &Tuple.t[T],
        b :: &Tuple.t[T],
        .compare_value :: std.cmp.Compare[T],
    ) -> std.cmp.Ordering => with_return (
        match compare_array_list_with(
            &a^.unnamed,
            &b^.unnamed,
            .compare_element = compare_value,
        ) with (
            | :Equal => ()
            | other => return other
        );
        compare_ord_map_with(&a^.named, &b^.named, .compare_value)
    );

    const compare = [T] (
        a :: &Tuple.t[T],
        b :: &Tuple.t[T],
    ) -> std.cmp.Ordering => (
        compare_with(a, b, .compare_value = std.cmp.compare[T])
    );

    const map = [T, U] (self :: Tuple.t[T], f :: T -> U) -> Tuple.t[U] => (
        let mut result = {
            .unnamed = ArrayList.with_capacity(
                unsafe_cast(&self.unnamed |> ArrayList.length)
            ),
            .named = OrdMap.new(),
            .name_order = self.name_order,
        };
        for value in self.unnamed |> ArrayList.into_iter do (
            &mut result.unnamed |> ArrayList.push_back(f(value));
        );
        for { .key, .value } in self.named |> OrdMap.into_iter do (
            &mut result.named |> OrdMap.add(key, f(value));
        );
        result
    );

    const map_ref = [T, U] (self :: &Tuple.t[T], f :: &T -> U) -> Tuple.t[U] => (
        let mut result = {
            .unnamed = ArrayList.with_capacity(
                unsafe_cast(&self^.unnamed |> ArrayList.length)
            ),
            .named = OrdMap.new(),
            .name_order = ArrayList.clone(&self^.name_order),
        };
        for value in &self^.unnamed |> ArrayList.iter do (
            &mut result.unnamed |> ArrayList.push_back(f(value));
        );
        for &{ .key, .value = ref value } in &self^.named |> OrdMap.iter do (
            &mut result.named |> OrdMap.add(key, f(value));
        );
        result
    );

    const singleton = [T] (name :: Option.t[RcStr], value :: T) -> Tuple.t[T] => (
        let mut tuple = new();
        &mut tuple |> add(name, value);
        tuple
    );

    const from_array_list = [T] (list :: ArrayList.t[T]) -> Tuple.t[T] => (
        {
            .unnamed = list,
            .named = OrdMap.new(),
            .name_order = ArrayList.new(),
        }
    );
);
