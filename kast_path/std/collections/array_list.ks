const ArrayList = [T] type (
    (@native "type ArrayList" :: Type -> Type)(T)
);

impl ArrayList as module (
    const new = [T] () -> ArrayList[T] => (
        (@native "ArrayList.new" :: () -> _)()
    );

    const length = [T] (self :: &ArrayList[T]) -> Int => (
        (@native "ArrayList.length" :: _ -> _)(self)
    );

    const is_empty = [T] (self :: &ArrayList[T]) -> Bool => (
        length(self) == 0
    );

    const is_correct_index = [T] (self :: &ArrayList[T], index :: Int) -> Bool => (
        0 <= index and index < length(self)
    );

    const at = [T] (self :: &ArrayList[T], index :: Int) -> &T => (
        if not is_correct_index(self, index) then panic.panic("oob");
        (@native "ArrayList.at" :: (_, _) -> _)(self, index)
    );

    const at_opt = [T] (self :: &ArrayList[T], index :: Int) -> Option[type (&T)] => (
        if is_correct_index(self, index) then :Some at(self, index) else :None
    );

    const at_mut = [T] (self :: &mut ArrayList[T], index :: Int) -> &mut T => (
        if not is_correct_index(&self^, index) then panic.panic("oob");
        (@native "ArrayList.at" :: (_, _) -> _)(self, index)
    );

    const at_mut_opt = [T] (self :: &mut ArrayList[T], index :: Int) -> Option[type (&mut T)] => (
        if is_correct_index(&self^) then :Some at_mut(self, index) else :None
    );

    const push_back = [T] (self :: &mut ArrayList[T], value :: T) -> () => (
        (@native "ArrayList.push_back" :: (_, _) -> ())(self, value)
    );

    const pop_back = [T] (self :: &mut ArrayList[T]) -> Option[T] => (
        (@native "ArrayList.pop_back" :: _ -> _)(self)
    );

    const iter = [T] (self :: &ArrayList[T]) -> std.iter.Iterable[type (&T)] => {
        .iter = @move consumer => (
            for i in 0..(self |> length[T]) do (
                consumer(self |> at[T](i));
            );
        ),
    };

    const iter_mut = [T] (self :: &mut ArrayList[T]) -> std.iter.Iterable[type (&mut T)] => {
        .iter = @move consumer => (
            for i in 0..(&self^ |> length[T]) do (
                consumer(self |> at_mut[T](i));
            );
        ),
    };

    const into_iter = [T] (self :: ArrayList[T]) -> std.iter.Iterable[T] => {
        .iter = @move consumer => (
            let self = &self;
            for i in 0..length[T](self) do (
                consumer(at[T](self, i)^);
            );
        ),
    };

    const from_iter = [T] (iter :: std.iter.Iterable[T]) -> ArrayList[T] => (
        let mut list = new[T]();
        for value in iter do (
            push_back[T](&mut list, value);
        );
        list
    );

    const extend = [T] (
        self :: &mut ArrayList[T],
        iter :: std.iter.Iterable[T],
    ) => (
        for x in iter do (
            self |> push_back(x);
        );
    );

    # TODO std.cmp.Ordering
    const sort_with = [T] (
        self :: &mut ArrayList[T],
        less :: (&T, &T) -> Bool,
    ) -> () => (
        let swap_at = (i :: Int, j :: Int) => (
            let at_i = self |> at_mut[T](i);
            let at_j = self |> at_mut[T](j);
            let t = at_i^;
            at_i^ = at_j^;
            at_j^ = t;
        );
        const PartitionResult = type {
            .less_bound :: Int,
            .greater_bound :: Int,
        };
        let partition = (start :: Int, end :: Int, .pivot :: Int) -> PartitionResult => (
            let mut pivot = pivot;
            let mut less_bound = start;
            let mut greater_bound = end;
            let mut i = start;
            while i < greater_bound do (
                let at_i = &self^ |> at[T](i);
                let at_pivot = &self^ |> at[T](pivot);
                let is_less = less(at_i, at_pivot);
                let is_greater = less(at_pivot, at_i);
                if is_less then (
                    if less_bound != i then (
                        swap_at(less_bound, i);
                        pivot = i;
                    );
                    less_bound += 1;
                    i += 1;
                ) else if is_greater then (
                    greater_bound -= 1;
                    swap_at(i, greater_bound);
                    if pivot == greater_bound then (
                        pivot = i;
                    );
                ) else (
                    i += 1;
                );
            );
            if not less_bound < greater_bound then panic.panic("huh??");
            {
                .less_bound,
                .greater_bound,
            }
        );
        let @"impl" = (
            module:
            let sort_slice = (start :: Int, end :: Int) => with_return (
                if end - start <= 1 then return;
                let pivot = (
                    let i = start;
                    let j = (start + end) / 2;
                    let k = end - 1;
                    let self = &self^;
                    let ei = self |> at[T](i);
                    let ej = self |> at[T](j);
                    let ek = self |> at[T](k);
                    if less(ei, ej) then (
                        if less(ej, ek) then (
                            j
                        ) else (
                            k
                        )
                    ) else (
                        if less(ei, ek) then (
                            i
                        ) else (
                            k
                        )
                    )
                );
                let { .less_bound, .greater_bound } :: PartitionResult = (
                    partition(start, end, .pivot)
                );
                sort_slice(start, less_bound);
                sort_slice(greater_bound, end);
            );
        );
        @"impl".sort_slice(0, &self^ |> length[T])
    );

    const sort = [T] (self :: &mut ArrayList[T]) -> () => (
        sort_with[T](self, (a, b) => a^ < b^);
    );

    const swap = [T] (self :: &mut ArrayList[T], i :: Int, j :: Int) -> () => (
        let a = self |> at_mut(i);
        let b = self |> at_mut(j);
        let t = a^;
        a^ = b^;
        b^ = t;
    );

    const truncate = [T] (self :: &mut ArrayList[T], length :: Int) => (
        for _ in length..ArrayList.length(&self^) do (
            self |> pop_back;
        );
    );

    const dedup = [T] (self :: &mut ArrayList[T]) => (
        let mut i = 1;
        let mut prev_i = 0;
        while i < length(&self^) do (
            if self^.[i] != self^.[prev_i] then (
                prev_i += 1;
                self^.mut[prev_i] = self^.[i];
            );
            i += 1;
        );
        self |> truncate(prev_i + 1);
    );
);
