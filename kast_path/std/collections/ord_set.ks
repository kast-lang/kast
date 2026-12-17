const OrdSet = [T] newtype {
    .inner :: OrdMap[T, type ()],
};
impl OrdSet as module (
    const new_with_compare = [T] (
        compare :: (&T, &T) -> cmp.Ordering,
    ) -> OrdSet[T] => {
        .inner = OrdMap.new_with_compare(compare),
    };
    const new = [T] () -> OrdSet[T] => (
        new_with_compare(cmp.compare[T])
    );
    const insert = [T] (self :: &mut OrdSet[T], value :: T) => (
        OrdMap.set(&mut self^.inner, value, ());
    );
    const contains = [T] (self :: &OrdSet[T], value :: &T) -> Bool => (
        match OrdMap.get(&self^.inner, value) with (
            | :Some _ => true
            | :None => false
        )
    );
);
