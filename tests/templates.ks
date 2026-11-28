module:

const sqr_until = [T] (x :: T, max :: T) -> T => (
    if cmp.greater_or_equal[T](x, max) then (
        x
    ) else (
        sqr_until[T](op.mul[T](x, x), max)
    )
);

debug.print[Int8](sqr_until[Int8](3, 100));
print("\n");
