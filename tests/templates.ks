module:

const sqr_until = [T] (x :: T, max :: T) -> T => (
    if cmp.greater_or_equal[T](x, max) then (
        x
    ) else (
        sqr_until[T](op.mul[T](x, x), max)
    )
);

debug.print[type _](sqr_until[type _](3, 100));
print("\n");
debug.print[type _](sqr_until[type _](3 :: Int64, 100));
print("\n");
debug.print[type _]("Hello");
print("\n");
debug.print[Int64](op.add[Int64](6 :: Int64, 7) :: Int64);
print("\n");
