module:

const sqr_until = [T :: Type] (x :: T, max :: T) -> T => (
    if x >= max then (
        x
    ) else (
        sqr_until(x * x, max)
    )
);

debug.print(typeof sqr_until);
print("\n");
print("sqr_until(3, 100) = ");
debug.print(sqr_until(3.5 :: Float, 100));
print("\n");
debug.print[Int64](sqr_until(3, 100));
print("\n");
debug.print("Hello");
print("\n");
debug.print(6 + 7 :: Int64);
print("\n");
