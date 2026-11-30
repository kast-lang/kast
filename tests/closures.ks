let f = (a :: Int) -> (Int -> Int) => (
    b => a + b
);

debug.print(f(1)(2));
