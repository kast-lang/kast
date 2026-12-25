const compile = [T] (@native "backend.compile" :: T -> T);
---
let four = compile(() -> Int => (
    @native "i32.const 4"
));
---

---
let add_one = compile((x :: Int) -> Int => (
    @native "i32.const 1 \(x) i32.add"
));
---

let add = compile((a :: Int, b :: Int) -> Int => (
    @native "(i32.add \(a) \(b))"
));

debug.println(add(6, 7));
