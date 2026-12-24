(module
    (memory (export "memory") 1000)
    (global $next_alloc (mut i32)
        (i32.const 0))
    (func $allocate (export "allocate") (param $bytes i32) (result i32)
        (global.get $next_alloc)
        (global.set $next_alloc
            (i32.add
                (global.get $next_alloc)
                (local.get $bytes)))))
