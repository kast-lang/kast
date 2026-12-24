(module
    (memory (import "" "memory") 1000)
    (func $allocate (import "" "allocate") (param $bytes i32) (result i32))
    (func $print (import "" "print") (param $ptr i32) (param $length i32))
    (data $message_data "Hello Kast!")
    (global $message_len i32
        (i32.const 11))
    (func (export "run")
        (local $message i32)
        (local.set $message
            (call $allocate
                (global.get $message_len)))
        (memory.init $message_data
            (local.get $message)
            (i32.const 0)
            (global.get $message_len))
        (call $print
            (local.get $message)
            (global.get $message_len))))
