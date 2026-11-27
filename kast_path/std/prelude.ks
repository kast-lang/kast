const Type :: type = @native "type Type";
const Bool :: Type = @native "type Bool";
const Int :: Type = @native "type Int";

const Int8 :: Type = @native "type Int8";
const Int16 :: Type = @native "type Int16";
const Int32 :: Type = @native "type Int32";
const Int64 :: Type = @native "type Int64";
const UInt8 :: Type = @native "type UInt8";
const UInt16 :: Type = @native "type UInt16";
const UInt32 :: Type = @native "type UInt32";
const UInt64 :: Type = @native "type UInt64";

const String :: Type = @native "type String";
const Ast :: Type = @native "type Ast";

impl syntax (@opaque$name) = `(@opaque @name $name);
impl syntax (type $expr) = `(type @expr $expr);
impl syntax (@comment_out ($body)) = `();

impl syntax (true) = `(@native "true" :: Bool);
impl syntax (false) = `(@native "false" :: Bool);

impl syntax (if $condition then $body) = `(if $condition then $body else ());

impl syntax (loop ( $body )) = `(
    unwindable loop_block (
        @loop (
            unwindable loop_body (
                $body
            )
        )
    )
);

impl syntax (not $x) = `(
    if $x then false else true
);

impl syntax (while $condition do $body) = `(
    loop (
        if $condition then (
            $body
        ) else (
            break;
        )
    )
);

impl syntax (break) = `(
    unwind loop_block ();
);
impl syntax (continue) = `(
    unwind loop_body ();
);

impl syntax ($arg |> $f) = `(
    # TODO eval order
    $f($arg)
);

const op = (
    module:

    const add :: (Int, Int) -> Int = @native "+";
    const sub :: (Int, Int) -> Int = @native "-";
    const mul :: (Int, Int) -> Int = @native "*";
    const div :: (Int, Int) -> Int = @native "/";
    const mod :: (Int, Int) -> Int = @native "%";
);

impl syntax ($a + $b) = `(op.add($a, $b));
impl syntax ($a - $b) = `(op.sub($a, $b));
impl syntax ($a * $b) = `(op.mul($a, $b));
impl syntax ($a / $b) = `(op.div($a, $b));
impl syntax ($a % $b) = `(op.mod($a, $b));

impl syntax ($a += $b) = `($a = $a + $b);
impl syntax ($a -= $b) = `($a = $a - $b);
impl syntax ($a *= $b) = `($a = $a * $b);
impl syntax ($a /= $b) = `($a = $a / $b);
impl syntax ($a %= $b) = `($a = $a % $b);

impl syntax (-$x) = `(0 - $x);
impl syntax (+$x) = `($x);

const cmp = (
    module:

    const less :: (Int, Int) -> Bool = @native "<";
    const less_or_equal :: (Int, Int) -> Bool = @native "<=";
    const equal :: (Int, Int) -> Bool = @native "==";
    const not_equal :: (Int, Int) -> Bool = @native "!=";
    const greater_or_equal :: (Int, Int) -> Bool = @native ">=";
    const greater :: (Int, Int) -> Bool = @native ">";
);

impl syntax ($a < $b) = `(cmp.less($a, $b));
impl syntax ($a <= $b) = `(cmp.less_or_equal($a, $b));
impl syntax ($a == $b) = `(cmp.equal($a, $b));
impl syntax ($a != $b) = `(cmp.not_equal($a, $b));
impl syntax ($a >= $b) = `(cmp.greater_or_equal($a, $b));
impl syntax ($a > $b) = `(cmp.greater($a, $b));

const io = (
    module:

    const print :: String -> () = @native "print";
    const prompt :: String -> String = @native "prompt";
);

const print = io.print;

const parse :: String -> Int = @native "parse";

const random = (
    module:

    const gen_range :: (Int, Int) -> Int = @native "random.gen_range";
);

const debug = (
    module:

    const print :: Int -> () = @native "debug.print";
);

const ffi = (
    module:

    const Address = type @opaque"void*";
    const DynamicLibrary = type @opaque;

    const dlopen :: String -> DynamicLibrary = @native "ffi.dlopen";
    const dlsym :: (DynamicLibrary, String) -> Address = @native "ffi.dlsym";
);
