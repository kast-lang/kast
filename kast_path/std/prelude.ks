const Type :: type = @native "type Type";
const Bool :: Type = @native "type Bool";
const Int :: Type = @native "type Int";
const UInt :: Type = @native "type UInt";

const Int8 :: Type = @native "type Int8";
const Int16 :: Type = @native "type Int16";
const Int32 :: Type = @native "type Int32";
const Int64 :: Type = @native "type Int64";
const UInt8 :: Type = @native "type UInt8";
const UInt16 :: Type = @native "type UInt16";
const UInt32 :: Type = @native "type UInt32";
const UInt64 :: Type = @native "type UInt64";

const Float :: Type = @native "type Float";
const Float32 :: Type = @native "type Float32";
const Float64 :: Type = @native "type Float64";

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

    const add = [T] (a :: T, b :: T) -> T => (
        (@native "+" :: (T, T) -> T)(a, b)
    );
    const sub = [T] (a :: T, b :: T) -> T => (
        (@native "-" :: (T, T) -> T)(a, b)
    );
    const mul = [T] (a :: T, b :: T) -> T => (
        (@native "*" :: (T, T) -> T)(a, b)
    );
    const div = [T] (a :: T, b :: T) -> T => (
        (@native "/" :: (T, T) -> T)(a, b)
    );
    const mod = [T] (a :: T, b :: T) -> T => (
        (@native "%" :: (T, T) -> T)(a, b)
    );
);

impl syntax ($a + $b) = `(op.add[type _]($a, $b));
impl syntax ($a - $b) = `(op.sub[type _]($a, $b));
impl syntax ($a * $b) = `(op.mul[type _]($a, $b));
impl syntax ($a / $b) = `(op.div[type _]($a, $b));
impl syntax ($a % $b) = `(op.mod[type _]($a, $b));

impl syntax ($a += $b) = `($a = $a + $b);
impl syntax ($a -= $b) = `($a = $a - $b);
impl syntax ($a *= $b) = `($a = $a * $b);
impl syntax ($a /= $b) = `($a = $a / $b);
impl syntax ($a %= $b) = `($a = $a % $b);

impl syntax (-$x) = `(0 - $x);
impl syntax (+$x) = `($x);

const cmp = (
    module:

    const less = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native "<" :: (T, T) -> Bool)(lhs, rhs)
    );
    const less_or_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native "<=" :: (T, T) -> Bool)(lhs, rhs)
    );
    const equal = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native "==" :: (T, T) -> Bool)(lhs, rhs)
    );
    const not_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native "!=" :: (T, T) -> Bool)(lhs, rhs)
    );
    const greater_or_equal = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native ">=" :: (T, T) -> Bool)(lhs, rhs)
    );
    const greater = [T] (lhs :: T, rhs :: T) -> Bool => (
        (@native ">" :: (T, T) -> Bool)(lhs, rhs)
    );
);

impl syntax ($a < $b) = `(cmp.less[type _]($a, $b));
impl syntax ($a <= $b) = `(cmp.less_or_equal[type _]($a, $b));
impl syntax ($a == $b) = `(cmp.equal[type _]($a, $b));
impl syntax ($a != $b) = `(cmp.not_equal[type _]($a, $b));
impl syntax ($a >= $b) = `(cmp.greater_or_equal[type _]($a, $b));
impl syntax ($a > $b) = `(cmp.greater[type _]($a, $b));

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

    const print = [T] (x :: T) -> () => (
        (@native "debug.print" :: T -> ())(x)
    );
);

const ffi = (
    module:

    const Address = type @opaque"void*";
    const DynamicLibrary = type @opaque;

    const dlopen :: String -> DynamicLibrary = @native "ffi.dlopen";
    const dlsym :: (DynamicLibrary, String) -> Address = @native "ffi.dlsym";
);
