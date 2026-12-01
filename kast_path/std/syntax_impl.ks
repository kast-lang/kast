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

impl syntax (for $pattern in $iterable do $body) = `(
    $iterable.iter($pattern => $body);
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

impl syntax ($a + $b) = `(std.op.add[type _]($a, $b));
impl syntax ($a - $b) = `(std.op.sub[type _]($a, $b));
impl syntax ($a * $b) = `(std.op.mul[type _]($a, $b));
impl syntax ($a / $b) = `(std.op.div[type _]($a, $b));
impl syntax ($a % $b) = `(std.op.mod[type _]($a, $b));

impl syntax ($a += $b) = `($a = $a + $b);
impl syntax ($a -= $b) = `($a = $a - $b);
impl syntax ($a *= $b) = `($a = $a * $b);
impl syntax ($a /= $b) = `($a = $a / $b);
impl syntax ($a %= $b) = `($a = $a % $b);

impl syntax (-$x) = `(0 - $x);
impl syntax (+$x) = `($x);

impl syntax ($a < $b) = `(std.cmp.less[type _]($a, $b));
impl syntax ($a <= $b) = `(std.cmp.less_or_equal[type _]($a, $b));
impl syntax ($a == $b) = `(std.cmp.equal[type _]($a, $b));
impl syntax ($a != $b) = `(std.cmp.not_equal[type _]($a, $b));
impl syntax ($a >= $b) = `(std.cmp.greater_or_equal[type _]($a, $b));
impl syntax ($a > $b) = `(std.cmp.greater[type _]($a, $b));

impl syntax (&str) = `(std.StringSlice);
