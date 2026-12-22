impl syntax (@opaque$name) = `(@opaque @name $name);
impl syntax (type $expr) = `(type @expr $expr);
impl syntax (@comment_out ($body)) = `();

impl syntax (newtype $t) = `(type $t);

impl syntax ($list.[$i]) = `(
    (&$list |> std.collections.ArrayList.at($i))^
);
impl syntax ($list.mut[$i]) = `(
    (&mut $list |> std.collections.ArrayList.at_mut($i))^
);

impl syntax ($a and $b) = `(
    if $a then $b else false
);

impl syntax ($a or $b) = `(
    if $a then true else $b
);

impl syntax ($arg |> $f) = `(
    (
        let _arg = $arg;
        $f(_arg)
    )
);
impl syntax ($arg |> $f($extra_args)) = `(
    (
        let _arg = $arg;
        $f(_arg, $extra_args)
    )
);

impl syntax ($a..$b) = `(
    std.range.range($a, $b)
);

impl syntax (true) = `(@native "true" :: Bool);
impl syntax (false) = `(@native "false" :: Bool);

impl syntax (if $condition then $body) = `(if $condition then $body else ());

impl syntax (with_return $body) = `(
    unwindable _returnable (
        $body
    )
);

impl syntax (return $value) = `(
    unwind _returnable $value
);

impl syntax (return) = `(
    return ()
);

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
    unwindable loop_block (
        $iterable.iter($pattern => unwindable loop_body (
            $body;
        ));
    );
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

impl syntax (while $expr is $pattern do $body) = `(
    loop (
        if $expr is $pattern then (
            $body
        ) else (
            break;
        )
    )
);

impl syntax (if $value is $pattern then $then_case) = `(
    if $value is $pattern then $then_case else ()
);

impl syntax (if $value is $pattern then $then_case else $else_case) = `(
    match $value with (
        | $pattern => $then_case
        | _ => $else_case
    )
);

impl syntax (break) = `(
    unwind loop_block ()
);
impl syntax (continue) = `(
    unwind loop_body ()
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

impl syntax ($a < $b) = `(std.cmp.less[type _](&$a, &$b));
impl syntax ($a <= $b) = `(std.cmp.less_or_equal[type _](&$a, &$b));
impl syntax ($a == $b) = `(std.cmp.equal[type _](&$a, &$b));
impl syntax ($a != $b) = `(std.cmp.not_equal[type _](&$a, &$b));
impl syntax ($a >= $b) = `(std.cmp.greater_or_equal[type _](&$a, &$b));
impl syntax ($a > $b) = `(std.cmp.greater[type _](&$a, &$b));

impl syntax (&str) = `(std.StringSlice);
