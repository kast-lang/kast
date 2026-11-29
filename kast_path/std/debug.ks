module:

const print = [T] (x :: T) -> () => (
    (@native "debug.print" :: T -> ())(x)
);
