module:

const print = [T :: Type] (x :: T) -> () => (
    (@native "debug.print" :: T -> ())(x)
);
