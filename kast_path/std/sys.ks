module:

const argv = () -> collections.ArrayList.t[String] => (
    (@native "sys.argv" :: () -> _)()
);
