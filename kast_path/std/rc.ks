const Rc = (
    module:

    const t = [T] (@native "Rc" :: Type -> Type)(T);

    const new = [T] (value :: T) -> Rc.t[T] => (
        (@native "Rc.new" :: _ -> _)(value)
    );
);
