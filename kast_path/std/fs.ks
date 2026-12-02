module:

const read_file = (path :: String) -> String => (
    (@native "fs.read_file" :: _ -> _)(path)
);
