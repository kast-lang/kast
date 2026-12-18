module:

const env = (name :: String) -> Option[String] => (
    (@native "sys.env" :: String -> Option[String])(name)
);

const argv = () -> collections.ArrayList[String] => (
    (@native "sys.argv" :: () -> _)()
);

const chdir = (dir :: String) => (
    (@native "sys.chdir" :: _ -> ())(dir)
);

# TODO
const ExitCode = Int;

const ExecResult = type {
    .exit_code :: ExitCode,
    .stdout :: String,
    .stderr :: String,
};

const exec = (cmd :: String) -> ExitCode => (
    (@native "sys.exec" :: _ -> _)(cmd)
);

const exec_and_capture_output = (cmd :: String) -> ExecResult => (
    (@native "sys.exec_and_capture_output" :: _ -> _)(cmd)
);
