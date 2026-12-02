module:
const get_executable_path = () -> String => @cfg (
    | target.name == "c" => @native "Kast_get_executable_path()"
    | true => panic("can't get executable path unless transpiling to c")
);
const chdir = (path :: &str) -> () => @cfg (
    | target.name == "interpreter" => (@native "sys.chdir")(path)
    | target.name == "c" => @native "Kast_chdir(\(path))"
    | target.name == "javascript" => (@native "Kast.sys.chdir")(path)
);
const argc = () -> Int32 => @cfg (
    | target.name == "interpreter" => (@native "sys.argc")()
    | target.name == "c" => @native "CLI_ARGS.argc"
    | target.name == "javascript" => (@native "Kast.sys.argc")()
);
const argv_at = (idx :: Int32) -> &str => @cfg (
    | target.name == "interpreter" => (@native "sys.argv_at")(idx)
    | target.name == "c" => @native "CLI_ARGS.argv[\(idx)]"
    | target.name == "javascript" => (@native "Kast.sys.argv_at")(idx)
);
# accepts the command to exec, returns the return-code
const exec = (cmd :: &str) -> Int32 => @cfg (
    | target.name == "interpreter" => (@native "sys.exec")(cmd)
    | target.name == "c" => @native "Kast_exec(\(cmd))"
    | target.name == "javascript" => (@native "Kast.sys.exec")(cmd)
);
# accepts the environment variable, returns its value if it exists or NotFound
const get_env = (var :: &str) -> Option.t[String] => @cfg (
    | target.name == "interpreter" => (@native "sys.get_env")(var)
    | target.name == "c" => (
        let mut result :: String = String.from_str("");
        if @native "Kast_getenv(\(var), \(&mut result))" then (
            :Some result
        ) else (
            :None
        )
    )
    | target.name == "javascript" => (@native "Kast.sys.get_env")(var)
);
# exit with the provided return code
const exit = [T] (status_code :: Int32) -> T => @cfg (
    | target.name == "interpreter" => (@native "sys.exit")(status_code)
    | target.name == "c" => (
        @native "exit(\(status_code))";
        @native "#unreachable"
    )
    | target.name == "javascript" => (@native "Kast.sys.exit")(status_code)
);
