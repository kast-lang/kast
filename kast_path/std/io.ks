module:

const stdout = (
    module:

    const print :: String -> () = @native "stdout.print";

    const println = (line :: String) -> () => (
        print(line);
        print("\n");
    );
);

const stderr = (
    module:

    const print :: String -> () = @native "stderr.print";

    const println = (line :: String) -> () => (
        print(line);
        print("\n");
    );
);

const prompt :: String -> String = @native "prompt";
