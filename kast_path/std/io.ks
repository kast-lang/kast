module:

const print :: String -> () = @native "print";

const println = (line :: String) => (
    print(line);
    print("\n");
);

const prompt :: String -> String = @native "prompt";
