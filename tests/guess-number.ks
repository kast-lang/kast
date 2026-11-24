const guess_number_game = () => (
    module:
    let picked = random.gen_range(1, 10);
    # let mut first = true;
    let mut first = 1 > 0;
    let go :: () -> () = () => (
        # debug.print(picked);
        # print("\n");
        let guess = io.prompt(if first then "Guess a number: " else "Guess again: ")
            |> parse;
        # first = false;
        first = 0 != 0;
        # debug.print(guess);
        if picked < guess then (
            print("Picked number is less\n");
            go();
        ) else if picked > guess then (
            print("Picked number is greater\n");
            go();
        ) else (
            print("You guessed!\n");
        );
    );
    go();
);

guess_number_game();
