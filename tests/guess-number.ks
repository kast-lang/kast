const guess_number_game = () => (
    let picked = std.random.gen_range(1, 10);
    let mut first = true;
    loop (
        let guess_str = std.io.prompt(
            if first then (
                "Guess a number: "
            ) else (
                "Guess again: "
            )
        );
        let guess = guess_str |> parse;
        first = false;
        if picked < guess then (
            print("Picked number is less\n");
        ) else if picked > guess then (
            print("Picked number is greater\n");
        ) else (
            print("You guessed!\n");
            break;
        );
    );
);

guess_number_game();
