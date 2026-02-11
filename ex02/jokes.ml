let () =
    Random.self_init ();

    let jokes = [|
        "When I was born, my parents switched from using a hanger to a belt.";
        "Why can't the US play chess? because they lost both tower.";
        "Do you know what's worse than one baby in a fire? Two babies in a fire.";
        "Genders are like the twin towers, there used to be two of them but now it's just a sensible subject.";
        "Where did Timmy end up after the bombing? Everywhere.";
    |] in

    let index = Random.int (Array.length jokes) in

    print_endline jokes.(index)