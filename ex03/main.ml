let string_of_list (list: Deck.Card.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Deck.Card.Color.toString (Deck.Card.getColor last) ^ " " ^ (Deck.Card.Value.toString (Deck.Card.getValue last))
        | head :: tail -> (Deck.Card.Color.toString (Deck.Card.getColor head)) ^ " " ^ (Deck.Card.Value.toString (Deck.Card.getValue head)) ^ " | " ^ (aux tail)
    in
    aux list

let string_of_list_verbose (list: Deck.Card.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Deck.Card.Color.toStringVerbose (Deck.Card.getColor last) ^ " " ^ (Deck.Card.Value.toStringVerbose (Deck.Card.getValue last))
        | head :: tail -> (Deck.Card.Color.toStringVerbose (Deck.Card.getColor head)) ^ " " ^ (Deck.Card.Value.toStringVerbose (Deck.Card.getValue head)) ^ " | " ^ (aux tail)
    in
    aux list

let print_bool (value: bool) =
    if (value = true) then
        print_endline "true"
    else
        print_endline "false";
    ()

let test_old () =
    print_endline "---------- OLD TEST ----------";
    let color_buffer: Deck.Card.Color.t = Deck.Card.Color.Spade in
    let value_buffer: Deck.Card.Value.t = Deck.Card.Value.Jack in

    print_endline (Deck.Card.Color.toString (color_buffer));
    print_endline (Deck.Card.Color.toStringVerbose (color_buffer));

    print_endline (Deck.Card.Value.toString (value_buffer));
    print_endline (Deck.Card.Value.toStringVerbose (value_buffer));

    print_endline (string_of_list (Deck.Card.allSpades));
    print_endline (string_of_list (Deck.Card.allHearts));
    print_endline (string_of_list (Deck.Card.allDiamonds));
    print_endline (string_of_list (Deck.Card.allClubs));

    print_endline (string_of_list (Deck.Card.all));

    print_endline (string_of_list_verbose (Deck.Card.allSpades));
    print_endline (string_of_list_verbose (Deck.Card.allHearts));
    print_endline (string_of_list_verbose (Deck.Card.allDiamonds));
    print_endline (string_of_list_verbose (Deck.Card.allClubs));

    print_endline (string_of_list_verbose (Deck.Card.all));

    print_endline (Deck.Card.toString {value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade});
    print_endline (Deck.Card.toStringVerbose {value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade});

    print_int (Deck.Card.compare ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade}) ({value = Deck.Card.Value.T9; color = Deck.Card.Color.Spade}));
    print_endline "";
    print_int (Deck.Card.compare ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Heart}) ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade}));
    print_endline "";
    print_int (Deck.Card.compare ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Heart}) ({value = Deck.Card.Value.T9; color = Deck.Card.Color.Spade}));
    print_endline "";
    print_int (Deck.Card.compare ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade}) ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade}));
    print_endline "";

    print_endline (Deck.Card.toStringVerbose (Deck.Card.max ({value = Deck.Card.Value.T9; color = Deck.Card.Color.Spade}) ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade})));
    print_endline (Deck.Card.toStringVerbose (Deck.Card.min ({value = Deck.Card.Value.T9; color = Deck.Card.Color.Spade}) ({value = Deck.Card.Value.T10; color = Deck.Card.Color.Spade})));

    let card1 = Deck.Card.newCard Deck.Card.Value.T10 Deck.Card.Color.Spade in
    let card2 = Deck.Card.newCard Deck.Card.Value.Jack Deck.Card.Color.Heart in
    let card3 = Deck.Card.newCard Deck.Card.Value.T9 Deck.Card.Color.Club in

    print_endline (Deck.Card.toStringVerbose (Deck.Card.best ([card1; card2; card3])));

    print_bool (Deck.Card.isOf (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Spade) (Deck.Card.Color.Spade));
    print_bool (Deck.Card.isOf (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Spade) (Deck.Card.Color.Heart));

    print_bool (Deck.Card.isSpade (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Spade));
    print_bool (Deck.Card.isHeart (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Heart));
    print_bool (Deck.Card.isDiamond (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Diamond));
    print_bool (Deck.Card.isClub (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Club));

    print_bool (Deck.Card.isSpade (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Heart));
    print_bool (Deck.Card.isHeart (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Diamond));
    print_bool (Deck.Card.isDiamond (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Club));
    print_bool (Deck.Card.isClub (Deck.Card.newCard Deck.Card.Value.T2 Deck.Card.Color.Spade));
    print_endline "---------- END TEST ----------";
    ()

let rec print_list (list: string list) =
    match list with
    | [] -> print_endline ""
    | [last] -> print_string last; print_list []
    | head :: tail -> print_string (head ^ " "); print_list tail

let test () =
    print_endline "---------- NEW TEST ----------";
    let buffer: Deck.t = Deck.newDeck () in

    print_list (Deck.toStringList (buffer));
    print_list (Deck.toStringListVerbose (buffer));

    print_endline "";

    let card, rest = Deck.drawCard buffer in

    print_endline (Deck.Card.toString (card));
    print_endline (Deck.Card.toStringVerbose (card));

    print_endline "";

    print_list (Deck.toStringList (rest));
    print_list (Deck.toStringListVerbose (rest));
    print_endline "---------- END TEST ----------";
    ()

let () =
    test_old ();
    test ();
    ()