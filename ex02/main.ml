let string_of_list (list: Card.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Card.Color.toString (Card.getColor last) ^ " " ^ (Card.Value.toString (Card.getValue last))
        | head :: tail -> (Card.Color.toString (Card.getColor head)) ^ " " ^ (Card.Value.toString (Card.getValue head)) ^ " | " ^ (aux tail)
    in
    aux list

let string_of_list_verbose (list: Card.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Card.Color.toStringVerbose (Card.getColor last) ^ " " ^ (Card.Value.toStringVerbose (Card.getValue last))
        | head :: tail -> (Card.Color.toStringVerbose (Card.getColor head)) ^ " " ^ (Card.Value.toStringVerbose (Card.getValue head)) ^ " | " ^ (aux tail)
    in
    aux list

let print_bool (value: bool) =
    if (value = true) then
        print_endline "true"
    else
        print_endline "false";
    ()

let test () =
    let color_buffer: Card.Color.t = Card.Color.Spade in
    let value_buffer: Card.Value.t = Card.Value.Jack in

    print_endline (Card.Color.toString (color_buffer));
    print_endline (Card.Color.toStringVerbose (color_buffer));

    print_endline (Card.Value.toString (value_buffer));
    print_endline (Card.Value.toStringVerbose (value_buffer));

    print_endline (string_of_list (Card.allSpades));
    print_endline (string_of_list (Card.allHearts));
    print_endline (string_of_list (Card.allDiamonds));
    print_endline (string_of_list (Card.allClubs));

    print_endline (string_of_list (Card.all));

    print_endline (string_of_list_verbose (Card.allSpades));
    print_endline (string_of_list_verbose (Card.allHearts));
    print_endline (string_of_list_verbose (Card.allDiamonds));
    print_endline (string_of_list_verbose (Card.allClubs));

    print_endline (string_of_list_verbose (Card.all));

    print_endline (Card.toString {value = Card.Value.T10; color = Card.Color.Spade});
    print_endline (Card.toStringVerbose {value = Card.Value.T10; color = Card.Color.Spade});

    print_int (Card.compare ({value = Card.Value.T10; color = Card.Color.Spade}) ({value = Card.Value.T9; color = Card.Color.Spade}));
    print_endline "";
    print_int (Card.compare ({value = Card.Value.T10; color = Card.Color.Heart}) ({value = Card.Value.T10; color = Card.Color.Spade}));
    print_endline "";
    print_int (Card.compare ({value = Card.Value.T10; color = Card.Color.Heart}) ({value = Card.Value.T9; color = Card.Color.Spade}));
    print_endline "";
    print_int (Card.compare ({value = Card.Value.T10; color = Card.Color.Spade}) ({value = Card.Value.T10; color = Card.Color.Spade}));
    print_endline "";

    print_endline (Card.toStringVerbose (Card.max ({value = Card.Value.T9; color = Card.Color.Spade}) ({value = Card.Value.T10; color = Card.Color.Spade})));
    print_endline (Card.toStringVerbose (Card.min ({value = Card.Value.T9; color = Card.Color.Spade}) ({value = Card.Value.T10; color = Card.Color.Spade})));

    let card1 = Card.newCard Card.Value.T10 Card.Color.Spade in
    let card2 = Card.newCard Card.Value.Jack Card.Color.Heart in
    let card3 = Card.newCard Card.Value.T9 Card.Color.Club in

    print_endline (Card.toStringVerbose (Card.best ([card1; card2; card3])));

    print_bool (Card.isOf (Card.newCard Card.Value.T2 Card.Color.Spade) (Card.Color.Spade));
    print_bool (Card.isOf (Card.newCard Card.Value.T2 Card.Color.Spade) (Card.Color.Heart));

    print_bool (Card.isSpade (Card.newCard Card.Value.T2 Card.Color.Spade));
    print_bool (Card.isHeart (Card.newCard Card.Value.T2 Card.Color.Heart));
    print_bool (Card.isDiamond (Card.newCard Card.Value.T2 Card.Color.Diamond));
    print_bool (Card.isClub (Card.newCard Card.Value.T2 Card.Color.Club));

    print_bool (Card.isSpade (Card.newCard Card.Value.T2 Card.Color.Heart));
    print_bool (Card.isHeart (Card.newCard Card.Value.T2 Card.Color.Diamond));
    print_bool (Card.isDiamond (Card.newCard Card.Value.T2 Card.Color.Club));
    print_bool (Card.isClub (Card.newCard Card.Value.T2 Card.Color.Spade));
    ()

let () =
    test ();
    ()