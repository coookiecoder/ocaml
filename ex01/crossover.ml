let rec crossover (list_one:'a list) (list_two:'a list) =
    let rec contains (element:'a) (list:'a list) =
        match list with
        | [] -> false
        | head :: tail -> if head = element then true else contains (element) (tail)
    in
    match list_one with
    | [] -> []
    | head :: tail -> if (contains (head) (list_two)) then head :: (crossover (tail) (list_two)) else crossover (tail) (list_two)

let print_int_list (list:int list) =
    let rec aux (list:int list) =
        match list with
        | [] -> print_endline ""
        | [last] -> print_int (last); print_endline ""
        | head :: tail -> print_int (head); print_char ',';
            aux(tail)
    in
    match list with
    | [] -> print_endline "list empty"
    | list -> aux list

let print_char_list (list:char list) =
    let rec aux (list:char list) =
        match list with
        | [] -> print_endline ""
        | [last] -> print_char '\''; print_char (last); print_char '\''; print_endline ""
        | head :: tail -> print_char '\''; print_char (head); print_char '\''; print_char ',';
            aux(tail)
    in
    match list with
    | [] -> print_endline "list empty"
    | list -> aux list

let test () =
    print_int_list (crossover ([1;2;3;4;5;6;7;8;9;]) ([1;3;5;7;9;]));
    print_int_list (crossover ([2;4;6;8;]) ([1;3;5;7;9;]));
    print_int_list (crossover ([]) ([1;3;5;7;9;]));
    print_int_list (crossover ([2;4;6;8;]) ([]));
    print_int_list (crossover ([]) ([]));
    print_char_list (crossover (['1';'2';'3';'4';'5';'6';'7';'8';'9']) (['1';'3';'5';'7';'9']));
    print_char_list (crossover (['2';'4';'6';'8']) (['1';'3';'5';'7';'9']));
    print_char_list (crossover ([]) (['1';'3';'5';'7';'9']));
    print_char_list (crossover (['2';'4';'6';'8']) ([]));
    print_char_list (crossover ([]) ([]));
    ()

let () =
    test ();
    ()