let string_of_list (list: Color.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Color.toString last
        | head :: tail -> (Color.toString head) ^ " " ^ (aux tail)
    in
    aux list

let string_of_list_verbose (list: Color.t list) =
    let rec aux = function
        | [] -> ""
        | [last] -> Color.toStringVerbose last
        | head :: tail -> (Color.toStringVerbose head) ^ " " ^ (aux tail)
    in
    aux list

let test () =
    let buffer:Color.t = Color.Spade in

    print_endline (Color.toString (buffer));
    print_endline (Color.toStringVerbose (buffer));

    print_endline (Color.toString (Color.Spade));
    print_endline (Color.toStringVerbose (Color.Spade));

    print_endline (Color.toString (Color.Heart));
    print_endline (Color.toStringVerbose (Color.Heart));

    print_endline (Color.toString (Color.Diamond));
    print_endline (Color.toStringVerbose (Color.Diamond));

    print_endline (Color.toString (Color.Club));
    print_endline (Color.toStringVerbose (Color.Club));

    print_endline (string_of_list (Color.all));
    print_endline (string_of_list_verbose (Color.all));
    ()

let () =
    test ();
    ()