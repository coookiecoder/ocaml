let encode (list:'a list) =
    let rec aux (count:int) (list:'a list) =
        match list with
        | [] -> []
        | [x] -> [(count + 1, x)]
        | a :: (b :: _ as left_over) -> if (a = b) then aux (count + 1) (left_over) else (count + 1, a) :: aux (0) (left_over)
    in
    aux 0 list

let rec print_encoded_list (list : (int * char) list) =
    match list with
    | [] -> print_endline ""
    | (count, char_val) :: left_over -> print_char '('; print_int count; print_char ','; print_char char_val; print_char ')';
        print_encoded_list left_over

let test () =
    print_encoded_list (encode (['a'; 'a'; 'a'; 'b'; 'b'; 'b']));
    print_encoded_list (encode (['a'; 'a'; 'b'; 'b'; 'c'; 'c']));
    print_encoded_list (encode (['a'; 'b'; 'c'; 'd'; 'e'; 'f']));
    print_encoded_list (encode ([]));
    ()

let () =
    test ();
    ()