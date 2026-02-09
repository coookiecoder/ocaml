let sequence (n:int) =
    let encode (list:int list) =
        let rec aux (count:int) (list:int list) =
            match list with
            | [] -> []
            | [x] -> [(count + 1, x)]
            | a :: (b :: _ as left_over) -> if (a = b) then aux (count + 1) (left_over) else (count + 1, a) :: aux (0) (left_over)
        in
        aux 0 list
    in

    let rec flatten pairs =
        match pairs with
        | [] -> []
        | (c, v) :: t -> c :: v :: (flatten t)
    in

    let rec to_string list =
        match list with
        | [] -> ""
        | h :: t -> (string_of_int h) ^ (to_string t)
    in

    let rec loop current_list i =
        if i >= n then current_list else loop (flatten (encode current_list)) (i + 1)
    in

    if n <= 0 then "" else to_string (loop [1] 1)

let test () =
    print_endline (sequence (0));
    print_endline (sequence (1));
    print_endline (sequence (2));
    print_endline (sequence (3));
    print_endline (sequence (4));
    print_endline (sequence (5));
    print_endline (sequence (6));
    print_endline (sequence (7));
    print_endline (sequence (8));
    print_endline (sequence (9));
    ()

let () =
    test ();
    ()