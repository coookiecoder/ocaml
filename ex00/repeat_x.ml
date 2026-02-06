let rec repeat_x (n: int) =
    if n < 0 then "Error"
    else if n = 0 then ""
    else "x" ^ repeat_x (n - 1)

let test () =
    print_endline (repeat_x (-1));
    print_endline (repeat_x 0);
    print_endline (repeat_x 1);
    print_endline (repeat_x 2);
    print_endline (repeat_x 5);

    ()

let () =
    test ()
