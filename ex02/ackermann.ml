let rec ackermann (m:int) (n:int) =
    if m < 0 || n < 0 then -1
    else if m = 0 then n + 1
    else if n = 0 then ackermann (m - 1) 1
    else ackermann (m - 1) (ackermann m (n - 1))

let test () =
    print_endline (string_of_int (ackermann (-1) 7));
    print_endline (string_of_int (ackermann 0 0));
    print_endline (string_of_int (ackermann 2 1));
    print_endline (string_of_int (ackermann 2 2));
    print_endline (string_of_int (ackermann 2 3));
    print_endline (string_of_int (ackermann 2 4));
    print_endline (string_of_int (ackermann 4 1));
    ()

let () =
    test ();
    ()