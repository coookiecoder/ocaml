let fibonacci (n:int) =
    let rec aux (n:int) (a:int) (b:int) =
        if (n = 0) then (a)
        else aux (n - 1) (b) (a + b)
    in
    if (n < 0) then (-1)
    else aux (n) (0) (1)

let test () =
    print_endline (string_of_int (fibonacci (-1)));
    print_endline (string_of_int (fibonacci 0));
    print_endline (string_of_int (fibonacci 1));
    print_endline (string_of_int (fibonacci 2));
    print_endline (string_of_int (fibonacci 3));
    print_endline (string_of_int (fibonacci 4));
    print_endline (string_of_int (fibonacci 5));
    print_endline (string_of_int (fibonacci 6));
    print_endline (string_of_int (fibonacci 7));
    print_endline (string_of_int (fibonacci 8));
    print_endline (string_of_int (fibonacci 9));
    print_endline (string_of_int (fibonacci 10));
    ()

let () =
    test ();
    ()