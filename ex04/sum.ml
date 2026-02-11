let sum (value_one:float) (value_two:float) : float =
    value_one +. value_two

let test () =
    print_float (sum 1.0 1.0);
    print_char '\n';
    print_float (sum 1.0 2.5);
    print_char '\n';
    print_float (sum 2.5 1.0);
    print_char '\n';
    print_float (sum 2.5 2.5);
    print_char '\n';
    print_float (sum 1.0 5.2);
    print_char '\n';
    print_float (sum 5.2 1.0);
    print_char '\n';
    print_float (sum 5.2 5.2);
    print_char '\n';
    ()

let () =
    test ();
    ()