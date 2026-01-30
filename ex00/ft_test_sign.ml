let ft_test_sign (value: int) =
    if (value >= 0) then print_endline "positive" else print_endline "negative"

let test () =
    ft_test_sign 42;
    ft_test_sign (-42);
    ft_test_sign 0;
    ()

let () =
    test ();
    ()