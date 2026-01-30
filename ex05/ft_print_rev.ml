let ft_print_rev (value: string) =
    let rec print_loop i =
        if i >= 0 then (
            print_char (String.get value i);
            print_loop (i - 1)
        )
    in
    print_loop (String.length value - 1);
    print_char '\n';
    ()

let test () =
    ft_print_rev "Hello World !";
    ft_print_rev "42";
    ft_print_rev "";
    ()

let () =
    test ();
    ()