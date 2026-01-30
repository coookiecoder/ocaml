let ft_print_alphabet () =
    let rec print_char_rec i =
        if i > int_of_char 'z' then
            ()
        else (
            print_char (char_of_int i);
            print_char_rec (i + 1)
        )
    in
    print_char_rec (int_of_char 'a');
    print_char '\n';
    ()

let test () =
    ft_print_alphabet ();
    ()

let () =
    test ();
    ()