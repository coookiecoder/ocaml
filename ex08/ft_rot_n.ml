let ft_rot_n (n : int) (str : string) =
    let rotate_char (c : char) =
        let ascii = int_of_char c in
        if ascii >= int_of_char 'a' && ascii <= int_of_char 'z' then
            let offset = int_of_char 'a' in
            char_of_int (offset + (ascii - offset + n) mod 26)
        else if ascii >= int_of_char 'A' && ascii <= int_of_char 'Z' then
            let offset = int_of_char 'A' in
            char_of_int (offset + (ascii - offset + n) mod 26)
        else
            c
    in
    String.map rotate_char str

let test () =
    print_endline(ft_rot_n 1 "abcdefghijklmnopqrstuvwxyz");
    print_endline(ft_rot_n 13 "abcdefghijklmnopqrstuvwxyz");
    print_endline(ft_rot_n 42 "0123456789");
    print_endline(ft_rot_n 2 "OI2EAS67B9");
    print_endline(ft_rot_n 0 "Damned !");
    print_endline(ft_rot_n 42 "");
    print_endline(ft_rot_n 1 "NBzlk qnbjr !");
    ()

let () =
    test ();
    ()