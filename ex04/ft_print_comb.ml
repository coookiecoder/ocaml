let ft_print_comb () =
    let rec loop_third first second third =
        if third <= 9 then (
            print_int first;
            print_int second;
            print_int third;

            if not (first = 7 && second = 8 && third = 9) then
                print_string ", ";
            loop_third first second (third + 1)
        )
    in
    let rec loop_second first second =
        if second <= 8 then (
            loop_third first second (second + 1);
            loop_second first (second + 1)
        )
    in
    let rec loop_first first =
        if first <= 7 then (
            loop_second first (first + 1);
            loop_first (first + 1)
        )
    in
    loop_first 0;
    print_char '\n';
    ()

let test () =
    ft_print_comb ();
    ()

let () =
    test ();
    ()