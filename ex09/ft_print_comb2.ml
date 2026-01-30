let ft_print_comb2 () =
    let rec loop_b a b =
        if b > 99 then
            ()
        else (
            if a < 10 then print_char '0';
            print_int a;
            print_char ' ';

            if b < 10 then print_char '0';
            print_int b;

            if not (a = 98 && b = 99) then (
                print_char ',';
                print_char ' '
            );
            loop_b a (b + 1)
        )
    in
    let rec loop_a a =
        if a > 98 then
            ()
        else (
            loop_b a (a + 1);
            loop_a (a + 1)
        )
    in
    loop_a 0;
    print_char '\n';
    ()

let test () =
    ft_print_comb2 ();
    ()

let () =
    test ();
    ()