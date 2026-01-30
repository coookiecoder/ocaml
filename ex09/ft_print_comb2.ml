let ft_print_comb2 () =
    for a = 0 to 98 do
        for b = a + 1 to 99 do
            if (a < 10) then
                print_char '0';

            print_int a;
            print_char ' ';


            if (b < 10) then
                print_char '0';
            print_int b;

            if not (a = 98 && b = 99) then (
                print_char ',';
                print_char ' '
            )
        done;
    done;
    print_char '\n';
    ()

let test () =
    ft_print_comb2 ();
    ()

let () =
    test ();
    ()