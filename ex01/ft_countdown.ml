let ft_countdown (value: int) =
    if (value < 0) then (
        print_int 0;
        print_char '\n';
    ) else (
        for current = value downto 0 do
            print_int current;
            print_char '\n';
        done
    )

let test () =
    ft_countdown 5;
    ft_countdown 0;
    ft_countdown (-5);
    ()

let () =
    test ();
    ()