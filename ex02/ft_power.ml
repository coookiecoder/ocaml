let ft_power (value: int) (power: int) =
    if (value = 0) then (
        0
    ) else if (power = 0) then (
        1
    ) else (
        let result = ref 1 in
        for current_power = 1 to power do
        	result := !result * value
        done;
        !result
    )

let test () =
    print_int (ft_power 2 4);
    print_char '\n';
    print_int (ft_power 3 0);
    print_char '\n';
    print_int (ft_power 0 5);
    print_char '\n';
    print_int (ft_power 9 9);
    print_char '\n';
    ()

let () =
    test ();
    ()