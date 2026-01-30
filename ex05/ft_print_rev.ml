let ft_print_rev (value: string) =
    for current = String.length value - 1 downto 0 do
    	print_char (String.get value current);
    done;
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