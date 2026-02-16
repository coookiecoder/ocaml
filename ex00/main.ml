let () =
    print_endline (string_of_int (Watchtower.add 5 Watchtower.zero));
    print_endline (string_of_int (Watchtower.add 10 4));
    print_endline (string_of_int (Watchtower.sub 2 3));
    print_endline (string_of_int (Watchtower.sub 1 1));