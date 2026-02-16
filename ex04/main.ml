let print_int_set name s =
    let () = print_string (name ^ ": { ") in
    let () = Set.foreach s (fun x -> print_int x; print_string " ") in
    print_endline "}"

let () =
    let s_single = Set.return 42 in
    print_int_set "return(42)" s_single;

    let s1 = [1; 2; 3; 4] in
    let s2 = [3; 4; 5; 6] in
    print_int_set "s1" s1;
    print_int_set "s2" s2;

    let s_union = Set.union s1 s2 in
    print_int_set "union(s1, s2)" s_union;

    let s_bind = Set.bind [1; 2; 3] (fun x -> [x; x * 10]) in
    print_int_set "bind({1,2,3}, x -> {x, x*10})" s_bind;

    let s_inter = Set.inter s1 s2 in
    print_int_set "inter(s1, s2)" s_inter;

    let s_diff = Set.diff s1 s2 in
    print_int_set "diff(s1, s2)" s_diff;

    let s_filter = Set.filter s_union (fun x -> x mod 2 = 0) in
    print_int_set "filter(union, is_even)" s_filter;

    let all_positive = Set.for_all s1 (fun x -> x > 0) in
    print_endline ("for_all(s1, x > 0): " ^ string_of_bool all_positive);

    let exists_ten = Set.exists s1 (fun x -> x = 10) in
    print_endline ("exists(s1, x = 10): " ^ string_of_bool exists_ten);

    print_string "foreach(s1) printing doubled: ";
    let () = Set.foreach s1 (fun x -> print_int (x * 2); print_string " ") in
    print_newline ()