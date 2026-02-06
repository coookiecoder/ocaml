let rec hfs_f (n:int) =
    if (n < 0) then (-1)
    else if (n = 0) then (1)
    else n - hfs_m (hfs_f (n - 1))

and hfs_m (n:int) =
    if (n < 0) then (-1)
    else if (n = 0) then (0)
    else n - hfs_f (hfs_m (n - 1))

let test () =
    print_endline (string_of_int (hfs_m 0));
    print_endline (string_of_int (hfs_f 0));
    print_endline (string_of_int (hfs_m 4));
    print_endline (string_of_int (hfs_f 4));
    print_endline (string_of_int (hfs_m 8));
    print_endline (string_of_int (hfs_f 8));
    print_endline (string_of_int (hfs_m 12));
    print_endline (string_of_int (hfs_f 12));
    ()

let () =
    test ();
    ()