let rec repeat_string ?(str:string = "x") (n: int) =
    if n < 0 then "Error"
    else if n = 0 then ""
    else str ^ repeat_string ~str (n - 1)

let test () =
    print_endline (repeat_string (-1));
    print_endline (repeat_string 0);
    print_endline (repeat_string 1);
    print_endline (repeat_string 2);
    print_endline (repeat_string 5);

    print_endline (repeat_string ~str:"UwU" (-1));
    print_endline (repeat_string ~str:"UwU" 0);
    print_endline (repeat_string ~str:"UwU" 1);
    print_endline (repeat_string ~str:"UwU" 2);
    print_endline (repeat_string ~str:"UwU" 5);

    ()

let () =
    test ()
