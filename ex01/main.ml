let test () =
    let buffer:Value.t = Value.Jack in

    print_endline (Value.toString (buffer));
    print_endline (Value.toStringVerbose (buffer));

    match Value.next Value.As with
    | _ -> ()
    | exception (Invalid_argument msg) -> print_endline msg;

    match Value.previous Value.T2 with
    | _ -> ()
    | exception (Invalid_argument msg) -> print_endline msg

let () =
    test ();
    ()