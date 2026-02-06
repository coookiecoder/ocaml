let rec converges (f : 'a -> 'a) (x : 'a) (n : int) : bool =
    if n < 0 then false
    else if f x = x then true
    else if n = 0 then false
    else converges f (f x) (n - 1)

let print_bool (value: bool) =
    if (value = true) then print_endline "true"
    else print_endline "false"

let test () =
    print_bool (converges (( * ) 2) 2 5);
    print_bool (converges (fun x -> x / 2) 2 3);
    print_bool (converges (fun x -> x / 2) 2 3);
    ()

let () =
    test ();
    ()