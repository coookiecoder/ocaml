let eu_dist (a:float array) (b:float array) : float =
    let sum_sq = ref 0.0 in

    for i = 0 to (Array.length a) - 1 do
        let diff = a.(i) -. b.(i) in
        sum_sq := !sum_sq +. (diff *. diff)
    done;

    sqrt !sum_sq

let test () =
    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|1.0; 0.0; 0.0;|]));
    print_char '\n';
    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|1.0; 1.0; 0.0;|]));
    print_char '\n';
    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|1.0; 1.0; 1.0;|]));
    print_char '\n';

    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|5.0; 0.0; 0.0;|]));
    print_char '\n';
    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|5.0; 5.0; 0.0;|]));
    print_char '\n';
    print_float (eu_dist ([|0.0; 0.0; 0.0;|]) ([|5.0; 5.0; 5.0;|]));
    print_char '\n';

    print_float (eu_dist ([|0.0; 0.0; 0.0; 0.0;|]) ([|5.0; 5.0; 5.0; 5.0;|]));
    print_char '\n';
    ()

let () =
    test ();
    ()