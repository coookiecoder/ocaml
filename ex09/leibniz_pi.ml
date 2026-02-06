let leibniz_pi (delta : float) =
    if delta < 0.0 then -1
    else
        let pi_ref = 4.0 *. atan 1.0 in
        let rec loop i current_sum =
            let diff = abs_float (current_sum -. pi_ref) in
            if diff <= delta then i
            else
                let numerator = if i mod 2 = 0 then 4.0 else -4.0 in
                let denominator = 2.0 *. float_of_int i +. 1.0 in
                let next_sum = current_sum +. (numerator /. denominator) in
                loop (i + 1) next_sum
        in
        loop 0 0.0

let test () =
    print_endline (string_of_int (leibniz_pi (1.0)));
    print_endline (string_of_int (leibniz_pi (0.1)));
    print_endline (string_of_int (leibniz_pi (0.01)));
    print_endline (string_of_int (leibniz_pi (0.001)));
    print_endline (string_of_int (leibniz_pi (0.0001)));
    print_endline (string_of_int (leibniz_pi (0.00001)));
    print_endline (string_of_int (leibniz_pi (0.000001)));
    print_endline (string_of_int (leibniz_pi (0.0000001)));
    print_endline (string_of_int (leibniz_pi (0.00000001)));
    print_endline (string_of_int (leibniz_pi (0.000000001)));
    ()

let () =
    test ();
    ()