let ft_sum (f : int -> float) (lower : int) (upper : int) : float =
    if upper < lower then nan
    else
        let rec aux current_idx acc =
            if current_idx > upper then
                acc
            else
                aux (current_idx + 1) (acc +. (f current_idx))
        in
        aux lower 0.0

let test () =
    print_endline (string_of_float (ft_sum (fun i -> float_of_int (i * i)) 1 10));
    print_endline (string_of_float (ft_sum (fun i -> float_of_int (i + i)) 1 10));
    ()

let () =
    test ();
    ()