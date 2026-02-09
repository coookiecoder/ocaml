let gray n =
  let rec generate n =
    if n <= 0 then [""]
    else
      let previous = generate (n - 1) in
      let left = List.map (fun s -> "0" ^ s) previous in
      let right = List.fold_left (fun acc s -> ("1" ^ s) :: acc) [] previous in
      let rec concat l1 l2 =
        match l1 with
        | [] -> l2
        | h :: t -> h :: (concat t l2)
      in
      concat left right
  in

  let rec print_list l =
    match l with
    | [] -> print_newline ()
    | [last] -> print_string last; print_newline ()
    | h :: t -> print_string h; print_char ' '; print_list t
  in
  if n < 0 then print_newline ()
  else print_list (generate n)

let test () =
    gray (0);
    gray (1);
    gray (2);
    gray (3);
    gray (4);
    gray (5);
    gray (6);
    gray (7);
    gray (8);
    gray (9);
    ()

let () =
    test ();
    ()