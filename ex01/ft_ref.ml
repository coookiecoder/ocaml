type 'a ft_ref = {
    mutable contents : 'a
}

let return (x : 'a) : 'a ft_ref =
    { contents = x }

let get (r : 'a ft_ref) : 'a =
    r.contents

let set (r : 'a ft_ref) (v : 'a) : unit =
      r.contents <- v

let bind (r : 'a ft_ref) (f : 'a -> 'b ft_ref) : 'b ft_ref =
    f (get r)

let test () =
    let buffer_int:int ft_ref = return 9 in
    let buffer_char:char ft_ref = return '9' in

    print_endline "TEST GET AND RETURN";
    print_int (get buffer_int);
    print_char '\n';
    print_char (get buffer_char);
    print_char '\n';

    set buffer_int 8;
    set buffer_char '8';

    print_endline "TEST SET AND GET";
    print_int (get buffer_int);
    print_char '\n';
    print_char (get buffer_char);
    print_char '\n';

    let bound_char_ref = bind buffer_int (fun x -> return (char_of_int (x + 48))) in

    print_endline "TEST BIND CONVERTION";
    print_char (get bound_char_ref);
    print_char '\n';

    let incremented_ref = bind buffer_int (fun x -> return (x + 1)) in

    print_endline "TEST BIND NEW REF";
    print_int (get buffer_int);
    print_char '\n';
    print_int (get incremented_ref);
    print_char '\n';
    ()

let () =
    test ();
    ()