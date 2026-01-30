let ft_is_palindrome (s : string) =
    let len = String.length s in
    let rec check i =
        if i > len / 2 then
            true
        else if not ((String.get s i) = (String.get s (len - 1 - i))) then
            false
        else
            check (i + 1)
    in
    if len = 0 then true else check 0

let print_bool (value: bool) =
    if (value = true) then
        print_endline "true"
    else
        print_endline "false";
    ()

let test () =
    print_bool (ft_is_palindrome "radar");
    print_bool (ft_is_palindrome "madam");
    print_bool (ft_is_palindrome "maam");
    print_bool (ft_is_palindrome "car");
    print_bool (ft_is_palindrome "");
    ()

let () =
    test ();
    ()