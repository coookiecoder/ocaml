let ft_is_palindrome (s : string) =
    let len = String.length s in
    let result = ref true in

    if not (len = 0) then (
        for i = 0 to len / 2 do
            if not ((String.get s i) = (String.get s (len - 1 - i))) then
                result := false;
        done;
    );
    !result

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