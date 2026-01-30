let ft_string_all (func: char -> bool) (value: string) =
    let len = String.length value in
    let rec loop i =
        if i >= len then
            true
        else if func (String.get value i) = false then
            false
        else
            loop (i + 1)
    in
    loop 0

let is_digit c =
    if (c >= '0' && c <= '9') then
        true
    else
        false

let print_bool (value: bool) =
    if (value = true) then
        print_endline "true"
    else
        print_endline "false";
    ()

let test () =
    print_bool (ft_string_all is_digit "0123456789");
    print_bool (ft_string_all is_digit "abcdefghij");
    print_bool (ft_string_all is_digit "01234fghij");
    ()

let () =
    test ();
    ()