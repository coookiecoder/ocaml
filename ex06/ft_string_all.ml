let ft_string_all (func: char -> bool) (value: string) =
    let result = ref true in
    for current = 0 to String.length value - 1 do
        if func (String.get value current) = false then
            result := false
    done;
    !result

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