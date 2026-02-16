let () =
    let random = new People.people "UwU" in

    print_endline random#to_string;
    random#talk;
    random#die;