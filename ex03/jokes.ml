let read_lines (filename : string) =
    let contents = ref [] in
    let chan = open_in filename in
    try
        while true do contents := input_line chan :: !contents done; !contents
    with End_of_file -> close_in chan; List.rev !contents

let () =
    Random.self_init ();


    if Array.length Sys.argv > 1 then
        let filename = Sys.argv.(1) in
        try
            let jokes_list = read_lines filename in
            let jokes = Array.of_list jokes_list in

            if Array.length jokes >= 5 then
                let index = Random.int (Array.length jokes) in
                print_endline jokes.(index)
        with
        | _ -> ()
    else
        ()