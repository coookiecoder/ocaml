let my_sleep () = Unix.sleep 1

let () =
    if Array.length Sys.argv > 1 then
        match int_of_string Sys.argv.(1) with
        | value -> for i = 1 to value do my_sleep () done;
        | exception (Invalid_argument msg) -> print_endline msg;
    ()