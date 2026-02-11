let examples_of_file (path:string) : (float array * string) list =
    let read_lines (filename : string) =
        let contents = ref [] in
        let chan = open_in filename in
        try
            while true do contents := input_line chan :: !contents done; !contents
        with End_of_file -> close_in chan; List.rev !contents
    in

    let convert_line (line : string) : (float array * string) =
        let parts = String.split_on_char ',' line in

        let rev_parts = List.rev parts in
        let label = List.hd rev_parts in
        let coords_strings = List.rev (List.tl rev_parts) in

        let coords_array = Array.of_list (List.map float_of_string coords_strings) in

        (coords_array, label)
    in

    let radar_output = read_lines path in
    List.map convert_line radar_output

let print_data (data:(float array * string) list) =
    print_endline "DATA START";
    List.iter (fun (coords, label) -> print_string "[| "; Array.iter (fun x -> Printf.printf "%f; " x) coords; Printf.printf "|] -> Label: %s\n" label) data;
    print_endline "DATA END";
    ()

let () =
    let test:(float array * string) list = examples_of_file ("../attachment/ionosphere.test.csv") in
    let train:(float array * string) list = examples_of_file ("../attachment/ionosphere.train.csv") in
    let simple:(float array * string) list = examples_of_file ("../attachment/ionosphere.simple.csv") in

    print_data test;
    print_data train;
    print_data simple;
    ()