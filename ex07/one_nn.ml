let eu_dist (a:float array) (b:float array) : float =
    let sum_sq = ref 0.0 in

    for i = 0 to (Array.length a) - 1 do
        let diff = a.(i) -. b.(i) in
        sum_sq := !sum_sq +. (diff *. diff)
    done;

    sqrt !sum_sq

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

type radar = float array * string

let one_nn (data_set : radar list) (test_radar : radar) : string =
    let (test_coords, _) = test_radar in

    let (first_coords, first_label) = List.hd data_set in
    let initial_dist = eu_dist test_coords first_coords in

    let (best_label, _min_dist) = List.fold_left (fun (current_best_label, current_min_dist) (train_coords, train_label) ->
        let d = eu_dist test_coords train_coords in
        if d < current_min_dist then (train_label, d) else (current_best_label, current_min_dist)
        ) (first_label, initial_dist) data_set
    in
    best_label

let () =
    let test = examples_of_file "../attachment/ionosphere.test.csv" in
    let train = examples_of_file "../attachment/ionosphere.train.csv" in

    let some_radar = List.hd test in
    let (actual_coords, actual_label) = some_radar in

    let prediction = one_nn train some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;

    let simple:(float array * string) list = examples_of_file ("../attachment/ionosphere.simple.csv") in

    let some_radar = ([|0.0; 0.0; 0.0;|], "e") in
    let (actual_coords, actual_label) = some_radar in

    let prediction = one_nn simple some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;

    let some_radar = ([|0.0; 0.0; 0.0;|], "f") in
    let (actual_coords, actual_label) = some_radar in

    let prediction = one_nn simple some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;