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

let k_nn (data_set : radar list) (k : int) (test_radar : radar) : string =
    let (test_coords, _) = test_radar in

    let dists_and_labels = List.map (fun (coords, label) -> (eu_dist test_coords coords, label)) data_set in
    let sorted_neighbors = List.sort (fun (d1, _) (d2, _) -> compare d1 d2) dists_and_labels in

    let top_k = List.filteri (fun i _ -> i < k) sorted_neighbors in

    let counts = List.fold_left (fun acc (_, label) -> if List.mem_assoc label acc then let current_count = List.assoc label acc in (label, current_count + 1) :: (List.remove_assoc label acc) else (label, 1) :: acc) [] top_k in

    let (best_label, _) = List.fold_left (fun (max_l, max_c) (curr_l, curr_c) -> if curr_c > max_c then (curr_l, curr_c) else if curr_c = max_c then (max_l, max_c) else (max_l, max_c)) (List.hd counts) counts in

    let (winner_label, winner_count) = (best_label, List.assoc best_label counts) in

    let is_tie = List.exists (fun (l, c) -> c = winner_count && l <> winner_label) counts in

    if is_tie then
        let (_, closest_label) = List.hd top_k in closest_label
    else
        winner_label

let () =
    let test = examples_of_file "../attachment/ionosphere.test.csv" in
    let train = examples_of_file "../attachment/ionosphere.train.csv" in

    let some_radar = List.hd test in
    let (actual_coords, actual_label) = some_radar in

    let prediction = k_nn train 5 some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;

    let simple:(float array * string) list = examples_of_file ("../attachment/ionosphere.simple.csv") in

    let some_radar = ([|0.0; 0.0; 0.0;|], "e") in
    let (actual_coords, actual_label) = some_radar in

    let prediction = k_nn simple 5 some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;

    let some_radar = ([|0.0; 0.0; 0.0;|], "f") in
    let (actual_coords, actual_label) = some_radar in

    let prediction = k_nn simple 5 some_radar in

    Printf.printf "Actual: %s | Predicted: %s\n" actual_label prediction;