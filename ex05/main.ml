let print_mol_list (mols : (Molecule.molecule * int) list) = List.iter (fun (mol, coeff) -> Printf.printf " - %d x %s (%s)\n" coeff mol#name mol#formula) mols
let print_reaction_status (r : Reaction.reaction) = Printf.printf "Is balanced? %b\n\n" r#is_balanced

let () =
    let r_unbalanced = new Reaction.alkane_combustion [new Alkane.ethane] 3 1 1 in

    Printf.printf "Starting with:\n";
    print_mol_list r_unbalanced#get_start;

    Printf.printf "\nPossible Incomplete Combustion Outcomes:\n";
    List.iter (fun (o2_needed, products) ->
        Printf.printf "With %d O2 molecules, you get:\n" o2_needed;
        print_mol_list products;
        Printf.printf "---\n"
    ) r_unbalanced#get_incomplete_results;

    let r_unbalanced = new Reaction.alkane_combustion [new Alkane.propane] 3 1 1 in

    Printf.printf "Starting with:\n";
    print_mol_list r_unbalanced#get_start;

    Printf.printf "\nPossible Incomplete Combustion Outcomes:\n";
    List.iter (fun (o2_needed, products) ->
        Printf.printf "With %d O2 molecules, you get:\n" o2_needed;
        print_mol_list products;
        Printf.printf "---\n"
    ) r_unbalanced#get_incomplete_results;