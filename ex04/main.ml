let print_mol_list (mols : (Molecule.molecule * int) list) =
    List.iter (fun (mol, coeff) -> Printf.printf "  - %d x %s (%s)\n" coeff mol#name mol#formula) mols

let print_reaction_status (r : Reaction.reaction) =
    Printf.printf "  Is balanced? %b\n\n" r#is_balanced

let () =
    let r_unbalanced = new Reaction.alkane_combustion [new Alkane.methane; new Alkane.methane; new Alkane.methane] 3 3 3 in

    print_mol_list r_unbalanced#get_start;
    Printf.printf "  Yields:\n";
    print_mol_list r_unbalanced#get_result;
    print_reaction_status (r_unbalanced :> Reaction.reaction);

    let r_balanced = r_unbalanced#balance in

    print_mol_list r_balanced#get_start;
    Printf.printf "  Yields:\n";
    print_mol_list r_balanced#get_result;
    print_reaction_status (r_balanced :> Reaction.reaction);

    let r_balanced = new Reaction.alkane_combustion [new Alkane.methane; new Alkane.methane; new Alkane.methane] 6 3 6 in

    print_mol_list r_balanced#get_start;
    Printf.printf "  Yields:\n";
    print_mol_list r_balanced#get_result;
    print_reaction_status (r_balanced :> Reaction.reaction);