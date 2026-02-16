class virtual reaction (start_mols : (Molecule.molecule * int) list) (end_mols : (Molecule.molecule * int) list) =
    object (self)
        val _start = start_mols
        val _end = end_mols

        method private count_atoms (mols : (Molecule.molecule * int) list) =
            let add_atoms_of_mol acc (mol, coeff) =
                List.fold_left (fun inner_acc (a : Atom.atom) ->
                    let sym = a#symbol in
                    let current_total = if List.mem_assoc sym inner_acc then List.assoc sym inner_acc else 0 in
                    (sym, current_total + coeff) :: (List.remove_assoc sym inner_acc)
                ) acc mol#atoms
            in
            List.fold_left add_atoms_of_mol [] mols

        method virtual get_start : (Molecule.molecule * int) list
        method virtual get_result : (Molecule.molecule * int) list
        method virtual balance : reaction

        method is_balanced =
            let start_atoms = List.sort compare (self#count_atoms _start) in
            let end_atoms = List.sort compare (self#count_atoms _end) in
            start_atoms = end_atoms
    end


let count_atoms (symbol : string) (a : Alkane.alkane) : int = List.length (List.filter (fun atom -> atom#symbol = symbol) a#atoms)

let get_total_atoms (symbol : string) (alkanes : Alkane.alkane list) : int = List.fold_left (fun acc a -> acc + (count_atoms symbol a)) 0 alkanes

class alkane_combustion (alkanes : Alkane.alkane list) (o2_count : int) (co2_count : int) (h2o_count : int) =
    object (self)
        inherit reaction ((List.map (fun a -> (a :> Molecule.molecule), 1) alkanes) @ [(new Molecule.dioxygen :> Molecule.molecule), o2_count]) [(new Molecule.carbon_dioxide :> Molecule.molecule), co2_count; (new Molecule.water :> Molecule.molecule), h2o_count]

        method is_balanced =
            let c = get_total_atoms "C" alkanes in
            let h = get_total_atoms "H" alkanes in
            let total_o_start = o2_count * 2 in
            let total_o_end = (co2_count * 2) + h2o_count in
            c = co2_count && h = (h2o_count * 2) && total_o_start = total_o_end

        method get_start =
            match alkanes with
            | [] -> [(new Molecule.dioxygen :> Molecule.molecule), o2_count]
            | h :: _ -> [ (h :> Molecule.molecule), List.length alkanes; (new Molecule.dioxygen :> Molecule.molecule), o2_count ]

        method get_result = [(new Molecule.carbon_dioxide :> Molecule.molecule), co2_count; (new Molecule.water :> Molecule.molecule), h2o_count]

        method balance =
            let c = get_total_atoms "C" alkanes in
            let h = get_total_atoms "H" alkanes in

            let co2_needed = c in
            let h2o_needed = h / 2 in
            let o_atoms_needed = (2 * co2_needed) + h2o_needed in

            if o_atoms_needed mod 2 = 0 then new alkane_combustion alkanes (o_atoms_needed / 2) co2_needed h2o_needed else new alkane_combustion (alkanes @ alkanes) o_atoms_needed (co2_needed * 2) (h2o_needed * 2)
  end