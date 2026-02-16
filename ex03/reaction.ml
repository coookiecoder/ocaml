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


class methane_combustion (m_count : int) (o_count : int) (co2_count : int) (h2o_count : int) =
    object
        inherit reaction [(new Alkane.methane, m_count); (new Molecule.dioxygen, o_count)] [(new Molecule.carbon_dioxide, co2_count); (new Molecule.water, h2o_count)]

        method get_start = [(new Alkane.methane, m_count); (new Molecule.dioxygen, o_count)]
        method get_result = [(new Molecule.carbon_dioxide, co2_count); (new Molecule.water, h2o_count)]

        method balance = new methane_combustion 1 2 1 2
    end