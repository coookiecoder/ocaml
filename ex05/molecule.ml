class virtual molecule (name_val : string) (atoms_list : Atom.atom list) =
    object (self)
        val name_field = name_val
        val atoms_field = atoms_list

        method private generate_formula =
            let counts = List.fold_left (fun acc (a : Atom.atom) ->
                let sym = a#symbol in
                if List.mem_assoc sym acc then (sym, (List.assoc sym acc) + 1) :: (List.remove_assoc sym acc) else (sym, 1) :: acc
            ) [] atoms_field in

            let hill_sort (s1, _) (s2, _) =
                match (s1, s2) with
                | ("C", "C") -> 0
                | ("C", _)   -> -1
                | (_, "C")   -> 1
                | ("H", "H") -> 0
                | ("H", _)   -> -1
                | (_, "H")   -> 1
                | (a, b)     -> compare a b
            in
            let sorted_counts = List.sort hill_sort counts in

            List.fold_left (fun acc (sym, count) -> acc ^ sym ^ (if count > 1 then string_of_int count else "")) "" sorted_counts

        method name = name_field
        method formula = self#generate_formula
        method atoms = atoms_field

        method to_string = "Molecule: " ^ self#name ^ ", Formula: " ^ self#formula

        method equals (other : molecule) = self#name = other#name && self#formula = other#formula
    end

class water = object inherit molecule "Water" [new Atom.hydrogen; new Atom.hydrogen; new Atom.oxygen] end
class carbon_dioxide = object inherit molecule "Carbon dioxide" [new Atom.carbon; new Atom.oxygen; new Atom.oxygen] end
class carbon_monoxide = object inherit molecule "Carbon monoxide" [new Atom.carbon; new Atom.oxygen] end
class carbon = object inherit molecule "Carbon" [new Atom.carbon] end
class composition_C_4 = object inherit molecule "composition C-4" [new Atom.carbon; new Atom.carbon; new Atom.carbon; new Atom.carbon] end

class methamphetamine = object
    inherit molecule "methamphetamine" (
        (List.init 10 (fun _ -> new Atom.carbon)) @
        (List.init 15 (fun _ -> new Atom.hydrogen)) @
        (List.init 1 (fun _ -> new Atom.nitrogen))
    )
end

class trinitrotoluene = object
    inherit molecule "Trinitrotoluene" (
        (List.init 7 (fun _ -> new Atom.carbon)) @
        (List.init 5 (fun _ -> new Atom.hydrogen)) @
        (List.init 3 (fun _ -> new Atom.nitrogen)) @
        (List.init 6 (fun _ -> new Atom.oxygen))
    )
end

class dioxygen = object inherit molecule "Dioxygen" [new Atom.oxygen; new Atom.oxygen] end