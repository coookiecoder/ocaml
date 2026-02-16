let () =
    let water = new Molecule.water in
    let carbon_dioxide = new Molecule.carbon_dioxide in
    let composition_C_4 = new Molecule.composition_C_4 in
    let methamphetamine = new Molecule.methamphetamine in
    let trinitrotoluene = new Molecule.trinitrotoluene in

    print_endline water#to_string;
    print_endline carbon_dioxide#to_string;
    print_endline composition_C_4#to_string;
    print_endline methamphetamine#to_string;
    print_endline trinitrotoluene#to_string;